# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""
NetAPI Provider.

Looks up domains, hostnames, URLs and IP addresses in the NetAPI compromised
feed. For domains it holds NetAPI's own detection (malware domains held by
sinkhole name servers, and domains related to confirmed phishing) and CERT
Polska's list of phishing domains. For IP addresses it holds the IPv4 addresses
that attacked the sensors of NetAPI Nightwatch, NetAPI's own honeypot network.
An entry is listed now when it was seen within the last 48 hours. The IP feed
holds IPv4 addresses only. The default query answers whether the observable
is listed now, was listed in the past only, or was never listed. The ``rank``
query subtype returns the position of a domain in the NetAPI Top 1M, a daily
popularity ranking.

For a URL only its host is sent, never the path or the query string.

The API needs no key. Anonymous use is limited to 30 requests a minute and
1,000 a day per IP address.

Input can be a single IoC observable or a pandas DataFrame containing
multiple observables.

"""

from __future__ import annotations

import re
from typing import Any, ClassVar
from urllib.parse import urlsplit

from typing_extensions import Self

from ..._version import VERSION
from ..http_provider import APILookupParams
from .ti_http_provider import HttpTIProvider
from .ti_provider_base import ResultSeverity

__version__ = VERSION
__author__ = "Slava Olesik"

_HEADERS: dict[str, str] = {"User-Agent": "netapi-msticpy/1.0"}

_URL_SCHEME: re.Pattern[str] = re.compile(r"(?:[a-z][a-z0-9+.-]*:)?//", re.IGNORECASE)

_CHECK = APILookupParams(
    path="/api-json/",
    headers=_HEADERS,
    params={"method": "compromised-check", "value": "{observable}"},
)
_RANK = APILookupParams(
    path="/api-json/",
    headers=_HEADERS,
    params={"method": "domain-rank", "domain": "{observable}"},
)


class NetAPI(HttpTIProvider):
    """NetAPI Lookup."""

    _BASE_URL: ClassVar[str] = "https://netapi.com"

    # The feed matches a hostname through its registered domain, so every name
    # type uses the same query; a URL is reduced to its host before it is sent
    # (_substitute_parms). Addresses have no popularity rank.
    _QUERIES: ClassVar[dict[str, APILookupParams]] = {
        "dns": _CHECK,
        "hostname": _CHECK,
        "url": _CHECK,
        "ipv4": _CHECK,
        "ipv6": _CHECK,
        "dns-rank": _RANK,
        "hostname-rank": _RANK,
    }

    def _substitute_parms(
        self: Self,
        value: str,
        value_type: str,
        query_type: str | None = None,
    ) -> tuple[str, dict[str, Any]]:
        """
        Create requests parameters collection, with a URL cut to its host.

        Parameters
        ----------
        value : str
            The value of the item being queried
        value_type : str
            The value type
        query_type : str, optional
            Specify the data subtype to be queried, by default None.

        Returns
        -------
        tuple[str, dict[str, Any]]
            HTTP method, dictionary of parameter keys/values

        Raises
        ------
        LookupError
            If the URL has no host.

        """
        if value_type == "url":
            value = self._url_host(value)
        return super()._substitute_parms(value, value_type, query_type)

    @staticmethod
    def _url_host(url: str) -> str:
        """Return the host of the URL, without port, credentials, path and query."""
        try:
            host = urlsplit(url if _URL_SCHEME.match(url) else f"//{url}").hostname
        except ValueError:
            host = None
        if not host:
            err_msg = "The URL has no host to look up."
            raise LookupError(err_msg)
        return host

    def parse_results(self: Self, response: dict) -> tuple[bool, ResultSeverity, Any]:
        """
        Return the details of the response.

        Parameters
        ----------
        response : Dict
            The returned data response

        Returns
        -------
        tuple[bool, ResultSeverity, Any]
            bool = positive or negative hit
            ResultSeverity = enumeration of severity
            Object with match details

        """
        if self._failed_response(response):
            return False, ResultSeverity.information, "Not found."

        raw: dict[str, Any] = response["RawResult"]
        if "in_top_1m" in raw:
            return self._parse_rank(raw)
        return self._parse_listing(raw)

    @staticmethod
    def _parse_listing(raw: dict[str, Any]) -> tuple[bool, ResultSeverity, Any]:
        """Return the compromised feed listing of the observable."""
        if not raw.get("listed_ever"):
            return False, ResultSeverity.information, "Not listed, now or in the past."

        # A past listing is mostly an incident that is over, often a legitimate
        # site that was compromised and cleaned up, so only a current listing
        # carries a severity.
        severity = ResultSeverity.high if raw.get("listed_now") else ResultSeverity.information
        registrar = raw.get("registrar")
        details: dict[str, Any] = {
            "Listed Now": bool(raw.get("listed_now")),
            "Matched Value": raw.get("matched_value"),
            "First Seen": raw.get("first_seen"),
            "Last Seen": raw.get("last_seen"),
            "Reported By": raw.get("block_reason"),
            "Registrar": (
                registrar.get("brand_name") or registrar.get("name")
                if isinstance(registrar, dict)
                else None
            ),
        }
        return True, severity, details

    @staticmethod
    def _parse_rank(raw: dict[str, Any]) -> tuple[bool, ResultSeverity, Any]:
        """Return the Top 1M position of the registered domain."""
        details: dict[str, Any] = {
            "Domain": raw.get("domain"),
            "Rank": raw.get("rank"),
            "Snapshot Date": raw.get("snapshot_date"),
        }
        if not raw.get("in_top_1m"):
            return False, ResultSeverity.information, details
        return True, ResultSeverity.information, details
