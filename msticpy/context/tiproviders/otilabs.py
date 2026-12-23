# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""
OTI Labs Provider.

Looks up a domain or hostname: registration date and registrar, DNS addresses,
the TLS certificate it serves now, the DMARC policy and a subdomain count.
Requires an API key (there is a free one with a monthly limit).
https://oti-labs.com/domain-intelligence-api
"""

from __future__ import annotations

from datetime import datetime, timezone
from typing import Any, ClassVar

from typing_extensions import Self

from ..._version import VERSION
from ..http_provider import APILookupParams
from .ti_http_provider import HttpTIProvider
from .ti_provider_base import ResultSeverity

__version__ = VERSION
__author__ = "OTI Labs"

# A domain registered less than this many days ago is a warning.
_NEW_DOMAIN_DAYS = 30


class OTILabs(HttpTIProvider):
    """OTI Labs Lookup."""

    _BASE_URL: ClassVar[str] = "https://oti-labs.com"

    _QUERIES: ClassVar[dict[str, APILookupParams]] = {
        "dns": APILookupParams(
            path="/lookup/{observable}",
            headers={"X-OTI-Key": "{AuthKey}"},
        ),
    }
    _QUERIES["hostname"] = _QUERIES["dns"]

    _REQUIRED_PARAMS: ClassVar[list[str]] = ["AuthKey"]

    def parse_results(self: Self, response: dict) -> tuple[bool, ResultSeverity, Any]:
        """
        Return the details of the response.

        Parameters
        ----------
        response : Dict
            The returned data response

        Returns
        -------
        Tuple[bool, ResultSeverity, Any]
            bool = positive or negative hit
            ResultSeverity = enumeration of severity
            Object with match details

        """
        if self._failed_response(response):
            return False, ResultSeverity.information, "Not found."
        raw: dict[str, Any] = response["RawResult"]
        if raw.get("registered") is False:
            return False, ResultSeverity.information, "Not registered."
        whois: dict[str, Any] = raw.get("whois") or {}
        dns: dict[str, Any] = raw.get("dns") or {}
        ssl: dict[str, Any] = raw.get("ssl") or {}
        email: dict[str, Any] = raw.get("email_security") or {}
        age_days = _days_since(whois.get("created"))
        result_dict: dict[str, Any] = {
            "Registrar": whois.get("registrar"),
            "Created": whois.get("created"),
            "Expires": whois.get("expires"),
            "AgeDays": age_days,
            "NameServers": whois.get("nameservers"),
            "IPAddresses": [*(dns.get("A") or []), *(dns.get("AAAA") or [])],
            "CertificateIssuer": ssl.get("issuer"),
            "CertificateExpires": ssl.get("valid_to"),
            "DMARCPolicy": (email.get("dmarc") or {}).get("policy"),
            "SubdomainCount": (raw.get("subdomains") or {}).get("count"),
            "ReportUrl": raw.get("report_url"),
        }
        severity = ResultSeverity.information
        if age_days is not None and age_days < _NEW_DOMAIN_DAYS:
            severity = ResultSeverity.warning
        return True, severity, result_dict


def _days_since(date: str | None) -> int | None:
    """Return the days since an ISO date, or None if there is no usable date."""
    try:
        parsed = datetime.strptime(str(date)[:10], "%Y-%m-%d")
    except ValueError:
        return None
    return (datetime.now(timezone.utc) - parsed.replace(tzinfo=timezone.utc)).days
