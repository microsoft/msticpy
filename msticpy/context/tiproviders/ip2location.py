# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""
IP2Location.io Provider.

Returns geolocation, ASN, and proxy/anonymizer indicators for IPv4 and IPv6
addresses via the IP2Location.io API. Keyless requests work up to 1,000 queries
per day; an optional API key raises the quota (50,000/month on the free plan)
and unlocks extended proxy and fraud fields on paid plans.
https://www.ip2location.io/
"""

from __future__ import annotations

from typing import Any, ClassVar

from typing_extensions import Self

from ..._version import VERSION
from ..http_provider import APILookupParams
from .ti_http_provider import HttpTIProvider
from .ti_provider_base import ResultSeverity

__version__ = VERSION
__author__ = "Kim Loong"

_PROXY_FLAGS = (
    "is_vpn",
    "is_tor",
    "is_public_proxy",
    "is_residential_proxy",
    "is_web_proxy",
    "is_web_crawler",
    "is_scanner",
    "is_botnet",
    "is_spammer",
)


class IP2Location(HttpTIProvider):
    """IP2Location.io Lookup."""

    _BASE_URL: ClassVar[str] = "https://api.ip2location.io"

    _QUERIES: ClassVar[dict[str, APILookupParams]] = {
        "ipv4": APILookupParams(
            path="/",
            params={"ip": "{observable}", "key": "{AuthKey}"},
        ),
        "ipv6": APILookupParams(
            path="/",
            params={"ip": "{observable}", "key": "{AuthKey}"},
        ),
    }

    def _substitute_parms(
        self: Self,
        value: str,
        value_type: str,
        query_type: str | None = None,
    ) -> tuple[str, dict[str, Any]]:
        """Drop the key query parameter when no AuthKey is configured."""
        verb, req_dict = super()._substitute_parms(value, value_type, query_type)
        if not self._request_params.get("AuthKey"):
            req_dict.get("params", {}).pop("key", None)
        return verb, req_dict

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
        if self._failed_response(response) or not isinstance(
            response["RawResult"],
            dict,
        ):
            return False, ResultSeverity.information, "Not found."
        raw: dict[str, Any] = response["RawResult"]
        if "error" in raw:
            return False, ResultSeverity.information, "Not found."
        proxy: dict[str, Any] = raw.get("proxy") if isinstance(raw.get("proxy"), dict) else {}
        result_dict: dict[str, Any] = {
            "CountryCode": raw.get("country_code"),
            "CountryName": raw.get("country_name"),
            "RegionName": raw.get("region_name"),
            "CityName": raw.get("city_name"),
            "Latitude": raw.get("latitude"),
            "Longitude": raw.get("longitude"),
            "ZipCode": raw.get("zip_code"),
            "TimeZone": raw.get("time_zone"),
            "ASN": raw.get("asn"),
            "AS": raw.get("as"),
            "IsProxy": raw.get("is_proxy"),
        }
        if "fraud_score" in raw:
            result_dict["FraudScore"] = raw.get("fraud_score")
        if proxy:
            result_dict.update(
                {
                    "ProxyType": proxy.get("proxy_type"),
                    "ProxyProvider": proxy.get("provider"),
                    "Threat": proxy.get("threat"),
                    "IsVPN": proxy.get("is_vpn"),
                    "IsTor": proxy.get("is_tor"),
                    "IsPublicProxy": proxy.get("is_public_proxy"),
                    "IsResidentialProxy": proxy.get("is_residential_proxy"),
                    "IsDataCenter": proxy.get("is_data_center"),
                }
            )
        severity = ResultSeverity.information
        if raw.get("is_proxy") or any(proxy.get(flag) for flag in _PROXY_FLAGS):
            severity = ResultSeverity.warning
        return True, severity, result_dict
