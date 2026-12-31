# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""
Tor Exit Nodes Provider.

Input can be a single IoC observable or a pandas DataFrame containing
multiple observables. Processing may require a an API key and
processing performance may be limited to a specific number of
requests per minute for the account type that you have.

"""

from __future__ import annotations

import logging
from collections.abc import Iterable
from datetime import datetime, timedelta, timezone
from ipaddress import ip_address, ip_network
from threading import Lock
from typing import Any, ClassVar

import httpx
import pandas as pd
from typing_extensions import Self

from ..._version import VERSION
from ...common.pkg_config import get_http_timeout
from ...common.utility import export, mp_ua_header
from ..lookup_result import LookupStatus
from .ti_provider_base import ResultSeverity, TIProvider

__version__ = VERSION
__author__ = "Ian Hellen"

logger: logging.Logger = logging.getLogger(__name__)


@export
class Tor(TIProvider):
    """Tor Exit Nodes Lookup."""

    _BASE_URL: ClassVar[str] = "https://check.torproject.org/exit-addresses"
    _ALT_URL: ClassVar[str] = (
        "https://raw.githubusercontent.com/SecOps-Institute/Tor-IP-Addresses"
        "/master/tor-exit-nodes.lst"
    )
    # The Tor Project's list only has IPv4 addresses
    _IPV6_URL: ClassVar[str] = (
        "https://raw.githubusercontent.com/internetdata/tor-ip-database/main/tor-exit-ipv6.txt"
    )

    _QUERIES: ClassVar[dict[str, Any]] = {"ipv4": None, "ipv6": None}
    _nodelist: ClassVar[dict[str, dict[str, Any]]] = {}
    _UPDATE_INTERVAL: ClassVar[timedelta] = timedelta(days=2)
    _RETRY_INTERVAL: ClassVar[timedelta] = timedelta(minutes=5)
    _next_update: ClassVar[datetime] = datetime.min.replace(tzinfo=timezone.utc)
    _cache_lock = Lock()

    @classmethod
    def _check_and_get_nodelist(cls: type[Self]) -> None:
        """Download the Tor exit node list if it is missing or out of date."""
        # Hold the lock during the download so that parallel lookups wait for the list
        with cls._cache_lock:
            now: datetime = datetime.now(timezone.utc)
            if now < cls._next_update:
                return
            nodelist: dict[str, dict[str, Any]] = dict(
                cls._tor_splitter(cls._download_list(cls._BASE_URL)),
            )
            if not nodelist and not cls._nodelist:
                node_dict: dict[str, Any] = {"ExitNode": True, "LastStatus": now}
                nodelist = dict.fromkeys(
                    cls._download_list(cls._ALT_URL).split(),
                    node_dict,
                )
            if nodelist:
                nodelist.update(cls._get_ipv6_nodes(now))
                cls._nodelist = nodelist
                cls._next_update = now + cls._UPDATE_INTERVAL
            else:
                # Keep any list that we already have and don't retry on every lookup
                cls._next_update = now + cls._RETRY_INTERVAL

    @classmethod
    def _get_ipv6_nodes(cls: type[Self], now: datetime) -> dict[str, dict[str, Any]]:
        """Return the IPv6 exit nodes, or the current ones if the download fails."""
        node_dict: dict[str, Any] = {"ExitNode": True, "LastStatus": now}
        nodes: dict[str, dict[str, Any]] = {
            str(ip_addr): node_dict
            for network in cls._download_list(cls._IPV6_URL).split()
            for ip_addr in ip_network(network)
        }
        return nodes or {key: node for key, node in cls._nodelist.items() if ":" in key}

    @staticmethod
    def _download_list(url: str) -> str:
        """Return the content of `url`, or an empty string if the download fails."""
        try:
            resp: httpx.Response = httpx.get(
                url,
                timeout=get_http_timeout(),
                headers=mp_ua_header(),
            )
            resp.raise_for_status()
        except httpx.HTTPError as err:
            logger.warning("Could not download Tor exit nodes from %s: %s", url, err)
            return ""
        return resp.text

    @staticmethod
    def _tor_splitter(node_list: str) -> Iterable[tuple[str, dict[str, Any]]]:
        node_dict: dict[str, str | None] = {}
        for line in node_list.split("\n"):
            if not line:
                continue
            fields: list[str] = line.split(" ", 2)
            if fields[0] == "ExitNode":
                # new record so reset dict
                node_dict = {}
            if len(fields) > 1:
                node_dict[fields[0]] = fields[1]
            else:
                node_dict[fields[0]] = None
            if fields[0] == "ExitAddress":
                # yield tuple
                yield fields[1], node_dict

    def lookup_ioc(
        self: Self,
        ioc: str,
        ioc_type: str | None = None,
        query_type: str | None = None,
        *,
        provider_name: str | None = None,
    ) -> pd.DataFrame:
        """
        Lookup a single IoC observable.

        Parameters
        ----------
        ioc : str
            IoC Observable value
        ioc_type : str, optional
            IoC Type, by default None (type will be inferred)
        query_type : str, optional
            Specify the data subtype to be queried, by default None.
            If not specified the default record type for the IoC type
            will be returned.
        provider_name : str, optional
            Name of the provider to query

        Returns
        -------
        pd.DataFrame
            The returned results.

        """
        self._check_and_get_nodelist()
        result: dict[str, Any] = self._check_ioc_type(
            ioc=ioc,
            ioc_type=ioc_type,
            query_subtype=query_type,
        )

        result["Provider"] = provider_name or self.__class__.__name__
        result["Result"] = bool(self._nodelist)
        result["Reference"] = self._BASE_URL

        if not result["Status"] and not self._nodelist:
            result["Details"] = "Could not download the Tor exit node list."
            result["Status"] = LookupStatus.QUERY_FAILED.value

        if result["Status"]:
            return pd.DataFrame([result])

        if result["IocType"] == "ipv6":
            ioc = str(ip_address(ioc))
            result["Reference"] = self._IPV6_URL
        tor_node = self._nodelist.get(ioc)

        if tor_node:
            result["Severity"] = ResultSeverity.warning.name
            result["Details"] = {
                "NodeID": tor_node["ExitNode"],
                "LastStatus": tor_node["LastStatus"],
            }
            result["RawResult"] = tor_node
        else:
            result["Details"] = "Not found."
        return pd.DataFrame([result])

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
        del response
        return (True, ResultSeverity.information, None)
