# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""Tor exit nodes provider test class."""

from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timedelta, timezone

import httpx
import pytest
import respx

from msticpy.context.lookup_result import LookupStatus
from msticpy.context.tiproviders.tor_exit_nodes import Tor

# pylint: disable=protected-access, redefined-outer-name

_TOR_IP = "185.220.101.1"
_NEW_TOR_IP = "185.220.101.2"
_OTHER_IP = "104.117.0.237"
_TOR_IPV6 = "2a0b:f4c2:1::a"
_IPV6_LIST = "2a0b:f4c2:1::a/127\n2a0b:f4c2:2::1/128\n"
_EXPIRED = datetime.min.replace(tzinfo=timezone.utc)


def _exit_addresses(ip_addr: str) -> str:
    """Return a Tor project exit list with one node."""
    return (
        "ExitNode 0011BD2485AD45D984EC4159C88FC066E5E3300E\n"
        "Published 2026-12-20 10:00:00\n"
        "LastStatus 2026-12-20 11:00:00\n"
        f"ExitAddress {ip_addr} 2026-12-20 11:05:00\n"
    )


@pytest.fixture
def tor(monkeypatch):
    """Return Tor provider with an empty cache."""
    monkeypatch.setattr(Tor, "_nodelist", {})
    monkeypatch.setattr(Tor, "_next_update", _EXPIRED)
    return Tor()


def _lookup(provider: Tor, ioc: str, ioc_type: str = "ipv4") -> dict:
    """Return the lookup result for `ioc` as a dictionary."""
    if "ipv6" not in respx.routes:
        respx.get(Tor._IPV6_URL, name="ipv6").respond(text="")
    return provider.lookup_ioc(ioc, ioc_type=ioc_type).iloc[0].to_dict()


_FAILURES = [
    pytest.param({"side_effect": httpx.ConnectError("no route")}, id="connect-error"),
    pytest.param({"side_effect": httpx.ReadTimeout("too slow")}, id="timeout"),
    pytest.param(
        {"return_value": httpx.Response(503, text="<html>\nUnavailable\n</html>")},
        id="http-error",
    ),
]


@respx.mock
def test_lookup_uses_tor_project_list(tor):
    """Test lookups with the main list, which is downloaded once."""
    main = respx.get(Tor._BASE_URL).respond(text=_exit_addresses(_TOR_IP))

    found = _lookup(tor, _TOR_IP)
    not_found = _lookup(tor, _OTHER_IP)

    assert found["Severity"] == "warning"
    assert found["Details"]["NodeID"] == "0011BD2485AD45D984EC4159C88FC066E5E3300E"
    assert not_found["Severity"] == "information"
    assert not_found["Details"] == "Not found."
    assert not_found["Status"] == LookupStatus.OK.value
    assert main.call_count == 1


@respx.mock
@pytest.mark.parametrize("failure", _FAILURES)
def test_fallback_to_alternate_list(tor, failure):
    """Test that the alternate list is used if the main list is unavailable."""
    respx.get(Tor._BASE_URL).mock(**failure)
    respx.get(Tor._ALT_URL).respond(text=f"{_TOR_IP}\n{_NEW_TOR_IP}\n")

    result = _lookup(tor, _TOR_IP)

    assert result["Severity"] == "warning"
    assert result["Status"] == LookupStatus.OK.value
    assert set(Tor._nodelist) == {_TOR_IP, _NEW_TOR_IP}


@respx.mock
@pytest.mark.parametrize("failure", _FAILURES)
def test_no_list_is_reported_as_failure(tor, failure):
    """Test that a lookup without any list is not reported as 'Not found'."""
    main = respx.get(Tor._BASE_URL).mock(**failure)
    respx.get(Tor._ALT_URL).mock(**failure)

    results = [_lookup(tor, ioc) for ioc in (_TOR_IP, _OTHER_IP)]

    for result in results:
        assert not result["Result"]
        assert result["Status"] == LookupStatus.QUERY_FAILED.value
        assert result["Details"] == "Could not download the Tor exit node list."
    # the second lookup should not wait for another failing download
    assert main.call_count == 1


@respx.mock
def test_retry_after_failure(tor, monkeypatch):
    """Test that the download is tried again when the retry interval has passed."""
    main = respx.get(Tor._BASE_URL).mock(side_effect=httpx.ConnectError("no route"))
    respx.get(Tor._ALT_URL).mock(side_effect=httpx.ConnectError("no route"))
    _lookup(tor, _TOR_IP)
    assert Tor._next_update <= datetime.now(timezone.utc) + Tor._RETRY_INTERVAL

    main.mock(return_value=httpx.Response(200, text=_exit_addresses(_TOR_IP)))
    monkeypatch.setattr(Tor, "_next_update", _EXPIRED)

    assert _lookup(tor, _TOR_IP)["Severity"] == "warning"


@respx.mock
def test_expired_list_is_refreshed(tor, monkeypatch):
    """Test that an out of date list is replaced."""
    main = respx.get(Tor._BASE_URL).respond(text=_exit_addresses(_TOR_IP))
    assert _lookup(tor, _NEW_TOR_IP)["Severity"] == "information"
    assert Tor._next_update > datetime.now(timezone.utc) + timedelta(days=1)

    main.respond(text=_exit_addresses(_NEW_TOR_IP))
    monkeypatch.setattr(Tor, "_next_update", _EXPIRED)

    assert _lookup(tor, _NEW_TOR_IP)["Severity"] == "warning"
    assert _lookup(tor, _TOR_IP)["Severity"] == "information"


@respx.mock
@pytest.mark.parametrize("failure", _FAILURES)
def test_expired_list_is_kept_if_refresh_fails(tor, monkeypatch, failure):
    """Test that the previous list is still used if it cannot be refreshed."""
    main = respx.get(Tor._BASE_URL).respond(text=_exit_addresses(_TOR_IP))
    _lookup(tor, _TOR_IP)

    main.mock(**{"return_value": None, "side_effect": None, **failure})
    monkeypatch.setattr(Tor, "_next_update", _EXPIRED)

    assert _lookup(tor, _TOR_IP)["Severity"] == "warning"
    assert main.call_count == 2


@respx.mock
def test_parallel_lookups_share_one_download(tor):
    """Test that lookups in several threads wait for a single download."""
    main = respx.get(Tor._BASE_URL).respond(text=_exit_addresses(_TOR_IP))

    with ThreadPoolExecutor(max_workers=8) as executor:
        results = list(executor.map(lambda _: _lookup(tor, _TOR_IP), range(16)))

    assert all(result["Severity"] == "warning" for result in results)
    assert main.call_count == 1


@respx.mock
@pytest.mark.parametrize("ioc", [_TOR_IPV6, "2a0b:f4c2:1::b", "2A0B:F4C2:2:0:0:0:0:1"])
def test_ipv6_exit_nodes(tor, ioc):
    """Test lookups of IPv6 exits, which the main list doesn't have."""
    respx.get(Tor._BASE_URL).respond(text=_exit_addresses(_TOR_IP))
    respx.get(Tor._IPV6_URL, name="ipv6").respond(text=_IPV6_LIST)

    found = _lookup(tor, ioc, "ipv6")

    assert found["Severity"] == "warning"
    assert found["Reference"] == Tor._IPV6_URL
    assert _lookup(tor, "2a0b:f4c2:1::c", "ipv6")["Details"] == "Not found."
    assert _lookup(tor, _TOR_IP)["Severity"] == "warning"


@respx.mock
@pytest.mark.parametrize("failure", _FAILURES)
def test_ipv6_nodes_are_kept_if_refresh_fails(tor, monkeypatch, failure):
    """Test that a failing IPv6 download affects neither list."""
    respx.get(Tor._BASE_URL).respond(text=_exit_addresses(_TOR_IP))
    ipv6 = respx.get(Tor._IPV6_URL, name="ipv6").respond(text=_IPV6_LIST)
    _lookup(tor, _TOR_IPV6, "ipv6")

    ipv6.mock(**{"return_value": None, "side_effect": None, **failure})
    monkeypatch.setattr(Tor, "_next_update", _EXPIRED)

    assert _lookup(tor, _TOR_IPV6, "ipv6")["Severity"] == "warning"
    assert _lookup(tor, _TOR_IP)["Severity"] == "warning"
    assert ipv6.call_count == 2
