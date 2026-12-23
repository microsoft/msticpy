# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""NetAPI TI provider tests.

These cover what the shared parametrized harness in test_tiproviders.py
cannot reach: past and never-listed results, the registered-domain match,
the `rank` query subtype and the request parameters.

No network access. The provider's httpx client is replaced throughout.
"""

from __future__ import annotations

from typing import Any

import httpx
import pytest
import pytest_check as check

from msticpy.context.tiproviders.netapi import NetAPI
from msticpy.context.tiproviders.result_severity import ResultSeverity

__author__ = "Slava Olesik"

pytestmark = pytest.mark.filterwarnings("ignore::DeprecationWarning")

# Answers of the live API on 2026-11-27 (rank: 2026-10-26), trimmed to the fields the provider reads.
_LISTED_NOW: dict[str, Any] = {
    "value": "www.govsafebreakthrough.com",
    "type": "domain",
    "listed_now": True,
    "listed_ever": True,
    "matched_value": "govsafebreakthrough.com",
    "first_seen": "2025-03-18",
    "last_seen": "2026-11-26 16:01:31 UTC",
    "block_reason": "NetAPI: sinkholed malware domain",
    "registrar": {
        "id": 292,
        "name": "MarkMonitor Inc.",
        "brand_name": "MarkMonitor",
    },
}
_LISTED_PAST: dict[str, Any] = {
    "value": "190.196.253.71",
    "type": "ip",
    "listed_now": False,
    "listed_ever": True,
    "matched_value": "190.196.253.71",
    "first_seen": "2026-11-09",
    "last_seen": "2026-11-09 14:23:38 UTC",
    "block_reason": "NetAPI network sensors: infection attempt",
    "registrar": None,
}
_NOT_LISTED: dict[str, Any] = {
    "value": "github.com",
    "type": "domain",
    "listed_now": False,
    "listed_ever": False,
}
_RANK_IN: dict[str, Any] = {
    "domain": "github.com",
    "in_top_1m": True,
    "rank": 11,
    "snapshot_date": "2026-10-26",
}
_RANK_OUT: dict[str, Any] = {
    "domain": "000359.xyz",
    "in_top_1m": False,
    "rank": None,
    "snapshot_date": "2026-10-26",
}


class _Response(httpx.Response):
    """Mocked httpx response."""

    def __init__(self, json_data: Any, status_code: int = 200) -> None:
        self.json_data = json_data
        self.status_code = status_code
        # str(response) reads the reason phrase from here on a failed lookup.
        self.extensions = {}

    def json(self) -> Any:  # noqa: D102
        return self.json_data


class _Client:
    """Mock httpx client that records every request it is given."""

    def __init__(self, data: Any, status_code: int = 200) -> None:
        self.data = data
        self.status_code = status_code
        self.requests: list[dict[str, Any]] = []

    def get(self, *args, **kwargs) -> _Response:
        """Return the canned response and record the call."""
        self.requests.append(
            {
                "url": kwargs.get("url") or (args[0] if args else ""),
                "params": kwargs.get("params", {}),
                "headers": kwargs.get("headers", {}),
            },
        )
        return _Response(self.data, self.status_code)


def _lookup(
    data: Any,
    ioc: str,
    ioc_type: str,
    query_type: str | None = None,
    status_code: int = 200,
) -> tuple[dict[str, Any], _Client]:
    """Run one lookup against a mock client and return the result row."""
    provider = NetAPI()
    client = _Client(data, status_code)
    provider._httpx_client = client  # type: ignore[assignment]
    result = provider.lookup_ioc(ioc, ioc_type, query_type)
    return result.to_dict(orient="records")[0], client


def test_current_listing_is_high_severity():
    """A host listed within the last 48 hours is a current listing."""
    row, client = _lookup(_LISTED_NOW, "www.govsafebreakthrough.com", "hostname")

    check.is_true(row["Result"])
    check.equal(row["Severity"], ResultSeverity.high.name)
    check.equal(row["Details"]["Matched Value"], "govsafebreakthrough.com")
    check.equal(row["Details"]["Reported By"], "NetAPI: sinkholed malware domain")
    check.equal(row["Details"]["Registrar"], "MarkMonitor")
    check.equal(
        client.requests[0]["params"],
        {"method": "compromised-check", "value": "www.govsafebreakthrough.com"},
    )
    check.equal(client.requests[0]["url"], "https://netapi.com/api-json/")


def test_past_listing_is_reported_but_not_rated():
    """
    A past listing is mostly an incident that is over.

    It is a hit with its dates, but it must not carry the severity of a
    current listing.
    """
    row, _ = _lookup(_LISTED_PAST, "190.196.253.71", "ipv4")

    check.is_true(row["Result"])
    check.equal(row["Severity"], ResultSeverity.information.name)
    check.is_false(row["Details"]["Listed Now"])
    check.equal(row["Details"]["Last Seen"], "2026-11-09 14:23:38 UTC")


def test_never_listed_is_a_negative_result():
    """A value that was never in the feed is not a hit."""
    row, _ = _lookup(_NOT_LISTED, "github.com", "dns")

    check.is_false(row["Result"])
    check.equal(row["Severity"], ResultSeverity.information.name)
    check.equal(row["Details"], "Not listed, now or in the past.")


@pytest.mark.parametrize(
    ("url", "host"),
    [
        (
            "https://www.govsafebreakthrough.com/login?user=jane@contoso.com#top",
            "www.govsafebreakthrough.com",
        ),
        (
            "http://user:secret@www.govsafebreakthrough.com:8080/a",
            "www.govsafebreakthrough.com",
        ),
        (
            "https://www.govsafebreakthrough.com?next=//contoso.com/",
            "www.govsafebreakthrough.com",
        ),
        ("http://190.196.253.71/bin.sh", "190.196.253.71"),
    ],
)
def test_only_the_host_of_a_url_is_sent(url, host):
    """The path, the query string, the port and credentials stay local."""
    row, client = _lookup(_LISTED_NOW, url, "url")

    check.is_true(row["Result"])
    check.equal(len(client.requests), 1)
    check.equal(client.requests[0]["url"], "https://netapi.com/api-json/")
    check.equal(client.requests[0]["params"], {"method": "compromised-check", "value": host})


@pytest.mark.parametrize("url", ["", "https:///path?x=1", "http://[::1/path"])
def test_url_without_a_host_is_not_sent(url):
    """Nothing is sent when the host cannot be read."""
    with pytest.raises(LookupError):
        NetAPI()._substitute_parms(url, "url")


@pytest.mark.parametrize("ioc_type", ["dns", "hostname"])
def test_rank_subtype_returns_the_top_1m_position(ioc_type):
    """The `rank` subtype asks domain-rank and reports the position."""
    row, client = _lookup(_RANK_IN, "github.com", ioc_type, "rank")

    check.is_true(row["Result"])
    check.equal(row["Details"]["Rank"], 11)
    check.equal(row["Details"]["Snapshot Date"], "2026-10-26")
    check.equal(
        client.requests[0]["params"],
        {"method": "domain-rank", "domain": "github.com"},
    )


def test_domain_outside_the_top_1m_is_not_a_hit():
    """A domain outside the ranking is a negative rank result."""
    row, _ = _lookup(_RANK_OUT, "000359.xyz", "dns", "rank")

    check.is_false(row["Result"])
    check.is_none(row["Details"]["Rank"])


def test_rate_limit_is_not_a_hit():
    """An API error is reported as a failed lookup, never as a listing."""
    error = {"error": {"code": "rate_limited", "message": "Too many requests."}}
    row, _ = _lookup(error, "github.com", "dns", status_code=429)

    check.is_false(row["Result"])
    check.equal(row["Status"], 429)


def test_no_key_and_own_user_agent():
    """The API is keyless, so no auth header is ever sent."""
    _, client = _lookup(_NOT_LISTED, "github.com", "dns")

    headers = client.requests[0]["headers"]
    check.equal(headers.get("User-Agent"), "netapi-msticpy/1.0")
    check.is_false(any(key.lower() == "authorization" for key in headers))


def test_file_hashes_are_not_supported():
    """Hashes are not looked up and no request is made."""
    row, client = _lookup(_NOT_LISTED, "7657fcb7d772448a6d8504e4b20168b7", "md5_hash")

    check.is_false(row["Result"])
    check.equal(client.requests, [])


def test_empty_answer_is_not_a_hit():
    """A 200 with an empty body is reported as not found, not as a listing."""
    row, _ = _lookup({}, "github.com", "dns")

    check.is_false(row["Result"])
    check.equal(row["Details"], "Not found.")
