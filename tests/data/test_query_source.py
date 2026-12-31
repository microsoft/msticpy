# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""datq query test class."""
import os
import re
import unittest
import warnings
from datetime import datetime, timedelta, timezone
from typing import Any, Optional, Tuple, Union

import pandas as pd
import pytest
import pytest_check as check
from dateutil.relativedelta import relativedelta

from msticpy.data.core.data_providers import DriverBase, QueryProvider
from msticpy.data.core.query_source import QuerySource

_SPLUNK_IMP_OK = False
try:
    from msticpy.data.drivers import splunk_driver

    _SPLUNK_IMP_OK = True
except ImportError:
    pass

# pylint: disable=protected-access, invalid-name


class UTDataDriver(DriverBase):
    """Test class."""

    def __init__(self, **kwargs):
        """Initialize new instance."""
        super().__init__(**kwargs)
        self._kwargs = kwargs
        self._loaded = True
        self._connected = False

    def connect(self, connection_str: Optional[str] = None, **kwargs):
        """Test method."""
        del connection_str
        self._connected = True

    def query(
        self, query: str, query_source: QuerySource = None, **kwargs
    ) -> Union[pd.DataFrame, Any]:
        """Test method."""
        del query_source, kwargs
        return pd.DataFrame(data=query, index=[0], columns=["query"])

    def query_with_results(self, query: str, **kwargs) -> Tuple[pd.DataFrame, Any]:
        """Test method."""
        return (pd.DataFrame(data=query, index=[0], columns=["query"]), query)


_test_data_folders = [
    d for d, _, _ in os.walk(os.getcwd()) if d.endswith("/tests/testdata")
]
if len(_test_data_folders) == 1:
    _TEST_DATA = _test_data_folders[0]
else:
    _TEST_DATA = "./tests/testdata"


class TestQuerySource(unittest.TestCase):
    """Unit test class."""

    provider = None

    def setUp(self):
        """Intialize test."""
        provider = UTDataDriver()
        self.assertTrue(provider.loaded)
        provider.connect("testuri")
        self.assertTrue(provider.connected)
        self.provider = provider
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", category=UserWarning)
            self.la_provider = QueryProvider(
                data_environment="LogAnalytics", driver=self.provider
            )
        self.query_sources = self.la_provider.query_store.data_families

    def test_date_formatters_datetime_no_tz(self):
        """Test date formatting standard date."""
        # standard date
        test_end = datetime.now(tz=None)
        test_start = test_end - timedelta(days=1)
        check_dt_str = test_start.isoformat(sep="T") + "Z"
        q_src = self.query_sources["SecurityAlert"]["list_related_alerts"]
        query = q_src.create_query(start=test_start, end=test_end)
        self.assertIn(check_dt_str, query)

    def test_date_formatters_datetime(self):
        """Test date formatting standard date."""
        # standard date
        test_end = datetime.now(tz=timezone.utc)
        test_start = test_end - timedelta(days=1)
        check_dt_str = test_start.isoformat(sep="T")
        q_src = self.query_sources["SecurityAlert"]["list_related_alerts"]
        query = q_src.create_query(start=test_start, end=test_end)
        self.assertIn(check_dt_str, query)

    def test_date_formatters_datestring(self):
        """Test date formatting ISO date string."""
        test_end = datetime.now(tz=timezone.utc)
        test_start = test_end - timedelta(days=1)
        check_dt_str = test_start.isoformat(sep="T")
        start = test_start.isoformat()
        q_src = self.query_sources["SecurityAlert"]["list_related_alerts"]
        query = q_src.create_query(start=start, end=test_end)
        self.assertIn(check_dt_str, query)

        start = str(test_start)
        query = q_src.create_query(start=start, end=test_end)
        self.assertIn(check_dt_str, query)

    def test_date_formatters_off_1day(self):
        """Test date formatting Offset -1 day."""
        test_end = datetime.now(tz=timezone.utc)
        q_src = self.query_sources["SecurityAlert"]["list_related_alerts"]
        query = q_src.create_query(start=-1, end=0)
        check_date = test_end - timedelta(1)
        check_date_str = check_date.isoformat(sep="T") + "Z"
        # check that date + hours are correct
        check_date_str = check_date_str.split(":", 1)[0]
        self.assertIn(check_date_str, query)

    def test_date_formatters_off_1day_str(self):
        """Test date formatting Offset -1 day as string."""
        test_dt = datetime.now(tz=timezone.utc)
        q_src = self.query_sources["SecurityAlert"]["list_related_alerts"]
        query = q_src.create_query(start="-1d", end=test_dt)
        check_date = test_dt - timedelta(1)
        check_date_str = check_date.isoformat(sep="T") + "Z"
        check_date_str = check_date_str.split(":", 1)[0]
        self.assertIn(check_date_str, query)

    def test_date_formatters_off_1week_str(self):
        """Test date formatting Offset -1 week."""
        test_dt = datetime.now(tz=timezone.utc)
        q_src = self.query_sources["SecurityAlert"]["list_related_alerts"]
        query = q_src.create_query(start="-1w", end=test_dt)
        check_date = test_dt - timedelta(7)
        check_date_str = check_date.isoformat(sep="T") + "Z"
        check_date_str = check_date_str.split(":", 1)[0]
        self.assertIn(check_date_str, query)

    def test_date_formatters_off_1wk_rnd_dn(self):
        """Test date formatting Offset -1 week rounded to day."""
        test_dt = datetime.now(tz=timezone.utc)
        q_src = self.query_sources["SecurityAlert"]["list_related_alerts"]
        query = q_src.create_query(start="-1w@d", end=test_dt)
        check_date = test_dt - timedelta(7)
        check_date_str = check_date.isoformat(sep="T") + "Z"
        check_date_str = check_date_str.split("T", 1)[0] + "T00:00:00"
        self.assertIn(check_date_str, query)

    def test_date_formatters_off_1wk_rnd_up(self):
        """Test date formatting Offset +1 week rounded to day."""
        test_dt = datetime.now(tz=timezone.utc)
        q_src = self.query_sources["SecurityAlert"]["list_related_alerts"]
        query = q_src.create_query(start="1w@d", end=test_dt)
        check_date = test_dt + timedelta(7 + 1)
        check_date_str = check_date.isoformat(sep="T") + "Z"
        check_date_str = check_date_str.split("T", 1)[0] + "T00:00:00"
        self.assertIn(check_date_str, query)

    def test_list_formatter(self):
        """Test for default list formatting."""
        test_end = datetime.now(tz=timezone.utc)
        test_start = test_end - timedelta(days=1)
        q_src = self.query_sources["Azure"]["list_azure_activity_for_ip"]
        ip_address_list = ["192.168.0.1", "192.168.0.2", "192.168.0.3"]
        query = q_src.create_query(
            ip_address_list=ip_address_list, start=test_start, end=test_end
        )

        check_list = ", ".join([f"'{ip}'" for ip in ip_address_list])
        self.assertIn(check_list, query)

        ip_address_list = "192.168.0.1, 192.168.0.2, 192.168.0.3"
        query = q_src.create_query(
            ip_address_list=ip_address_list, start=test_start, end=test_end
        )
        self.assertIn(check_list, query)

        int_list = [1, 2, 3, 4]
        query = q_src.create_query(
            ip_address_list=int_list, start=test_start, end=test_end
        )
        check_list = ", ".join([str(i) for i in int_list])
        self.assertIn(check_list, query)


@pytest.mark.skipif(not _SPLUNK_IMP_OK, reason="Partial msticpy install")
def test_cust_formatters_splunk():
    """Test SplunkDriver formatting."""
    provider = UTDataDriver()
    provider.connect("testuri")
    la_provider = QueryProvider(data_environment="LogAnalytics", driver=provider)
    query_sources = la_provider.query_store.data_families

    splunk_provider = QueryProvider(data_environment="Splunk", driver=provider)
    splunk_query_sources = splunk_provider.query_store.data_families

    splunk_fmt = {
        "datetime": splunk_driver.SplunkDriver._format_datetime,
        "list": splunk_driver.SplunkDriver._format_list,
    }

    test_end = datetime.now(tz=timezone.utc)
    test_start = test_end - timedelta(days=1)
    ip_address_list = "192.168.0.1, 192.168.0.2, 192.168.0.3"

    check_dt_str = test_start.isoformat(sep=" ")
    # Using an Azure Sentinel query here since we want something
    # that requires a list parameter
    q_src = query_sources["Azure"]["list_azure_activity_for_ip"]
    query = q_src.create_query(
        formatters=splunk_fmt,
        start=test_start,
        end=test_end,
        ip_address_list=ip_address_list,
    )
    check.is_in(check_dt_str, query)

    query = q_src.create_query(
        formatters=splunk_fmt,
        start=test_start,
        end=test_end,
        ip_address_list=ip_address_list,
    )
    # Double-quote list elements
    check_list = ",".join([f'"{ip.strip()}"' for ip in ip_address_list.split(",")])
    check.is_in(check_list, query)

    int_list = [1, 2, 3, 4]
    query = q_src.create_query(
        formatters=splunk_fmt, start=test_start, end=test_end, ip_address_list=int_list
    )
    # Always quoted strings
    check_list = ",".join([f'"{i}"' for i in int_list])
    check.is_in(check_list, query)

    # Use a splunk query to verify timeformat parameter and datetime formatting
    q_src = splunk_query_sources["SplunkGeneral"]["get_events_parameterized"]
    query = q_src.create_query(formatters=splunk_fmt, start=test_start, end=test_end)
    check.is_in('timeformat="%Y-%m-%d %H:%M:%S.%6N"', query)
    check.is_in(f'earliest="{check_dt_str}"', query)


@pytest.fixture(name="alerts_query", scope="module")
def fixture_alerts_query():
    """Return a query with `start` and `end` parameters."""
    driver = UTDataDriver()
    driver.connect("testuri")
    provider = QueryProvider(data_environment="LogAnalytics", driver=driver)
    return provider.query_store.data_families["SecurityAlert"]["list_alerts"]


def _get_query_start(query_source, start):
    """Return the start time in the text of the query."""
    query = query_source.create_query(start=start, end=datetime.now(tz=timezone.utc))
    return pd.Timestamp(re.search(r"datetime\((.+?)\)", query).group(1))


@pytest.mark.parametrize(
    "offset, delta",
    [
        (-7, {"days": -7}),
        ("-7", {"days": -7}),
        ("-1d", {"days": -1}),
        ("-2w", {"weeks": -2}),
        ("-12h", {"hours": -12}),
        (" -12h", {"hours": -12}),
        ("-12h ", {"hours": -12}),
        (" 7 ", {"days": 7}),
        ("- 2 hours", {"hours": -2}),
        ("+2h", {"hours": 2}),
        ("-30m", {"minutes": -30}),
        ("-30 minutes", {"minutes": -30}),
        ("-45s", {"seconds": -45}),
        ("-1mon", {"months": -1}),
        ("-2 months", {"months": -2}),
        ("-1y", {"years": -1}),
    ],
)
def test_datetime_offsets(alerts_query, offset, delta):
    """Test that offsets are relative to the current time."""
    before = datetime.now(tz=timezone.utc) + relativedelta(**delta)
    start = _get_query_start(alerts_query, offset)
    after = datetime.now(tz=timezone.utc) + relativedelta(**delta)

    check.greater_equal(start, before)
    check.less_equal(start, after)


@pytest.mark.parametrize(
    "offset, delta, midnight_of",
    [
        ("-1d@d", {"days": -1}, {}),
        (" -1d@d ", {"days": -1}, {}),
        ("1w@d", {"weeks": 1, "days": 1}, {}),
        ("-1mon@mon", {"months": -1}, {"day": 1}),
        ("1mon@mon", {"months": 1}, {"day": 1, "months": 1}),
        ("-10d@mon", {"days": -10}, {"day": 1}),
        ("-1y@y", {"years": -1}, {"month": 1, "day": 1}),
    ],
)
def test_datetime_offsets_rounded(alerts_query, offset, delta, midnight_of):
    """Test that offsets are rounded to the start of the day, month or year."""
    start = _get_query_start(alerts_query, offset)

    expected = datetime.now(tz=timezone.utc) + relativedelta(**delta)
    expected += relativedelta(hour=0, minute=0, second=0, microsecond=0, **midnight_of)
    check.equal(start, expected)


@pytest.mark.parametrize(
    "date_string, expected",
    [
        ("2026-12-01", "2026-12-01"),
        ("2026-12-01 10:30:00", "2026-12-01 10:30"),
        ("2026-12-01T10:30:00-05:00", "2026-12-01 15:30"),
        ("5 Sep 2026", "2026-09-05"),
        ("1 March 2026", "2026-03-01"),
    ],
)
def test_datetime_strings(alerts_query, date_string, expected):
    """Test that date strings are not taken for offsets."""
    start = _get_query_start(alerts_query, date_string)

    check.equal(start, pd.Timestamp(expected, tz="UTC"))


@pytest.mark.parametrize(
    "make_value",
    [
        lambda: ("a", "b"),
        lambda: {"a": 0, "b": 0}.keys(),
        lambda: {0: "a", 1: "b"}.values(),
        lambda: pd.Series(["a", "b"], index=[5, 9]),
        lambda: pd.Series(["a", "b"], dtype="category"),
        lambda: pd.Index(["a", "b"]),
        lambda: pd.Series(["a", "b", "a"]).unique(),
        lambda: pd.Series(["a", "b"]).to_numpy(),
    ],
    ids=[
        "tuple",
        "keys",
        "values",
        "series",
        "categorical",
        "index",
        "unique",
        "ndarray",
    ],
)
@pytest.mark.parametrize(
    "formatters, expected",
    [
        (None, "'a', 'b'"),
        ({"list": lambda items: "|".join(items)}, "a|b"),
    ],
)
def test_list_param_list_like_values(make_value, formatters, expected):
    """Every list-like value is expanded into its items."""
    source = QuerySource(
        "test",
        {"args": {"query": "in ({ids})"}, "parameters": {"ids": {"type": "list"}}},
        {},
        {},
    )
    query = source.create_query(formatters=formatters, ids=make_value())
    assert query == f"in ({expected})"


def test_list_param_range():
    """A range is expanded into its numbers."""
    source = QuerySource(
        "test",
        {"args": {"query": "in ({ids})"}, "parameters": {"ids": {"type": "list"}}},
        {},
        {},
    )
    assert source.create_query(ids=range(4624, 4626)) == "in (4624, 4625)"


@pytest.mark.parametrize("value", [{"a"}, frozenset({"a"}), ["a"], "a"])
def test_list_param_single_item(value):
    """Sets, lists and strings with one item give one quoted item."""
    source = QuerySource(
        "test",
        {"args": {"query": "in ({ids})"}, "parameters": {"ids": {"type": "list"}}},
        {},
        {},
    )
    assert source.create_query(ids=value) == "in ('a')"
