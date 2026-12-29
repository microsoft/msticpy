# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""Test time series anomalies module."""
from collections import Counter
from datetime import datetime, timedelta

import numpy as np
import pandas as pd
import pytest
import pytest_check as check
from bokeh.embed import json_item

from msticpy.analysis import timeseries
from msticpy.common.timespan import TimeSpan
from msticpy.vis.timeseries import display_timeseries_anomalies

from ..unit_test_lib import get_test_data_path

__author__ = "Ian Hellen"

# pylint: disable=redefined-outer-name


@pytest.fixture(scope="module")
def df_data():
    """Input dataframe."""
    df_path = get_test_data_path().joinpath("time_series.csv")
    return pd.read_csv(str(df_path), parse_dates=["TimeGenerated"])


def test_ts_anomalies_stl(df_data):
    """Test ts_anomalies_stl function."""
    results = timeseries.ts_anomalies_stl(
        df_data, time_column="TimeGenerated", data_column="TotalBytesSent"
    )
    check.equal(len(results.query("anomalies == 1")), 3)
    check.equal(len(results.query("anomalies == -1")), 5)
    check.is_true(results.loc[results["anomalies"] == -1, "score"].le(-3).all())

    check.is_in("residual", results.columns)
    check.is_in("trend", results.columns)
    check.is_in("seasonal", results.columns)
    check.is_in("weights", results.columns)
    check.is_in("baseline", results.columns)
    check.is_in("score", results.columns)
    check.is_in("anomalies", results.columns)

    # check pd accessor equivalent
    results = df_data.mp_timeseries.analyze(
        time_column="TimeGenerated", data_column="TotalBytesSent"
    )
    pd.testing.assert_series_equal(
        results["anomalies"], results.mp_timeseries.apply_threshold(threshold=3)["anomalies"]
    )


def test_anomaly_periods(df_data):
    """Test extracting periods."""

    time_spans = df_data.mp_timeseries.analyze(
        time_column="TimeGenerated", data_column="TotalBytesSent"
    ).mp_timeseries.anomaly_periods()
    check.equal(len(time_spans), 3)
    check.is_instance(time_spans[0], TimeSpan)


def test_kql_criteria(df_data):
    """Test kql criteria generation."""
    expected = "| where TimeGenerated between (datetime(2019-05-13 16:00:00+00:00) .. datetime(2019-05-13 18:00:00+00:00)) or"
    kql = df_data.mp_timeseries.kql_periods()
    check.is_true(kql.startswith(expected))
    count_words = Counter(kql.split(" "))
    check.equal(count_words["between"], 3)


def test_kql_criteria_time_column(df_data):
    """Test that the KQL filter uses the name of the time column."""
    expected = df_data.mp_timeseries.kql_periods()
    kql = df_data.rename(columns={"TimeGenerated": "EventTime"}).mp_timeseries.kql_periods(
        time_column="EventTime"
    )
    check.is_not_in("TimeGenerated", kql)
    check.equal(kql, expected.replace("TimeGenerated", "EventTime"))


def test_kql_criteria_no_anomalies(df_data):
    """Test that the KQL filter is valid and matches nothing without anomalies."""
    kql = df_data.assign(anomalies=0).mp_timeseries.kql_periods()
    check.equal(kql, "| where false")


def test_new_threshold(df_data):
    """Test applying new threshold."""
    old_anoms = len(df_data[df_data["anomalies"] == 1])
    check.equal(old_anoms, 3)

    new_anoms = df_data.mp_timeseries.apply_threshold(threshold=2)
    check.equal(len(new_anoms.query("anomalies != 0")), 7)
    check.equal(len(new_anoms.query("anomalies == 1")), 3)
    check.equal(len(new_anoms.query("anomalies == -1")), 4)

    new_anoms = df_data.mp_timeseries.apply_threshold(threshold=2, threshold_low=1)
    check.equal(new_anoms.query("anomalies != 0").shape, (12, 5))


def test_ts_anomalies_seasonal_zero():
    """Test ts_anomalies_stl handles seasonal == 0 case correctly."""
    # Create synthetic data with a case where seasonal could be zero
    # Create a simple time series with minimal seasonal variation
    dates = [datetime(2019, 1, 1) + timedelta(hours=i) for i in range(100)]
    # Create data with some anomalies but potentially zero seasonal component
    values = [100 + i * 0.1 + np.random.normal(0, 5) for i in range(100)]
    # Add a clear spike
    values[50] = 200

    df = pd.DataFrame({
        "TimeGenerated": dates,
        "value": values
    })

    # Run the analysis - this should not raise an error even if seasonal == 0
    results = timeseries.ts_anomalies_stl(
        df, time_column="TimeGenerated", data_column="value", seasonal=7, period=24
    )

    # Verify that anomalies column exists and contains only valid values (0, 1, -1)
    check.is_in("anomalies", results.columns)
    check.is_true(results["anomalies"].dtype == "int64")
    check.is_true(results["anomalies"].isin([0, 1, -1]).all())
    # Ensure no NaN values in anomalies column
    check.equal(results["anomalies"].isna().sum(), 0)


def test_pd_accessors(df_data):
    """Test accessors have imported docs."""
    for func_name in ("analyze", "anomaly_periods", "apply_threshold", "kql_periods"):
        func = getattr(df_data.mp_timeseries, func_name)
        check.greater(len(func.__doc__.split("\n")), 2)


def test_display_timeseries(df_data):
    """Basic test of plot without error."""
    display_timeseries_anomalies(df_data)
    display_timeseries_anomalies(
        df_data.rename(columns={"TimeGenerated": "timestamp"}), time_column="timestamp"
    )

    df_data.mp_timeseries.plot()


def test_ts_anomalies_stl_scores_are_unit_invariant(df_data):
    """STL scores and anomaly flags should not depend on measurement units."""
    byte_results = timeseries.ts_anomalies_stl(
        df_data,
        time_column="TimeGenerated",
        data_column="TotalBytesSent",
    )

    gb_data = df_data.copy()
    gb_data["TotalBytesSent"] = gb_data["TotalBytesSent"] / 1_000_000_000
    gb_results = timeseries.ts_anomalies_stl(
        gb_data,
        time_column="TimeGenerated",
        data_column="TotalBytesSent",
    )

    assert np.isfinite(byte_results["score"]).sum() == 840
    assert np.isfinite(gb_results["score"]).sum() == 840

    np.testing.assert_allclose(
        byte_results["score"],
        gb_results["score"],
        rtol=1e-5,
        atol=1e-8,
    )
    np.testing.assert_array_equal(
        byte_results["anomalies"],
        gb_results["anomalies"],
    )


@pytest.mark.parametrize("dtype", ["float64", "Float32"])
def test_stl_keeps_observed_values(dtype: str) -> None:
    """Retain fractional readings, missing samples and the input column's dtype."""
    observed = pd.Series(np.linspace(0.125, 0.875, 72), name="traffic", dtype=dtype)
    observed.iloc[10] = np.nan
    readings = observed.to_frame()
    readings["time"] = pd.date_range("2024-01-01", periods=len(readings), freq="h")

    result = readings.mp_timeseries.analyze(time_column="time", data_column="traffic")

    pd.testing.assert_series_equal(result["traffic"], observed)


def test_stl_complex_observations_remain_plottable(monkeypatch) -> None:
    """Complex inputs keep their historical real coordinates in the output plot."""
    real = np.arange(72)
    readings = pd.DataFrame(
        {"value": real + 1j, "time": pd.date_range("2024-01-01", periods=len(real), freq="h")}
    )
    result = readings.mp_timeseries.analyze(time_column="time", data_column="value")
    np.testing.assert_array_equal(result["value"], real)
    monkeypatch.setattr("msticpy.vis.timeseries.output_notebook", lambda: None)
    monkeypatch.setattr("msticpy.vis.timeseries.show", lambda plot: None)

    plot = result.mp_timeseries.plot(y="value", time_column="time", range_tool=False)
    assert json_item(plot)["doc"]
