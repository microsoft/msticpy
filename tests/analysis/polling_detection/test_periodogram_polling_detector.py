# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""
Test polling detection module

The g test outputs are tested against the fisher.g.test.single function in the GeneCycle R package.

The code for this is located at https://github.com/cran/GeneCycle/blob/master/R/fisher.g.test.R
"""
import unittest.mock as mock
from datetime import datetime

import numpy as np
import pandas as pd
import pytest
from scipy import signal

from msticpy.analysis import polling_detection as poll

__author__ = "Daniel Yates"


## #### ##
## init ##
## #### ##
@pytest.mark.parametrize(
    "copy, equality_assertion",
    [(True, lambda x, y: x != y), (False, lambda x, y: x == y)],
)
def test_df_copied(copy, equality_assertion):
    null_df = pd.DataFrame()

    per = poll.PeriodogramPollingDetector(null_df, copy=copy)

    assert equality_assertion(id(null_df), id(per.data))


## ###### ##
## g_test ##
## ###### ##


@pytest.mark.parametrize(
    "exclude_pi, expected", [(True, 0.5857339), (False, 0.5357916)]
)
def test_g_test_small_sample(exclude_pi, expected):
    test_power_spectral_density = [10, 60, 20, 30, 40, 10, 10, 10]

    null_df = pd.DataFrame()

    per = poll.PeriodogramPollingDetector(null_df)
    _, pval = per._g_test(test_power_spectral_density, exclude_pi=exclude_pi)

    assert round(pval, 7) == expected


@pytest.mark.parametrize("exclude_pi, expected", [(True, 1), (False, 1)])
def test_g_test_large_sample(exclude_pi, expected):
    test_power_spectral_density = [10, 60, 20, 30, 40, 10, 10, 10] * 200

    null_df = pd.DataFrame()

    per = poll.PeriodogramPollingDetector(null_df)
    _, pval = per._g_test(test_power_spectral_density,  exclude_pi=exclude_pi)

    assert round(pval, 7) == expected


@pytest.mark.parametrize(
    "power_spectral_density, expected",
    [
        ([70, 10, 10, 10], 0.108),
        ([45, 40, 5, 5, 5], 0.4565312),
        ([100, 0, 0, 0], 0),
        ([100], 1),
    ],
)
def test_g_test_includes_every_term(power_spectral_density, expected):
    per = poll.PeriodogramPollingDetector(pd.DataFrame())
    _, pval = per._g_test(power_spectral_density, exclude_pi=False)

    assert pval == pytest.approx(expected, abs=1e-7)


@pytest.mark.parametrize("length", [10, 127, 300, 700])
def test_g_test_flat_spectrum_is_not_significant(length):
    per = poll.PeriodogramPollingDetector(pd.DataFrame())
    _, pval = per._g_test(np.ones(length), exclude_pi=False)

    assert pval == pytest.approx(1)


@pytest.mark.parametrize("length", [8, 9, 16, 17, 64])
def test_g_test_false_positive_rate_on_noise(length):
    rng = np.random.default_rng(10)
    per = poll.PeriodogramPollingDetector(pd.DataFrame())
    p_values = np.array(
        [
            per._g_test(signal.periodogram(noise)[1][1:], exclude_pi=length % 2 == 0)[1]
            for noise in rng.normal(size=(2000, length))
        ]
    )

    assert np.mean(p_values <= 0.05) == pytest.approx(0.05, abs=0.02)
    assert np.mean(p_values <= 0.5) == pytest.approx(0.5, abs=0.05)


## ################### ##
## _detect_polling_arr ##
## ################### ##


def test__detect_polling_arr_significant(periodic_data):
    per = poll.PeriodogramPollingDetector(periodic_data)

    ts = per.data["timestamps"]

    p_value, _, _ = per._detect_polling_arr(ts, min(ts), max(ts))

    assert p_value < 0.01


def test__detect_polling_arr_non_significant(non_periodic_data):
    per = poll.PeriodogramPollingDetector(non_periodic_data)

    ts = per.data["timestamps"]

    p_value, _, _ = per._detect_polling_arr(ts, min(ts), max(ts))

    assert p_value > 0.5


def test__detect_polling_arr_multiple_observations_per_second(periodic_data):
    periodic_data_add_obs = pd.concat(
        [periodic_data, periodic_data.sample(n=10000, replace=True)]
    )
    per = poll.PeriodogramPollingDetector(periodic_data)

    ts = per.data["timestamps"]

    p_value, _, _ = per._detect_polling_arr(ts, min(ts), max(ts))

    per_add_obs = poll.PeriodogramPollingDetector(periodic_data_add_obs)

    ts_add_obs = per_add_obs.data["timestamps"]

    p_value_add_obs, _, _ = per_add_obs._detect_polling_arr(
        ts_add_obs, min(ts_add_obs), max(ts_add_obs)
    )

    assert p_value == p_value_add_obs


def test_detect_polling_arr_returns_frequency(periodic_data):
    per = poll.PeriodogramPollingDetector(periodic_data)

    ts = per.data["timestamps"]

    _, freq, freq_reciprocal = per._detect_polling_arr(ts, min(ts), max(ts))

    assert round(freq, 6) == 0.016667
    assert round(freq_reciprocal, 6) == 59.999306


@pytest.mark.parametrize("gap", [2, 3, 4, 5, 60, 255, 300, 1000])
def test_detect_polling_arr_two_events_are_not_significant(gap):
    per = poll.PeriodogramPollingDetector(pd.DataFrame())

    p_value, _, _ = per._detect_polling_arr(np.array([0, gap]), 0, gap)

    assert p_value == pytest.approx(1)


@pytest.mark.parametrize("timestamps", [[5], [5, 5], [0, 1], list(range(100))])
def test_detect_polling_arr_constant_series(timestamps):
    per = poll.PeriodogramPollingDetector(pd.DataFrame())

    p_value, freq, interval = per._detect_polling_arr(
        np.array(timestamps), min(timestamps), max(timestamps)
    )

    assert p_value == 1
    assert np.isnan(freq)
    assert np.isnan(interval)


@pytest.mark.parametrize("end", [44, 100, 114])
def test_detect_polling_arr_two_second_beacon_is_not_tested(end):
    per = poll.PeriodogramPollingDetector(pd.DataFrame())

    p_value, _, _ = per._detect_polling_arr(np.arange(0, end + 1, 2), 0, end)

    assert p_value == 1


@pytest.mark.parametrize("gap", [3, 10, 60])
def test_detect_polling_arr_short_beacon_is_significant(gap):
    per = poll.PeriodogramPollingDetector(pd.DataFrame())
    timestamps = np.arange(0, gap * 20, gap)

    p_value, _, _ = per._detect_polling_arr(timestamps, 0, timestamps[-1])

    assert 0 <= p_value < 0.01


## ############## ##
## detect_polling ##
## ############## ##


def test_detect_polling_periodic_df(periodic_data):
    per = poll.PeriodogramPollingDetector(periodic_data)

    per.detect_polling("timestamps")

    assert all(per.data["p_value"] < 0.01)

    assert all(per.data["dominant_frequency"].round(6) == 0.016667)

    assert all(per.data["dominant_interval"].round(0) == 60)


def test_detect_polling_non_periodic_df(non_periodic_data):
    per = poll.PeriodogramPollingDetector(non_periodic_data)
    per.detect_polling("timestamps")

    assert all(per.data["p_value"].unique() > 0.5)


def test_detect_polling_on_grouped_df(periodic_data, non_periodic_data):
    df = pd.concat([periodic_data, non_periodic_data])

    per = poll.PeriodogramPollingDetector(df)
    per.detect_polling("timestamps", groupby="edges")

    assert all(per.data[per.data["edges"] == "periodic_edge"]["p_value"].values < 0.01)
    assert all(
        per.data[per.data["edges"] == "non_periodic_edge"]["p_value"].values > 0.5
    )


def test_detect_polling_groups_with_few_events():
    beacon = pd.DataFrame({"edges": "beacon", "timestamps": range(0, 600, 10)})
    single = pd.DataFrame({"edges": "single", "timestamps": [5]})
    pair = pd.DataFrame({"edges": "pair", "timestamps": [0, 300]})

    per = poll.PeriodogramPollingDetector(pd.concat([beacon, single, pair]))
    per.detect_polling("timestamps", groupby="edges")

    results = per.data.groupby("edges")["p_value"].first()
    assert len(per.data) == 63
    assert results["beacon"] < 0.01
    assert results["single"] == 1
    assert results["pair"] == pytest.approx(1)


def test_detect_polling_again_with_other_groups():
    data = pd.DataFrame(
        {"src": "a", "dst": ["b", "c"] * 30, "timestamps": range(0, 600, 10)}
    )
    per = poll.PeriodogramPollingDetector(data, copy=True)
    per.detect_polling("timestamps", groupby="src")
    per.detect_polling("timestamps", groupby=["src", "dst"])

    expected = poll.PeriodogramPollingDetector(data, copy=True)
    expected.detect_polling("timestamps", groupby=["src", "dst"])
    assert len(per.data) == len(data)
    pd.testing.assert_frame_equal(per.data, expected.data)


@pytest.mark.parametrize("groupby", ["dst", ["src", "dst"]])
def test_detect_polling_keeps_rows_without_group(groupby):
    data = pd.DataFrame(
        {"src": "a", "dst": ["b"] * 60 + [None] * 5, "timestamps": [*range(0, 600, 10), *range(5)]}
    )
    per = poll.PeriodogramPollingDetector(data, copy=True)
    per.detect_polling("timestamps", groupby=groupby)

    pd.testing.assert_frame_equal(per.data[data.columns], data)
    assert all(per.data["p_value"].iloc[:60] < 0.01)
    assert per.data["p_value"].iloc[60:].isna().all()


## ########### ##
## Integration ##
## ########### ##


@pytest.mark.parametrize("offset, pi_excluded", [(0, False), (1, True)])
@mock.patch.object(poll.PeriodogramPollingDetector, "_g_test", return_value=(0.5, 0.5))
def test_pi_freq_exclusion(g_test, periodic_data, offset, pi_excluded):
    max_ts = periodic_data["timestamps"].max()
    periodic_data = pd.concat(
        [
            periodic_data,
            pd.DataFrame({"edges": ["periodic_edge"], "timestamps": [max_ts + offset]}),
        ]
    )

    per = poll.PeriodogramPollingDetector(periodic_data)
    per.detect_polling("timestamps")

    kwargs = g_test.call_args.kwargs

    assert kwargs["exclude_pi"] == pi_excluded
