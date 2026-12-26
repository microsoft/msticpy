# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
import os

import pandas as pd
import pytest
from pytest import raises

from msticpy.common.exceptions import MsticpyException
from msticpy.transform import cmd_line as cl

from ..unit_test_lib import TEST_DATA_PATH


def test_risky_cmd_line():
    input_file = os.path.join(TEST_DATA_PATH, "sudo_data.csv")
    input_df = pd.read_csv(input_file)
    output = cl.risky_cmd_line(events=input_df, log_type="Syslog")
    assert len(output) >= 1  # nosec
    assert type(output) == dict  # nosec
    assert output["2019-07-05T18:19:52.873Z"] == "/bin/bash"  # nosec
    with raises(MsticpyException):
        cl.risky_cmd_line(events=input_df, log_type="Syslog", cmd_field="Test")


def test_cmd_speed():
    input_file = os.path.join(TEST_DATA_PATH, "sudo_data_speed.csv")
    input_df = pd.read_csv(input_file, parse_dates=["TimeGenerated"])
    output = cl.cmd_speed(cmd_events=input_df, cmd_field="Command", events=6)
    assert len(output) == 1  # nosec
    commands, delta = output[0][0]
    assert len(commands) == 6  # nosec
    assert delta == pd.Timedelta(seconds=2)  # nosec
    with raises(MsticpyException):
        output = cl.cmd_speed(cmd_events=input_df, cmd_field="Test")


def _speed_events(offsets):
    start = pd.Timestamp("2026-01-01 10:00:00")
    return pd.DataFrame(
        {
            "TimeGenerated": [start + pd.Timedelta(seconds=offset) for offset in offsets],
            "Command": [f"command at {offset}" for offset in offsets],
        }
    )


@pytest.mark.parametrize(
    "offsets, events, expected",
    [
        (range(4), 5, []),
        (range(5), 5, [0]),
        (range(6), 5, [1, 0]),
        ([0, 1, 2, 3, 5], 5, []),
        ([0, 1, 2, 3, 4, 3600], 5, [0]),
        ([0, 1], 2, [0]),
    ],
)
@pytest.mark.parametrize("order", ["oldest_first", "newest_first"])
def test_cmd_speed_window(offsets, events, expected, order):
    data = _speed_events(sorted(offsets, reverse=order == "newest_first"))
    output = cl.cmd_speed(cmd_events=data, cmd_field="Command", time=5, events=events)
    assert [start for item in output for start in item] == expected
    for item in output:
        for commands, delta in item.values():
            times = commands["TimeGenerated"]
            assert len(commands) == events
            assert times.is_monotonic_increasing
            assert delta == times.iloc[-1] - times.iloc[0]


@pytest.mark.parametrize("step", [3600, -3600])
def test_cmd_speed_ignores_slow_commands(step):
    data = _speed_events([index * step for index in range(30)])
    assert cl.cmd_speed(cmd_events=data, cmd_field="Command") == []


def test_cmd_speed_leaves_input_unchanged():
    data = _speed_events([3, 2, 1, 0])
    data.loc[1, "Command"] = ""
    original = data.copy(deep=True)
    output = cl.cmd_speed(cmd_events=data, cmd_field="Command", events=3)
    assert output[0][0][0]["Command"].tolist() == [f"command at {i}" for i in (0, 1, 3)]
    pd.testing.assert_frame_equal(data, original)


@pytest.mark.parametrize("events", [1, 0, -1])
def test_cmd_speed_rejects_too_few_events(events):
    with raises(MsticpyException):
        cl.cmd_speed(cmd_events=_speed_events([0, 60]), cmd_field="Command", events=events)


def test_syslog_risky_actions():
    input_file = os.path.join(TEST_DATA_PATH, "syslog_data.csv")
    input_df = pd.read_csv(input_file)
    risky_stuff = os.path.join(TEST_DATA_PATH, "risky_stuff_custom.json")
    output = cl.risky_cmd_line(
        events=input_df,
        log_type="Syslog",
        cmd_field="SyslogMessage",
        detection_rules=risky_stuff,
    )
    assert len(output) >= 1  # nosec
    assert type(output) == dict  # nosec
