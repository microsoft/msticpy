# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
import os
import warnings
from pathlib import Path

import pandas as pd
import pytest
from pytest import raises

from msticpy.analysis import syslog_utils as ls
from msticpy.common.exceptions import MsticpyException
from msticpy.common.provider_settings import get_provider_settings
from msticpy.context.geoip import GeoIPDatabaseError
from msticpy.datamodel.entities import Host
from msticpy.transform import cmd_line as cl

from ..unit_test_lib import custom_mp_config, get_test_data_path

_TEST_DATA = get_test_data_path()


def test_cluster_syslog_logons_df():
    input_file = os.path.join(_TEST_DATA, "linux_logons.csv")
    input_df = pd.read_csv(input_file, parse_dates=["TimeGenerated"])
    output = ls.cluster_syslog_logons_df(input_df)
    assert len(output.index) >= 1  # nosec
    with raises(MsticpyException):
        empty_logons = pd.DataFrame(columns=["TimeGenerated", "SyslogMessage"])
        ls.cluster_syslog_logons_df(logon_events=empty_logons)


def _session_event(minute, action, account, service="sshd", **columns):
    return {
        "TimeGenerated": pd.Timestamp("2026-01-01") + pd.Timedelta(minutes=minute),
        "SyslogMessage": f"pam_unix({service}:session): session {action} for user {account}",
        "User": account.split("(")[0],
        **columns,
    }


def _session_minutes(events):
    sessions = ls.cluster_syslog_logons_df(pd.DataFrame(events))
    start = pd.Timestamp("2026-01-01")
    return [
        (row.User, (row.Start - start).seconds // 60, (row.End - start).seconds // 60)
        for row in sessions.itertuples()
    ]


@pytest.mark.parametrize(
    "events, expected",
    [
        pytest.param(
            [
                _session_event(0, "opened", "alice"),
                _session_event(1, "opened", "bob"),
                _session_event(2, "closed", "bob"),
                _session_event(60, "closed", "alice"),
            ],
            [("alice", 0, 60), ("bob", 1, 2)],
            id="session_inside_another",
        ),
        pytest.param(
            [
                _session_event(0, "opened", "alice(uid=1000) by (uid=0)"),
                _session_event(5, "opened", "bob(uid=1001) by (uid=0)"),
                _session_event(10, "closed", "alice"),
                _session_event(15, "closed", "bob"),
            ],
            [("alice", 0, 10), ("bob", 5, 15)],
            id="partial_overlap_with_uid_in_message",
        ),
        pytest.param(
            [
                _session_event(0, "opened", "alice", ProcessID=10),
                _session_event(1, "closed", "alice", ProcessID=99),
                _session_event(5, "closed", "alice", ProcessID=10),
            ],
            [("alice", 0, 5)],
            id="close_of_unknown_process",
        ),
        pytest.param(
            [
                _session_event(0, "opened", "alice", ProcessID=10),
                _session_event(2, "opened", "alice", ProcessID=20),
                _session_event(5, "closed", "alice", ProcessID=10),
                _session_event(9, "closed", "alice", ProcessID=20),
                _session_event(12, "opened", "alice", ProcessID=30),
                _session_event(15, "closed", "alice", ProcessID=30),
            ],
            [("alice", 0, 9), ("alice", 12, 15)],
            id="overlapping_sessions_of_one_user",
        ),
        pytest.param(
            [
                _session_event(0, "opened", "alice", ProcessID=None),
                _session_event(10, "opened", "alice", ProcessID=None),
                _session_event(15, "closed", "alice", ProcessID=None),
            ],
            [("alice", 10, 15)],
            id="missing_close_and_process_id",
        ),
        pytest.param(
            [
                _session_event(0, "opened", "root", service="cron"),
                _session_event(1, "opened", "root", service="sudo"),
                _session_event(2, "closed", "root", service="cron"),
                _session_event(8, "closed", "root", service="sudo"),
            ],
            [("root", 0, 8)],
            id="same_account_in_two_services",
        ),
        pytest.param(
            [
                _session_event(0, "opened", "alice", Computer="host1"),
                _session_event(1, "opened", "alice", Computer="host2"),
                _session_event(3, "closed", "alice", Computer="host2"),
                _session_event(9, "closed", "alice", Computer="host1"),
            ],
            [("alice", 0, 9), ("alice", 1, 3)],
            id="same_user_on_two_computers",
        ),
        pytest.param(
            [
                _session_event(0, "opened", "alice", "systemd-user", ProcessID=10),
                _session_event(7, "closed", "alice", "systemd-user", ProcessID=11),
            ],
            [("alice", 0, 7)],
            id="systemd_user_closed_by_another_process",
        ),
        pytest.param(
            [
                _session_event(3, "closed", "alice"),
                _session_event(3, "opened", "alice"),
                _session_event(1, "closed", "alice"),
            ],
            [("alice", 3, 3)],
            id="close_listed_before_open_at_same_time",
        ),
    ],
)
def test_cluster_syslog_logons_pairs_events(events, expected):
    assert _session_minutes(events) == expected


def test_cluster_syslog_logons_sample_data():
    input_df = pd.read_csv(
        os.path.join(_TEST_DATA, "linux_logons.csv"), parse_dates=["TimeGenerated"]
    )
    sessions = ls.cluster_syslog_logons_df(input_df)
    on_june_7 = sessions[sessions["Start"].dt.strftime("%m-%d") == "06-07"]
    assert [
        (row.User, f"{row.Start:%H:%M:%S}", f"{row.End:%H:%M:%S}")
        for row in on_june_7.itertuples()
    ] == [
        ("peteb", "21:20:03", "23:28:29"),
        ("badstuff", "22:12:16", "22:12:23"),
        ("badstuff", "23:28:02", "23:28:07"),
    ]


def test_risky_sudo_sessions_overlapping_users():
    events = [
        _session_event(0, "opened", "root", "sudo", Sudoer="alice", ProcessID=10),
        _session_event(1, "opened", "root", "sudo", Sudoer="bob", ProcessID=20),
        _session_event(2, "closed", "root", "sudo", Sudoer=None, ProcessID=20),
        _session_event(60, "closed", "root", "sudo", Sudoer=None, ProcessID=10),
    ]
    sudo_events = pd.DataFrame(events).drop(columns="User")
    sessions = ls.cluster_syslog_logons_df(sudo_events)
    risky_time = pd.Timestamp("2026-01-01 00:30")
    output = ls.risky_sudo_sessions(
        sudo_sessions=sessions, risky_actions={risky_time: "risky command"}
    )
    assert sessions["User"].to_list() == ["alice", "bob"]
    assert output == {0: "risky command"}


@pytest.mark.skipif(
    os.environ.get("MSTICPY_BUILD_SOURCE", "").casefold() == "fork",
    reason="External fork.",
)
def test_host_data():
    test_config1 = Path(_TEST_DATA).parent.joinpath("msticpyconfig-test.yaml")

    with custom_mp_config(test_config1):
        with warnings.catch_warnings():
            # We want to ignore warnings from missing config
            warnings.simplefilter("ignore", category=UserWarning)

            syslog_file = os.path.join(_TEST_DATA, "syslog_data.csv")
            syslog_df = pd.read_csv(syslog_file, parse_dates=["TimeGenerated"])
            heartbeat_file = os.path.join(_TEST_DATA, "host_hb.csv")
            heartbeat_df = pd.read_csv(heartbeat_file)
            az_net_file = os.path.join(_TEST_DATA, "az_net.csv")
            az_net_df = pd.read_csv(az_net_file)
            try:
                host_record = ls.create_host_record(syslog_df, heartbeat_df, az_net_df)
                assert type(host_record) == Host  # nosec
                assert host_record.OSType == "Linux"  # nosec

            except GeoIPDatabaseError:
                # test will fail if no GeoIP database exists or can be downloaded
                other_provider_settings = get_provider_settings(
                    config_section="OtherProviders"
                ).get("GeoIPLite", {})
                geolite_key = None
                if other_provider_settings:
                    geolite_key = other_provider_settings.args.get("AuthKey")
                if not geolite_key:
                    warnings.resetwarnings()
                    warnings.warn(
                        message=(
                            "No configuration value found for GeoLite key. "
                            + "Test test_host_data skipped.",
                        )
                    )
                    return
                assert False


def test_cluster_sudo_sessions():
    input_file = os.path.join(_TEST_DATA, "sudo_events.csv")
    input_df = pd.read_csv(input_file, parse_dates=["TimeGenerated"])
    output = ls.cluster_syslog_logons_df(input_df)
    assert len(output.index) >= 1  # nosec


def test_risky_sudo_sessions():
    input_file = os.path.join(_TEST_DATA, "sudo_session_test.csv")
    sudo_events = pd.read_csv(input_file, parse_dates=["TimeGenerated"])
    risky_actions = cl.risky_cmd_line(events=sudo_events, log_type="Syslog")
    suspicious_events = cl.cmd_speed(
        cmd_events=sudo_events, cmd_field="Command", time=60, events=2
    )
    sudo_sessions = ls.cluster_syslog_logons_df(logon_events=sudo_events)
    output = ls.risky_sudo_sessions(
        risky_actions=risky_actions,
        suspicious_actions=suspicious_events,
        sudo_sessions=sudo_sessions,
    )
    assert len(output) == 2  # nosec
    assert type(output) == dict  # nosec
    with raises(MsticpyException):
        ls.risky_sudo_sessions(sudo_sessions=sudo_sessions)
