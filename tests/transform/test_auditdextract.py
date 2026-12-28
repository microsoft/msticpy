# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""auditd extract test class."""
import ast
import os
import unittest

import pandas as pd
import pytest
import pytest_check as check

from msticpy.transform.auditdextract import (
    extract_events_to_df,
    generate_process_tree,
    get_event_subset,
    read_from_file,
)
from msticpy.transform.process_tree_utils import get_summary_info

_CLUSTER_OK = False
try:
    from msticpy.analysis.cluster_auditd import cluster_auditd_processes

    _CLUSTER_OK = True
except ImportError:
    pass


_test_data_folders = [
    d for d, _, _ in os.walk(os.getcwd()) if d.endswith("/tests/testdata")
]
if len(_test_data_folders) == 1:
    _TEST_DATA = _test_data_folders[0]
else:
    _TEST_DATA = "./tests/testdata"


class TestAuditdExtract(unittest.TestCase):
    """Unit test class."""

    def test_extract_from_log_analytics(self):
        input_file = os.path.join(_TEST_DATA, "linux_events.csv")
        input_df = pd.read_csv(input_file)

        import_time = input_df["TimeGenerated"].iloc[0]
        self.assertGreaterEqual(input_df.shape[0], 100)

        input_df["AuditdMessage"] = input_df.apply(
            lambda x: ast.literal_eval(x.AuditdMessage), axis=1
        )

        output_df = extract_events_to_df(data=input_df)
        self.assertGreaterEqual(output_df.shape[0], 100, "Expected >=100 rows")
        self.assertGreaterEqual(output_df.shape[1], 32, "Expected >=32 colums")
        event_types = output_df["EventType"].drop_duplicates().to_list()
        self.assertIn("USER_END", event_types)
        self.assertIn("CRED_DISP", event_types)
        self.assertIn("SYSCALL_EXECVE", event_types)
        self.assertIn("USER_ACCT", event_types)
        self.assertIn("CRED_ACQ", event_types)
        self.assertIn("LOGIN", event_types)
        self.assertIn("USER_START", event_types)
        self.assertIn("USER_CMD", event_types)
        self.assertIn("CRED_REFR", event_types)

        self.assertGreaterEqual(
            len(output_df[output_df["EventType"] == "SYSCALL_EXECVE"]),
            82,
            "Expected EXECVE events",
        )
        self.assertGreaterEqual(
            len(output_df[output_df["EventType"] == "LOGIN"]),
            1,
            "Expected LOGIN events",
        )
        self.assertGreaterEqual(
            len(output_df[output_df["EventType"] == "USER_CMD"]),
            2,
            "Expected USER_CMD events",
        )
        self.assertGreaterEqual(
            len(output_df[output_df["EventType"] == "USER_ACCT"]),
            1,
            "Expected USER_ACCT events",
        )

        for _, execve_event in output_df[output_df["EventType"] == "SYSCALL_EXECVE"][
            1:20
        ].iterrows():
            self.assertIsNotNone(execve_event.Computer)
            self.assertIsNotNone(execve_event.TimeGenerated)
            self.assertNotEqual(import_time, execve_event.TimeGenerated)
            self.assertIsNotNone(execve_event.exe)
            self.assertIsNotNone(execve_event.cmdline)
            self.assertIsNotNone(execve_event.cwd)

        for _, login_event in output_df[output_df["EventType"] == "LOGIN"].iterrows():
            self.assertIsNotNone(login_event.Computer)
            self.assertIsNotNone(login_event.acct)
            self.assertIsNotNone(login_event.TimeGenerated)
            self.assertNotEqual(import_time, login_event.TimeGenerated)

    def test_auditd_from_file(self):
        input_file = os.path.join(_TEST_DATA, "auditd_log.txt")
        parsed_events = read_from_file(input_file)
        self.assertIsNotNone(parsed_events)
        self.assertEqual(parsed_events.shape, (938, 51))
        self.assertTrue(parsed_events["mssg_id"].is_unique)

        proc_events = get_event_subset(parsed_events, event_type="SYSCALL_EXECVE")
        self.assertIsNotNone(proc_events)
        self.assertEqual(proc_events.shape, (146, 20))

    def test_auditd_utils(self):
        input_file = os.path.join(_TEST_DATA, "linux_events.csv")
        input_df = pd.read_csv(input_file)

        input_df["AuditdMessage"] = input_df.apply(
            lambda x: ast.literal_eval(x.AuditdMessage), axis=1
        )
        output_df = extract_events_to_df(data=input_df)
        proc_events = get_event_subset(output_df, event_type="SYSCALL_EXECVE")

        proc_tree = generate_process_tree(proc_events)
        pt_summary = get_summary_info(proc_tree)
        self.assertGreaterEqual(len(proc_tree), 85)
        self.assertEqual(pt_summary["LargestTreeDepth"], 5)


# Two processes that started in the same millisecond
_PROC_RECORDS = [
    "type=SYSCALL msg=audit(1551485408.500:41): arch=c000003e syscall=59 success=yes"
    ' ppid=1200 pid=1201 auid=1000 uid=0 gid=0 euid=0 egid=0 ses=2 exe="/usr/bin/curl"',
    'type=EXECVE msg=audit(1551485408.500:41): argc=2 a0="curl" a1="http://example.com"',
    "type=SYSCALL msg=audit(1551485408.500:42): arch=c000003e syscall=59 success=yes"
    ' ppid=1200 pid=1202 auid=1000 uid=0 gid=0 euid=0 egid=0 ses=2 exe="/usr/bin/id"',
    'type=EXECVE msg=audit(1551485408.500:42): argc=1 a0="id"',
]
_SELINUX_RECORD = (
    "type=AVC msg=audit(1226874073.147:96): avc:  denied  { getattr } for  pid=2465"
    ' comm="httpd" path="/var/www/html/file1" dev=dm-0 ino=284133'
    " scontext=unconfined_u:system_r:httpd_t:s0"
    " tcontext=unconfined_u:object_r:samba_share_t:s0 tclass=file"
)


def _read_records(tmp_path, records):
    """Return the events that `read_from_file` finds in a log with `records`."""
    log_file = tmp_path / "audit.log"
    log_file.write_text("\n".join(records) + "\n", encoding="utf-8")
    return read_from_file(str(log_file))


def test_read_from_file_same_time(tmp_path):
    """Test that events with the same time stamp are not merged."""
    events = _read_records(tmp_path, _PROC_RECORDS)

    check.equal(events["EventType"].to_list(), ["SYSCALL_EXECVE"] * 2)
    check.equal(events["mssg_id"].to_list(), ["1551485408.500:41", "1551485408.500:42"])
    check.equal(events["pid"].to_list(), [1201, 1202])
    check.equal(events["cmdline"].to_list(), ["curl http://example.com", "id"])
    check.equal(events["TimeGenerated"].nunique(), 1)


def test_read_from_file_text_with_colons(tmp_path):
    """Test that the text of a record is not cut off at the next colon."""
    event = _read_records(tmp_path, [_SELINUX_RECORD]).iloc[0]

    check.equal(event["EventType"], "AVC")
    check.equal(event["pid"], "2465")
    check.equal(event["path"], "/var/www/html/file1")
    check.equal(event["tcontext"], "unconfined_u:object_r:samba_share_t:s0")


def test_read_from_file_nodes_and_other_lines(tmp_path):
    """Test records with the name of the host and lines that are not records."""
    records = [
        *(f"node=web01 {record}" for record in _PROC_RECORDS),
        "----",
        *(f"node=web02 {record}" for record in _PROC_RECORDS[:2]),
    ]
    events = _read_records(tmp_path, records)

    check.equal(events["Computer"].to_list(), ["web01", "web02", "web01"])
    check.equal(events["pid"].to_list(), [1201, 1201, 1202])


def test_extract_events_raw_records():
    """Test extracting events from a DataFrame with one raw record per row."""
    data = pd.DataFrame(
        {"Computer": "web01", "RawData": [*_PROC_RECORDS, _SELINUX_RECORD]},
        index=range(5, 10),
    )
    original = data.copy()

    events = extract_events_to_df(data, input_column="RawData")

    check.equal(events["EventType"].to_list(), ["AVC", "SYSCALL_EXECVE", "SYSCALL_EXECVE"])
    check.equal(events["Computer"].to_list(), ["web01"] * 3)
    check.equal(events["cmdline"].to_list()[1:], ["curl http://example.com", "id"])
    pd.testing.assert_frame_equal(data, original)


@pytest.mark.skipif(not _CLUSTER_OK, reason="Partial install of msticpy")
def test_auditd_cluster():
    input_file = os.path.join(_TEST_DATA, "linux_events.csv")
    input_df = pd.read_csv(input_file)

    input_df["AuditdMessage"] = input_df.apply(
        lambda x: ast.literal_eval(x.AuditdMessage), axis=1
    )
    output_df = extract_events_to_df(data=input_df)
    proc_events = get_event_subset(output_df, event_type="SYSCALL_EXECVE")

    clustered_procs = cluster_auditd_processes(proc_events, app=None)
    check.is_not_none(clustered_procs)
    check.equal(len(clustered_procs), 2)


@pytest.mark.parametrize(
    "execve_messages, cmdline",
    [
        # more than 3 arguments, the last one is hex-encoded
        (['argc=5 a0="curl" a1="-s" a2="-d" a3="x=1" a4=612062'], "curl -s -d x=1 a b"),
        # empty argument
        (['argc=4 a0="sh" a1="" a2="-c" a3="id"'], "sh  -c id"),
        # long argument in several parts and messages
        (
            [
                'argc=4 a0="python" a1="-c" a2_len=8 a2[0]="AAAA"',
                'a2[1]=42422042 a3="end"',
            ],
            "python -c AAAABB B end",
        ),
        # split before, within and after a multibyte character
        (['argc=2 a0="echo" a1_len=10 a1[0]=636166', "a1[1]=C3A9"], "echo café"),
        (['argc=2 a0="echo" a1_len=10 a1[0]=636166C3', "a1[1]=A9"], "echo café"),
        (['argc=2 a0="echo" a1_len=10 a1[0]=636166C3A9', 'a1[1]="s"'], "echo cafés"),
        # not UTF-8: stays in hex, in one part or in several ones
        (['argc=2 a0="echo" a1=636166E9'], "echo 636166E9"),
        (['argc=2 a0="echo" a1_len=8 a1[0]=636166', "a1[1]=E9"], "echo 636166E9"),
    ],
)
def test_command_line_arguments(execve_messages, cmdline):
    """Test that the command line has all arguments of the process."""
    syscall = 'success=yes ppid=1200 pid=1201 auid=1000 uid=0 ses=2 exe="/usr/bin/x"'
    messages = [{"SYSCALL": syscall.split(" ")}]
    messages.extend({"EXECVE": message.split(" ")} for message in execve_messages)
    data = pd.DataFrame({"AuditdMessage": [messages], "mssg_id": ["1551485408.500:41"]})

    event = extract_events_to_df(data).iloc[0]

    check.equal(event["cmdline"], cmdline)
    check.equal(event["pid"], 1201)


def test_command_line_sample_data():
    """Test command lines against the PROCTITLE messages in the sample data."""
    data = pd.read_csv(os.path.join(_TEST_DATA, "linux_events.csv"))
    data["AuditdMessage"] = data["AuditdMessage"].apply(ast.literal_eval)
    proc_events = get_event_subset(extract_events_to_df(data), "SYSCALL_EXECVE")
    many_args = proc_events[proc_events["argc"] > 3]

    check.greater(len(many_args), 0)
    for _, event in many_args.iterrows():
        # PROCTITLE has the first 128 characters of the command line
        title = event["proctitle"].replace("\0", " ").rstrip()
        check.is_true(event["cmdline"].startswith(title))
