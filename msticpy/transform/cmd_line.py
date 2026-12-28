# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""
cmd_line - Syslog Command processing module.

Contains a series of functions required to correct collect, parse and visualize
linux syslog data.

Designed to support standard linux syslog for investigations where auditd
is not available.

"""

from __future__ import annotations

import contextlib
import datetime as dt
import json
import re
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd

from .._version import VERSION
from ..common.exceptions import MsticpyException
from ..common.utility import export
from .base64unpack import BASE64_REGEX_C, unpack

__version__ = VERSION
__author__ = "Pete Bryan"

_DETECTIONS_DEF_DIR = "resources"


@export
def risky_cmd_line(
    events: pd.DataFrame,
    log_type: str,
    detection_rules: str | None = None,
    cmd_field: str = "Command",
) -> dict:
    """
    Detect patterns of risky commands in syslog messages.

    Risky patterns are defined in a json format file.
    Text that is Base64-encoded in a command is decoded and matched against
    the same patterns.

    Parameters
    ----------
    events: pd.DataFrame
        A DataFrame of all syslog events potentially containing risky
        command line activity.
    log_type: str
        The log type of the data included in events.
        Must correspond to a detection type in detection_rules file.
    detection_rules: str, optional
        Path to json file containing patterns of risky activity to detect.
        (Defaults to msticpy/resources/cmd_line_rules.json)
    cmd_field: str, optional;
        The column in the events dataset that contains the command lines to
        be analysed.
        (Defaults to "Command")

    Returns
    -------
    risky actions: dict
        A dictionary of commands that match a risky pattern, keyed by the
        TimeGenerated value of the event. Different risky commands with the
        same TimeGenerated value are joined with newlines.

    Raises
    ------
    MsticpyException
        The provided dataset does not contain the cmd_field field

    """
    if cmd_field not in events.columns:
        raise MsticpyException(f"The provided dataset does not contain the {cmd_field} field")
    if detection_rules is None:
        detection_rules = str(
            Path(__file__)
            .parent.parent.joinpath(_DETECTIONS_DEF_DIR)
            .joinpath("cmd_line_rules.json")
        )

    commands = events[["TimeGenerated", cmd_field]].dropna()
    commands = commands[commands[cmd_field] != ""]
    with open(detection_rules, encoding="utf-8") as json_file:
        rules = json.load(json_file)

    detections = [re.compile(detection) for detection in rules[log_type]]
    risky_commands: dict[Any, list[str]] = {}
    for date, message in zip(commands["TimeGenerated"], commands[cmd_field], strict=True):
        if any(detection.match(message) for detection in detections) or any(
            detection.match(line)
            for line in _decode_base64_lines(message)
            for detection in detections
        ):
            risky_commands.setdefault(date, []).append(message)
    return {
        date: "\n".join(dict.fromkeys(messages)) for date, messages in risky_commands.items()
    }


def _decode_base64_lines(message: str) -> list[str]:
    """Return the lines of any text that is Base64-encoded in `message`."""
    lines: list[str] = []
    for encoded in BASE64_REGEX_C.finditer(message):
        with contextlib.suppress(Exception):
            _, decoded = unpack(input_string=encoded["b64"])
            for text in decoded["decoded_string"]:
                if isinstance(text, str):
                    lines.extend(text.splitlines())
    return lines


@export
def cmd_speed(
    cmd_events: pd.DataFrame, cmd_field: str, time: int = 5, events: int = 10
) -> list:
    """
    Detect patterns of cmd_line activity whose speed of execution may be suspicious.

    Parameters
    ----------
    cmd_events: pd.DataFrame
        A DataFrame of all sudo events to check.
    cmd_field: str
        The column of the event data that contains command line activity
    time: int, optional
        Time window in seconds in which to evaluate speed of execution against
        (Defaults to 5)
    events: int, optional
        Number of syslog command execution events in which to evaluate
        speed of execution against. Must be 2 or more.
        (Defaults to 10)

    Returns
    -------
    risky suspicious_actions: list
        A list with a dictionary for each run of `events` consecutive commands
        executed in less than `time` seconds. The key is the position of the
        first command in time order. The value is a list of the commands
        (DataFrame) and the time between the first and the last of them.

    Raises
    ------
    MsticpyException
        If cmd_field is not in supplied data set, TimeGenerated is not in
        datetime format or events is less than 2

    """
    if cmd_field not in cmd_events.columns:
        raise MsticpyException(f"Dataframe does not contain {cmd_field} column")

    if events < 2:
        raise MsticpyException("events must be 2 or more")

    if isinstance(cmd_events["TimeGenerated"].iloc[0], dt.datetime) is False:
        raise MsticpyException("TimeGenerated is not a datetime format")

    suspicious_actions = []
    actions = cmd_events.copy()
    actions[cmd_field] = actions[cmd_field].replace("", np.nan)
    # Only focus on logs that contain comand line activity
    actions = (
        actions.dropna(subset=[cmd_field])
        .sort_values("TimeGenerated", kind="stable")
        .reset_index()
    )
    for start in range(len(actions.index) - events, -1, -1):
        delta = actions["TimeGenerated"][start + events - 1] - actions["TimeGenerated"][start]
        if delta < dt.timedelta(seconds=time):
            suspicious_actions.append(
                {start: [actions[start : (start + events)], delta]}  # noqa: E203
            )
    return suspicious_actions
