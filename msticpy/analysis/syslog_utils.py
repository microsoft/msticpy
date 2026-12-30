# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""
syslog_utils - Syslog parsing and utility module.

Functions required to correct collect, parse and visualize syslog data.

Designed to support standard linux syslog for investigations where
auditd is not available.

"""

import datetime as dt
from collections import defaultdict
from typing import Any

import ipywidgets as widgets
import pandas as pd
import pytz

from .._version import VERSION
from ..common.exceptions import MsticpyException
from ..common.utility import export
from ..context.ip_utils import convert_to_ip_entities
from ..datamodel.entities import GeoLocation, Host, IpAddress

__version__ = VERSION
__author__ = "Pete Bryan"

_PAM_SESSION_REGEX = (
    r"pam_unix(?:\((?P<Service>[^:)]*))?.+session (?P<Action>opened|closed)"
    r"(?: for user (?P<Account>[^\s(]+))?"
)

_DETECTIONS_DEF_DIR = "resources"

WIDGET_DEFAULTS = {
    "layout": widgets.Layout(width="95%"),
    "style": {"description_width": "initial"},
}


@export
def create_host_record(
    syslog_df: pd.DataFrame, heartbeat_df: pd.DataFrame, az_net_df: pd.DataFrame = None
) -> Host:
    """
    Generate host_entity record for selected computer.

    Parameters
    ----------
    syslog_df : pd.DataFrame
        A dataframe of all syslog events for the host in the time window requried
    heartbeat_df : pd.DataFrame
        A dataframe of heartbeat data for the host
    az_net_df : pd.DataFrame
        Option dataframe of Azure network data for the host

    Returns
    -------
    Host
        Details of the host data collected

    """
    host_entity = Host(src_event=syslog_df.iloc[0])
    # Produce list of processes on the host that are not
    # part of a 'standard' linux distro
    _apps = syslog_df["ProcessName"].unique().tolist()
    applications = [
        app
        for app in _apps
        if app
        not in (
            "CRON",
            "sudo",
            "snapd",
            "systemd-resolved",
            "systemd",
            "crontab",
            "systemd-timesyncd",
            "systemd-logind",
            "rsyslogd",
            "syslog-ng",
        )
    ]

    # Produce host_entity record mapping linux heartbeat elements to host_entity fields
    if heartbeat_df is not None and not heartbeat_df.empty:
        host_hb = heartbeat_df.iloc[0]
        host_entity.SourceComputerId = host_hb["SourceComputerId"]  # type: ignore
        host_entity.OSType = host_hb["OSType"]  # type: ignore
        host_entity.OSName = host_hb["OSName"]  # type: ignore
        host_entity.OSVMajorersion = host_hb["OSMajorVersion"]  # type: ignore
        host_entity.OSVMinorVersion = host_hb["OSMinorVersion"]  # type: ignore
        host_entity.ComputerEnvironment = host_hb["ComputerEnvironment"]  # type: ignore
        host_entity.OmsSolutions = [  # type: ignore
            sol.strip() for sol in host_hb["Solutions"].split(",")
        ]
        host_entity.Applications = applications  # type: ignore
        host_entity.VMUUID = host_hb["VMUUID"]  # type: ignore
        ip_entity = IpAddress()
        ip_entity.Address = host_hb["ComputerIP"]
        geoloc_entity = GeoLocation()
        geoloc_entity.CountryOrRegionName = host_hb["RemoteIPCountry"]
        geoloc_entity.Longitude = host_hb["RemoteIPLongitude"]
        geoloc_entity.Latitude = host_hb["RemoteIPLatitude"]
        ip_entity.Location = geoloc_entity
        host_entity.IPAddress = ip_entity  # type: ignore

    # If Azure network data present add this to host record
    if az_net_df is not None and not az_net_df.empty:
        if len(az_net_df) == 1:
            priv_addr_str = az_net_df["PrivateIPAddresses"].loc[0]
            host_entity["private_ips"] = convert_to_ip_entities(priv_addr_str)
            pub_addr_str = az_net_df["PublicIPAddresses"].loc[0]
            host_entity["public_ips"] = convert_to_ip_entities(pub_addr_str)
        else:
            if "private_ips" not in host_entity:
                host_entity["private_ips"] = []
            if "public_ips" not in host_entity:
                host_entity["public_ips"] = []

    return host_entity


@export
def cluster_syslog_logons_df(logon_events: pd.DataFrame) -> pd.DataFrame:
    """
    Cluster logon sessions in syslog by start/end time based on PAM events.

    Each session closed event is paired with the latest unpaired session opened
    event of the same service and account. The events must also have the same
    computer and process ID, if these columns are present. Overlapping sessions
    of the same user on the same computer are combined into one session.

    Parameters
    ----------
    logon_events: pd.DataFrame
        A DataFrame of all syslog logon events
        (can be generated with LinuxSyslog.user_logon query)

    Returns
    -------
    logon_sessions: pd.DataFrame
        A DataFrame of logon sessions including start and end times
        and logged on user, ordered by start time. Sessions without both an
        opened and a closed event are not included.

    Raises
    ------
    MsticpyException
        There are no logon sessions in the supplied data set

    """
    events = _get_session_events(logon_events)
    if not {"opened", "closed"} <= set(events["Action"]):
        raise MsticpyException("There are no logon sessions in the supplied data set")

    sessions = _combine_user_sessions(_pair_session_events(events))
    return pd.DataFrame(sessions, columns=["User", "Start", "End"]).sort_values(
        "Start", kind="stable", ignore_index=True
    )


def _get_session_events(logon_events: pd.DataFrame) -> pd.DataFrame:
    """Return the PAM session events in time order, opened events first."""
    events = logon_events["SyslogMessage"].str.extract(_PAM_SESSION_REGEX)
    events["Time"] = logon_events["TimeGenerated"]
    events["User"] = "Unknown"
    for user_column in ("User", "Sudoer"):
        if user_column in logon_events.columns:
            events["User"] = logon_events[user_column]
            break
    for column in ("Computer", "ProcessID"):
        events[column] = logon_events[column] if column in logon_events.columns else ""
    return events.dropna(subset=["Action"]).sort_values(
        ["Time", "Action"], ascending=[True, False]
    )


def _pair_session_events(events: pd.DataFrame) -> pd.DataFrame:
    """
    Return the start and end of each session that was opened and closed.

    The process ID of systemd-user events is ignored, because systemd opens
    these sessions in one process and closes them in another.

    """
    keys = events[["Computer", "Service", "Account", "ProcessID"]].astype(object)
    keys = keys.where(keys.notna(), "")
    keys.loc[keys["Service"] == "systemd-user", "ProcessID"] = ""
    unpaired = defaultdict(list)
    sessions = []
    for key, action, user, time in zip(
        keys.itertuples(index=False, name=None),
        events["Action"],
        events["User"],
        events["Time"],
        strict=True,
    ):
        if action == "opened":
            unpaired[key].append((user, time))
        elif unpaired[key]:
            opened_by, start = unpaired[key].pop()
            sessions.append((key[0], opened_by, start, time))
    return pd.DataFrame(sessions, columns=["Computer", "User", "Start", "End"])


def _combine_user_sessions(sessions: pd.DataFrame) -> list[dict[str, Any]]:
    """Return the sessions with overlapping sessions of a user combined."""
    combined: list[dict[str, Any]] = []
    for (_, user), group in sessions.sort_values("Start").groupby(
        ["Computer", "User"], dropna=False, sort=False
    ):
        current: dict[str, Any] = {}
        for start, end in zip(group["Start"], group["End"], strict=True):
            if current and start <= current["End"]:
                current["End"] = max(current["End"], end)
            else:
                current = {"User": user, "Start": start, "End": end}
                combined.append(current)
    return combined


@export
def risky_sudo_sessions(
    sudo_sessions: pd.DataFrame,
    risky_actions: dict = None,
    suspicious_actions: list = None,
) -> dict:
    """
    Detect if a sudo session occurs at the point of a suspicious event.

    Parameters
    ----------
    sudo_sessions: dict
        Dictionary of sudo sessions (as generated by cluster_syslog_logons)
    risky_actions: dict (Optional)
        Dictionary of risky sudo commands (as generated by cmd_line.risky_cmd_line)
    suspicious_actions: list (Optional)
        List of risky sudo commands (as generated by cmd_line.cmd_speed)

    Returns
    -------
    risky_sessions: dict
        A dictionary of sudo sessions with flags denoting risk

    """
    sessions = sudo_sessions[["User", "Start", "End"]].to_dict("index")

    if risky_actions is None and suspicious_actions is None:
        raise MsticpyException(
            "At least one of risky_actions or suspicious_actions must be supplied"
        )

    # Depending on whether we have risky or suspicious acitons or both
    # identify sessions which these actions occur in
    risky_act_sessions: dict[str, Any] = {}
    susp_act_sessions: dict[str, Any] = {}
    if risky_actions is not None:
        risky_act_sessions = _find_risky_sudo_session(
            risky_actions=risky_actions, sudo_sessions=sessions
        )
    if suspicious_actions is not None:
        susp_act_sessions = _find_suspicious_sudo_session(
            suspicious_actions=suspicious_actions, sudo_sessions=sessions
        )
    return {**risky_act_sessions, **susp_act_sessions}


def _normalize_to_utc(time_stamp: dt.datetime):
    # Normalize datetimes to UTC in case we have mixed timezones in datasets
    if time_stamp.tzinfo is None or time_stamp.tzinfo.utcoffset(time_stamp) is None:
        time_stamp = time_stamp.replace(tzinfo=pytz.UTC)
    else:
        time_stamp = time_stamp.astimezone(pytz.utc)
    return time_stamp


def _find_risky_sudo_session(risky_actions: dict, sudo_sessions: dict):
    risky_sessions = {}
    # Determine if risky event occurs during a session time window
    for key, value in risky_actions.items():
        for sess_key, sess_val in sudo_sessions.items():
            if (
                _normalize_to_utc(sess_val["Start"])
                <= _normalize_to_utc(key)
                <= _normalize_to_utc(sess_val["End"])
            ):
                risky_sessions.update({sess_key: value})
    return risky_sessions


def _find_suspicious_sudo_session(suspicious_actions: list, sudo_sessions: dict):
    risky_sessions = {}
    # Determine if suspicious event occurs during a session time window
    for event in suspicious_actions:
        for value in event.values():
            for sess_key, sess_val in sudo_sessions.items():
                if (
                    _normalize_to_utc(sess_val["Start"])
                    <= _normalize_to_utc(value[0]["TimeGenerated"].iloc[1])
                    <= _normalize_to_utc(sess_val["End"])
                ):
                    risky_sessions.update({sess_key: "Suspicious event pattern"})
    return risky_sessions
