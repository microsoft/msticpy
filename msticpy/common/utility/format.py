# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""Formatting and checking functions."""

import builtins
import keyword
import re
import uuid
from typing import Any

from ..._version import VERSION
from .types import export

__version__ = VERSION
__author__ = "Ian Hellen"


@export
def is_valid_uuid(uuid_str: str) -> bool:
    """
    Return true if `uuid_str` is a value GUID/UUID.

    Parameters
    ----------
    uuid_str : str
        String to test

    Returns
    -------
    bool
        True if valid GUID/UUID.

    """
    if not uuid_str:
        return False
    try:
        uuid.UUID(uuid_str)
    except (ValueError, TypeError):
        return False
    return True


@export
def valid_pyname(identifier: str) -> str:
    """
    Return legal Python identifier, which doesn't collide with builtins.

    Parameters
    ----------
    identifier : str
        The input identifier

    Returns
    -------
    str
        The cleaned identifier

    """
    builtin_names = set(dir(builtins))
    if identifier in builtin_names or keyword.iskeyword(identifier):
        identifier = f"{identifier}_bi"
    identifier = re.sub("[^a-zA-Z0-9_]", "_", identifier)
    if identifier[0].isdigit():
        identifier = f"n_{identifier}"
    return identifier


@export
def string_empty(string: str) -> bool:
    """Return True if the input string is None or whitespace."""
    return not (bool(string) or isinstance(string, str) and bool(string.strip()))


@export
def is_not_empty(test_object: Any) -> bool:
    """Return True if the test_object is not None or empty."""
    if test_object:
        return bool(test_object.strip()) if isinstance(test_object, str) else True
    return False


# String escapes
@export
def escape_windows_path(str_path: str) -> str:
    """Escape backslash characters in a string."""
    return str_path.replace("\\", "\\\\") if is_not_empty(str_path) else str_path


@export
def unescape_windows_path(str_path: str) -> str:
    """Remove escaping from backslash characters in a string."""
    return str_path.replace("\\\\", "\\") if is_not_empty(str_path) else str_path


@export
def defang_ioc(ioc: str, ioc_type: str = None) -> str:
    """
    Return de-fanged observable.

    Parameters
    ----------
    ioc : str
        The observable.
    ioc_type : str
        The type of IoC. If URL or Email it will do
        extra processing to neuter the URL protocol and email @ symbol

    Returns
    -------
    str
        The de-fanged observable.

    """
    de_fanged = ioc
    if ioc_type == "email":
        de_fanged = de_fanged.replace("@", "[AT]")
    elif ioc_type == "url":
        de_fanged = de_fanged.replace("http", "hXXp").replace("ftp", "fXp")
    return de_fanged.replace(".", "[.]")


_DEFANGED_AT = re.compile(r"\[at\]", re.IGNORECASE)
_DEFANGED_SCHEME = re.compile(r"(?:hxxp|s?fxp)s?://", re.IGNORECASE)


def _refang_scheme(match: re.Match[str]) -> str:
    return match[0].lower().replace("hxxp", "http").replace("fxp", "ftp")


@export
def refang_ioc(ioc: str, ioc_type: str = None) -> str:
    """
    Return observable with removed de-fanging elements.

    Parameters
    ----------
    ioc : str
        The observable to re-fang.
    ioc_type : str
        The type of IoC. If URL or Email it will do
        extra processing to restore protocol and @ symbol

    Returns
    -------
    str
        The re-fanged observable.

    """
    re_fanged = ioc
    if ioc_type == "email":
        re_fanged = _DEFANGED_AT.sub("@", re_fanged)
    elif ioc_type == "url":
        re_fanged = _DEFANGED_SCHEME.sub(_refang_scheme, re_fanged)
        re_fanged = re_fanged.replace("hXXp", "http").replace("fXp", "ftp")
    return re_fanged.replace("[.]", ".")
