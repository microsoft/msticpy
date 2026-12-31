# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""Intake kql driver."""

from __future__ import annotations

import json
import re
from collections.abc import Callable, Set, ValuesView

# from collections import ChainMap
from datetime import datetime, timedelta, timezone
from json.decoder import JSONDecodeError
from numbers import Number
from typing import TYPE_CHECKING, Any

from dateutil.parser import ParserError, parse
from dateutil.relativedelta import relativedelta

from ..._version import VERSION
from ...common.utility import collapse_dicts
from .query_defns import Formatters

if TYPE_CHECKING:
    from .query_store import QueryStore

__version__ = VERSION
__author__ = "Ian Hellen"


def _value_or_default(src_dict: dict, prop_name: str, default: dict):
    """Return value from dict or empty dict."""
    src_value = src_dict.get(prop_name)
    return src_value if src_value is not None else default


RD_UNIT_MAP = {
    "y": "years",
    "mon": "months",
    "w": "weeks",
    "d": "days",
    "h": "hours",
    "m": "minutes",
    "s": "seconds",
}

# Offset from the current time with a sign, e.g. "-7", "-12h" or "+2 weeks"
_SIGNED_OFFSET = re.compile(
    r"\s*[+-]\s*\d+\s*"
    r"(y|years?|mon|months?|w|weeks?|d|days?|h|hours?|m|min|minutes?|s|sec|seconds?)?\s*",
    re.IGNORECASE,
)


# pylint: disable=too-many-instance-attributes
class QuerySource:
    """
    Query definition class for templated queries.

    Attributes
    ----------
    name: str
        The query name
    metadata: dict[str, Any]
        The consolidated metadata for the query
    params: dict[str, Any]
        The dictionary of parameter definitions for the query.
    query_store: QueryStore
        The query store object that the query belongs to

    """

    def __init__(
        self,
        name: str,
        source: dict[str, Any],
        defaults: dict[str, Any],
        metadata: dict[str, Any],
    ):
        """
        Initialize query source definition.

        Parameters
        ----------
        name : str
            The query name
        source : dict
            The data source definition settings
        defaults : dict
            The default settings (if source-specific setting
            not supplied)
        metadata : dict
            The global metadata from the source file.

        Notes
        -----
        A data source can belong to multiple families (e.g. a query
        that joins data from several sources)

        """
        self.show = True
        self.name = name
        self._source: dict[str, Any] = source or {}
        self.defaults: dict[str, Any] = defaults or {}
        self._global_metadata: dict[str, Any] = dict(metadata) if metadata else {}
        self.query_store: QueryStore | None = None

        # consolidate source metadata - source-specific
        # overrides global
        # add an empty dict in case neither has defined params
        self.metadata = collapse_dicts(
            self._global_metadata,
            self.defaults.get("metadata", {}),
            self._source.get("metadata", {}),
        )
        # make ChainMap for parameters from with source
        # higher priority than default
        # add an empty dict in case neither has defined params
        self.params = collapse_dicts(
            self.defaults.get("parameters", {}),
            self._source.get("parameters", {}),
        )

        self._query: str = self["args.query"]
        self._replace_query_macros()

    def __getitem__(self, key: str):
        """
        Getitem override - allows access to properties via dotted notation.

        Parameters
        ----------
        key : str
            The hierarchical path to the property (e.g. `source.description`)

        """
        path_elems = key.split(".")
        cur_node: dict[str, Any] | None = self._source
        for elem in path_elems:
            if isinstance(cur_node, dict):
                cur_node = cur_node.get(elem, None)
            if cur_node is None:
                raise KeyError(f"{elem} value of {key} is not a valid path")
        return cur_node

    @property
    def description(self) -> str:
        """
        Return description of the query.

        Returns
        -------
        str
            Query description.

        """
        try:
            return self["description"]
        except KeyError:
            return "no description"

    @property
    def query(self) -> str:
        """
        Return the query template.

        Returns
        -------
        str
            The template query.

        """
        return self._query

    @property
    def default_params(self) -> dict[str, dict]:
        """
        Return the set of parameters with default values.

        Returns
        -------
        Iterable[dict]
            List of parameters

        """
        return {
            p_key: p_props for p_key, p_props in self.params.items() if "default" in p_props
        }

    @property
    def required_params(self) -> dict[str, dict]:
        """
        Return the set of parameters with no default values.

        Returns
        -------
        Iterable[dict]
            List of parameters

        """
        return {
            p_key: p_props
            for p_key, p_props in self.params.items()
            if "default" not in p_props
        }

    @property
    def data_families(self) -> list[str]:
        """
        Return the list of data families used by the query.

        Returns
        -------
        list[str]
            The list of data families. A data family is
            usually equivalent to a table or entity set.

        """
        return self.metadata["data_families"]

    def create_query(self, formatters: dict[str, Callable] = None, **kwargs) -> str:
        """
        Return query with values from kwargs and defaults substituted.

        Parameters
        ----------
        formatters : dict[str, Callable]
            dictionary of custom parameter formatters indexed
            by data type
        kwargs: Mapping[str, Any]
            Set of parameter name, value pairs used to
            populate the template query.

        Returns
        -------
        str
            The populated query

        Raises
        ------
        ValueError
            If one or more parameters with no default values
            are not supplied.

        Notes
        -----
        Parameters supplied as arguments will override any
        parameter defaults (see `default_params` property).

        """
        param_dict = {name: value.get("default", None) for name, value in self.params.items()}

        param_dict.update(self.resolve_param_aliases(kwargs))
        missing_params = {name: value for name, value in param_dict.items() if value is None}
        if missing_params:
            raise ValueError(
                "These required parameters were not set: ", f"{missing_params.keys()}"
            )

        # Handle formatting for datetimes and cases where a format
        # template has been supplied
        for p_name, settings in self.params.items():
            # These types may require custom extraction
            if settings["type"] == "datetime":
                param_dict[p_name] = self._convert_datetime(param_dict[p_name])
            if settings["type"] == "list":
                param_dict[p_name] = self._parse_param_list(param_dict[p_name])
            self._format_parameter(p_name, param_dict, settings, formatters)

        if formatters and Formatters.PARAM_HANDLER in formatters:
            return formatters[Formatters.PARAM_HANDLER](self._query, param_dict)
        query = self._query.format(**param_dict)
        # Remove empty lines if variables supposed to contain new pipe elements.
        # Example:
        # MyTable
        # {timeCondition}
        # | where key == "value"
        return re.sub(r"\n\s*\n", "\n", query)

    def _format_parameter(self, p_name, param_dict, param_settings, formatters):
        # The parameter may need custom formatting
        fmt_template = param_settings.get("format", None)
        if fmt_template:
            # custom formatting template in the query definition
            param_dict[p_name] = fmt_template.format(param_dict[p_name])
        elif param_settings["type"] == "datetime" and isinstance(param_dict[p_name], datetime):
            # format datetime using driver formatter or default formatter
            if formatters and Formatters.DATETIME in formatters:
                param_dict[p_name] = formatters[Formatters.DATETIME](param_dict[p_name])
            else:
                param_dict[p_name] = self._format_datetime_default(param_dict[p_name])
        elif param_settings["type"] == "list":
            # format list using driver formatter or default formatter
            if formatters and Formatters.LIST in formatters:
                param_dict[p_name] = formatters[Formatters.LIST](param_dict[p_name])
            else:
                param_dict[p_name] = self._format_list_default(param_dict[p_name])

    def _convert_datetime(self, param_value: Any) -> datetime:
        if isinstance(param_value, datetime):
            return param_value
        if isinstance(param_value, Number):
            # datetime specified as a number - we
            # interpret this as an offset from utcnow
            return datetime.now(tz=timezone.utc) + timedelta(
                param_value  # type: ignore
            )
        if _SIGNED_OFFSET.fullmatch(str(param_value)):
            # dateutil parser ignores the sign: it reads "-2h" as 02:00
            return self._calc_timeoffset(str(param_value))
        try:
            # If this is a simple integer we want to catch it before sending
            # it to dateutil parser since this does the wrong thing with it.
            int(param_value)
            return self._calc_timeoffset(str(param_value))
        except ValueError:
            pass
        try:
            # Try to parse datetime with dateutil parser
            return parse(param_value)
        except ParserError:
            # If none of these, assume a time delta
            return self._calc_timeoffset(str(param_value))

    def convert_datetime_params(self, param_dict: dict[str, Any]) -> dict[str, Any]:
        """
        Return `param_dict` with all datetime parameters converted to datetimes.

        Parameters
        ----------
        param_dict : dict[str, Any]
            The names and values of the query parameters. Datetime
            parameters can be datetimes, datetime strings or offsets
            from the current time.

        Returns
        -------
        dict[str, Any]
            The names and converted values of the query parameters.

        """
        return {
            name: (
                self._convert_datetime(value)
                if self.params.get(name, {}).get("type") == "datetime"
                else value
            )
            for name, value in param_dict.items()
        }

    def resolve_param_aliases(self, param_dict: dict[str, Any]) -> dict[str, Any]:
        """Try to resolve any parameters in `param_dict` that are aliases."""
        out_dict = {}
        for param, value in param_dict.items():
            if param in self.params:
                out_dict[param] = value
            else:
                aliased_param = self._get_aliased_param(param)
                if aliased_param:
                    out_dict[aliased_param] = value
                else:
                    out_dict[param] = value
        return out_dict

    def _get_aliased_param(self, alias: str) -> str | None:
        """Return first parameter with a matching alias."""
        aliased_params = {
            p_name: p_prop for p_name, p_prop in self.params.items() if "aliases" in p_prop
        }
        return next(
            (param for param, props in aliased_params.items() if alias in props["aliases"]),
            None,
        )

    @classmethod
    def _calc_timeoffset(cls, time_offset: str) -> datetime:
        """Calculate date from offset specification."""
        parts = time_offset.split("@", maxsplit=1)
        delta = parts[0]
        rounding = parts[1].casefold() if len(parts) > 1 else None
        # Calculate the raw offset
        t_delta = cls._parse_timedelta(delta)
        result_date = datetime.now(tz=timezone.utc) + t_delta

        # If rounding to a specified unit (e.g. -3d@d)
        if rounding:
            # extract the date components into a list
            rounded_dt = list(result_date.timetuple())[:6]
            # round up if timedelta is positive or down if negative
            round_down = time_offset.strip().startswith("-")
            round_item = None
            datetime_units = list(RD_UNIT_MAP.keys())
            datetime_units.remove("w")
            for dt_part, period in enumerate(datetime_units):
                if round_item:
                    # months and days start at 1
                    rounded_dt[dt_part] = 1 if period in ("mon", "d") else 0
                elif rounding.startswith(period):
                    # once we match the period, reset all subsequent values
                    round_item = period
            result_date = datetime(*rounded_dt, tzinfo=timezone.utc)  # type: ignore
            if not round_down:
                # Use dateutil relativedelta to add one to whatever rounding
                # unit was specified
                units = RD_UNIT_MAP.get(round_item or "d", "days")
                # expand dict to args for relativedelta
                result_date = result_date + relativedelta(**({units: +1}))  # type: ignore[arg-type]
        return result_date

    @staticmethod
    def _parse_timedelta(time_range: str = "0") -> timedelta:
        """Parse time period string and return equivalent timedelta."""
        tr_regex = r"(?P<sign>[+\-]?)\s*(?P<value>[\d]+)\s*(?P<unit>(mon|[ywdhms]?))"
        m_time = re.match(tr_regex, time_range.strip(), re.IGNORECASE)

        if not m_time or "value" not in m_time.groupdict():
            return timedelta(0)
        tm_val = int(m_time.groupdict()["sign"] + m_time.groupdict()["value"])
        tm_unit = m_time.groupdict()["unit"].lower() if m_time.groupdict()["unit"] else "d"
        # Use relative delta to build the timedelta based on the units
        # in the time range expression
        unit_param = RD_UNIT_MAP.get(tm_unit, "days")
        # expand dict to args for relativedelta
        return relativedelta(**({unit_param: tm_val}))  # type: ignore[arg-type,return-value]

    @staticmethod
    def _parse_param_list(param_value: Any) -> list[Any]:
        """Parse list-like, comma-delim str or single value."""
        if isinstance(param_value, list):
            return param_value
        if isinstance(param_value, str) and "," in param_value:
            return [item.strip() for item in param_value.split(",")]
        # ndim is 1 for numpy arrays and pandas Series, Index and extension arrays
        if (
            isinstance(param_value, (tuple, range, Set, ValuesView))
            or getattr(param_value, "ndim", 0) == 1
        ):
            return list(param_value)
        return [param_value]

    @staticmethod
    def _format_datetime_default(date_time: datetime) -> str:
        if date_time.tzinfo:
            return date_time.isoformat(sep="T")
        return date_time.isoformat(sep="T") + "Z"

    @staticmethod
    def _format_list_default(item_list: list[Any]) -> str:
        """Return formatted list parameter."""
        fmt_list = []
        for item in item_list:
            if isinstance(item, str):
                fmt_list.append(f"'{item}'")
            else:
                fmt_list.append(f"{item}")
        return ", ".join(fmt_list)

    def help(self):
        """Print help for query."""
        print("Query: ", self.name)
        if self.query_store is not None:
            print("Data source: ", self.query_store.environment)
        print(self.create_doc_string())
        print("Query:")
        print(self.query)

    def create_doc_string(self) -> str:
        """
        Return a doc string for the query.

        Returns
        -------
        str
            New-line delimited docstring dynamically
            created from query definition properties.

        """
        param_block = ["Parameters", "----------"]
        for p_name, p_props in sorted(self.params.items()):
            if "default" in p_props:
                optional = " (optional)"
                def_value = p_props["default"]
                if isinstance(def_value, str) and len(def_value) > 50:
                    def_value = f"{def_value[:50]}..."
            else:
                optional = ""
                def_value = None
            param_block.extend(
                (
                    f"{p_name}: {p_props.get('type', 'Any')}{optional}",
                    f"    {p_props.get('description', 'no description')}",
                )
            )

            if def_value:
                param_block.append(f"    (default value is: {def_value})")
            if "aliases" in p_props:
                aliases = p_props["aliases"]
                if isinstance(aliases, str):
                    aliases = [aliases]
                alias_list = ", ".join(f"'{alias}'" for alias in aliases)
                param_block.append(f"    Aliases: {alias_list}")
        doc_string = [f"{self.description}", ""]
        return "\n".join(doc_string + param_block)

    def validate(self) -> tuple[bool, list[str]]:
        """
        Validate the source to ensure that all required properties are present.

        Returns
        -------
        bool
            True if validation is successful.

        """
        req_source_items = {"args"}
        # match items surrounded by single {} but not double
        param_pattern = r"{(?<!{{)(?!{)([^}]+)}(?!})(?<!}})"

        valid_failures = []

        # Need req_source_items AND query item to be present
        source_props = self._source.keys() | self.defaults.keys()
        if not req_source_items.issubset(source_props):
            msg = (
                f"Source {self.name} does not have all required "
                + f"elements: {req_source_items - source_props}"
            )
            valid_failures.append(msg)
        if not self._query:
            msg = f'Source {self.name} does not have "query" property ' + "in args element."
            valid_failures.append(msg)

        # Now get the query and the parameter definitions from the source and
        # check that every parameter specified in the query has a corresponding
        # 'parameter definition in either the source or the defaults.
        source_params = self.params.keys()
        try:
            data = json.loads(self._query)
            q_params = {
                value
                for line in json.dumps(data, indent=2).split("\n")
                for value in set(re.findall(param_pattern, line))
            }
        except JSONDecodeError:
            q_params = set(re.findall(param_pattern, self._query))

        missing_params = q_params - source_params
        if missing_params:
            msg = (
                f"Source {self.name} has parameters that are defined in "
                + "the query but not included in either defaults or "
                + "query-specific parameters element(s)\n"
                + f"Missing parameters are {missing_params}"
            )
            valid_failures.append(msg)

        missing_types = {
            p_name for p_name, p_props in self.params.items() if "type" not in p_props
        }
        if missing_types:
            msg = (
                f"Source {self.name} has parameters that are defined in "
                + 'the query but do not have a valid "type" property\n'
                + f"Parameters with missing types are {missing_types}"
            )
            valid_failures.append(msg)
        return (not valid_failures, valid_failures)

    def _replace_query_macros(self):
        """Replace any macro strings in the query with substitutions."""
        replace_keys = re.findall(r"\$\<([^>]+)\>\$?", self._query)
        if not replace_keys:
            return
        replace_values = {}
        if "query_macros" in self._source:
            replace_values = {
                name: properties.get("value", "")
                for name, properties in self["query_macros"].items()
            }
        for key in replace_keys:
            if key in replace_keys:
                replacement = replace_values.get(key, "")
                self._query = self._query.replace(f"$<{key}>$", replacement)
        self._query = re.sub("\n{2,}", "\n", self._query)
