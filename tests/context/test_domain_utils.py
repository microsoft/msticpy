# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""domain_utilities extract test class."""
import ipaddress

import dns.message
import dns.resolver
import pandas as pd
import pytest
import pytest_check as check

from msticpy.context import domain_utils


def test_validate_domain():
    test_dom_val = domain_utils.DomainValidator()
    valid_tld = test_dom_val.validate_tld("www.microsoft.com")
    resolvable = test_dom_val.is_resolvable("www.microsoft.com")
    blacklisted = test_dom_val.in_abuse_list("www.microsoft.com")
    assert valid_tld
    assert resolvable
    assert not blacklisted[0]


def test_validate_domain_fail():
    test_dom_val = domain_utils.DomainValidator()
    valid_tld = test_dom_val.validate_tld("www.contoso.garbage")
    resolvable = test_dom_val.is_resolvable("www.contoso.garbage")
    blacklisted = test_dom_val.in_abuse_list("www.contoso.garbage")
    assert not valid_tld
    assert not resolvable
    assert not blacklisted[0]
    assert blacklisted[1] is None


def test_resolver_funcs():
    """Test domain utils functions."""
    result = domain_utils.dns_resolve("www.microsoft.com")
    check.is_not_none(result["qname"])
    check.is_true(result["rrset"])
    ip = result["rrset"][0]
    result = domain_utils.dns_resolve("www.contoso.garbage")
    check.is_not_none(result)
    check.is_false(result.get("rrset"))

    result = domain_utils.ip_rev_resolve(ip)
    check.is_not_none(result)

    result_df = domain_utils.dns_resolve_df("www.microsoft.com")
    check.is_instance(result_df, pd.DataFrame)
    check.greater_equal(len(result_df), 1)
    ip = result_df.iloc[0].rrset
    ip_addr = ipaddress.ip_address(ip)
    check.is_instance(ip_addr, (ipaddress.IPv4Address, ipaddress.IPv6Address))

    result_df = domain_utils.ip_rev_resolve_df(ip)
    check.is_instance(result_df, pd.DataFrame)
    check.greater_equal(len(result_df), 1)

    result = domain_utils.dns_components("www.microsoft.com")
    check.equal(result["subdomain"], "www")
    check.equal(result["domain"], "microsoft")
    check.equal(result["suffix"], "com")
    result = domain_utils.url_components("http://www.microsoft.com")
    check.equal(result["scheme"], "http")
    check.equal(result["host"], "www.microsoft.com")


_PTR_RECORDS = {
    "8.8.8.8.in-addr.arpa.": "dns.google.",
    "1.1.1.1.0.0.0.0.0.0.0.0.0.0.0.0.0.0.0.0.0.0.7.4.0.0.7.4.6.0.6.2.ip6.arpa.": (
        "one.one.one.one."
    ),
}


def _fake_dns_resolve(qname, rdtype="A", **_):
    """Answer only PTR queries for the names in _PTR_RECORDS."""
    if rdtype != "PTR" or str(qname) not in _PTR_RECORDS:
        raise dns.resolver.NXDOMAIN
    response = dns.message.from_text(
        f"flags QR\n;QUESTION\n{qname} IN PTR\n"
        f";ANSWER\n{qname} 300 IN PTR {_PTR_RECORDS[str(qname)]}"
    )
    query = response.question[0]
    return dns.resolver.Answer(query.name, query.rdtype, query.rdclass, response)


@pytest.mark.parametrize(
    "ip_address, host_name",
    [("8.8.8.8", "dns.google."), ("2606:4700:4700::1111", "one.one.one.one.")],
)
def test_ip_rev_resolve_host_name(monkeypatch, ip_address, host_name):
    """Test that a reverse lookup returns the host name of the IP address."""
    monkeypatch.setattr(domain_utils, "_dns_resolve", _fake_dns_resolve)

    result = domain_utils.ip_rev_resolve(ip_address)
    assert result["qname"] == ip_address
    assert result["rdtype"] == "PTR"
    assert result["rrset"] == [host_name]

    result_df = domain_utils.ip_rev_resolve_df(ip_address)
    assert result_df["rrset"].to_list() == [host_name]


@pytest.mark.parametrize("ip_address", ["192.0.2.1", "not-an-ip"])
def test_ip_rev_resolve_no_host_name(monkeypatch, ip_address):
    """Test that an IP with no PTR record, or an invalid IP, returns the error."""
    monkeypatch.setattr(domain_utils, "_dns_resolve", _fake_dns_resolve)

    result = domain_utils.ip_rev_resolve(ip_address)
    assert result["qname"] == ip_address
    assert result["rdtype"] == "PTR"
    assert result["response"]
    assert "rrset" not in result


@pytest.mark.parametrize(
    "url_domain",
    [
        "www.contoso.com",
        "https://www.contoso.com",
        "https://www.contoso.com/login?user=a",
        "https://user@www.contoso.com:8443/login",
    ],
)
def test_domain_validator_host_name(monkeypatch, url_domain):
    """Test that the host name of a URL is checked, not the whole URL."""
    hosts = []

    def _resolve(qname, *_, **__):
        hosts.append(qname)

    def _get_certificate(addr, *_, **__):
        hosts.append(addr)
        raise OSError

    monkeypatch.setattr(domain_utils, "_dns_resolve", _resolve)
    monkeypatch.setattr(domain_utils.ssl, "get_server_certificate", _get_certificate)

    validator = domain_utils.DomainValidator()
    assert validator.is_resolvable(url_domain)
    assert validator.in_abuse_list(url_domain) == (False, None)
    assert hosts == ["www.contoso.com", ("www.contoso.com", 443)]
