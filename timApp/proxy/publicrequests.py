"""HTTP requests that connect only to public addresses.

When a user gives the URL that the server fetches, the URL must not lead to the internal
network. Checking the URL before the request is not enough: the server may redirect the
request, and the name may get another address between the check and the request.
Therefore, the address is checked here every time a connection is opened,
and the connection is opened to that same address.
"""

import socket
from ipaddress import (
    IPv4Address,
    IPv6Address,
    IPv6Network,
    ip_address,
    ip_network,
)
from typing import Any

import requests
from requests.adapters import HTTPAdapter
from urllib3 import HTTPConnectionPool, HTTPSConnectionPool
from urllib3.connection import HTTPConnection, HTTPSConnection
from urllib3.exceptions import NameResolutionError
from urllib3.util import connection

from timApp.tim_app import app

NAT64_NETWORK = IPv6Network("64:ff9b::/96")


class AddressNotAllowed(requests.exceptions.RequestException):
    """The request would have led to an address that is not allowed."""


class BlockedAddressError(Exception):
    """The same as AddressNotAllowed, but inside urllib3.

    This is not an OSError, because urllib3 would convert it to a connection error.
    """


def is_allowed_address(address: str) -> bool:
    """
    Checks whether the server may fetch a URL given by a user from an address.

    In debug mode also internal addresses are allowed, except the ones
    in PROXY_BLOCKED_NETWORKS.

    :param address: The IP address.
    :return: True if the address is public and not in PROXY_BLOCKED_NETWORKS.
    :raises ValueError: If the address or a network in the settings is not valid.
    """
    ip: IPv4Address | IPv6Address = ip_address(address)
    if isinstance(ip, IPv6Address):
        # The IPv6 address may be only a wrapper of an IPv4 address.
        if ip in NAT64_NETWORK:
            ip = IPv4Address(int(ip) & 0xFFFFFFFF)
        else:
            ip = ip.ipv4_mapped or ip.sixtofour or ip
    if any(ip in ip_network(n) for n in app.config["PROXY_BLOCKED_NETWORKS"]):
        return False
    if app.debug:
        return True
    return ip.is_global and not ip.is_multicast and not ip.is_reserved


class PublicConnectionMixin(HTTPConnection):
    """Checks the address before opening the connection."""

    def _new_conn(self) -> socket.socket:
        """
        Opens a connection to the first address of the host that answers.

        :return: The socket of the connection.
        :raises BlockedAddressError: If any address of the host is not allowed.
        :raises NameResolutionError: If the host is not found.
        :raises OSError: If no address answers.
        """
        try:
            infos = socket.getaddrinfo(
                self._dns_host.strip("[]"), self.port, 0, socket.SOCK_STREAM
            )
        except socket.gaierror as e:
            raise NameResolutionError(self.host, self, e) from e
        except UnicodeError as e:
            raise BlockedAddressError(self.host) from e
        addresses = [str(info[4][0]) for info in infos]
        if not all(is_allowed_address(a) for a in addresses):
            raise BlockedAddressError(self.host)
        error: OSError = OSError(f"No addresses for {self.host}")
        for address in addresses:
            try:
                return connection.create_connection(
                    (address, self.port),
                    self.timeout,
                    source_address=self.source_address,
                    socket_options=self.socket_options,
                )
            except OSError as e:
                error = e
        raise error


class PublicHTTPConnection(PublicConnectionMixin):
    """An HTTP connection to a public address."""


class PublicHTTPSConnection(PublicConnectionMixin, HTTPSConnection):
    """An HTTPS connection to a public address."""


class PublicHTTPConnectionPool(HTTPConnectionPool):
    """A pool of HTTP connections to a public address."""

    ConnectionCls = PublicHTTPConnection


class PublicHTTPSConnectionPool(HTTPSConnectionPool):
    """A pool of HTTPS connections to a public address."""

    ConnectionCls = PublicHTTPSConnection


class PublicAdapter(HTTPAdapter):
    """Makes requests use the connections above."""

    def init_poolmanager(self, *args: Any, **kwargs: Any) -> None:
        """
        Creates the pool manager.

        :param args: The arguments of HTTPAdapter.init_poolmanager.
        :param kwargs: The keyword arguments of HTTPAdapter.init_poolmanager.
        """
        super().init_poolmanager(*args, **kwargs)  # type: ignore[no-untyped-call]
        self.poolmanager.pool_classes_by_scheme = {
            "http": PublicHTTPConnectionPool,
            "https": PublicHTTPSConnectionPool,
        }


def public_request(method: str, url: str, **kwargs: Any) -> requests.Response:
    """
    Does the same as requests.request, but connects only to allowed addresses.

    Redirects are followed, and their addresses are checked too.

    :param method: The HTTP method.
    :param url: The URL to fetch.
    :param kwargs: The other arguments of requests.request.
    :return: The response.
    :raises AddressNotAllowed: If the URL or a redirect leads to an address that is not allowed.
    :raises requests.exceptions.RequestException: If the request fails otherwise.
    """
    with requests.Session() as session:
        # A proxy from the environment would open the connection for us, without the check.
        session.trust_env = False
        session.mount("http://", PublicAdapter())
        session.mount("https://", PublicAdapter())
        try:
            return session.request(method, url, **kwargs)
        except BlockedAddressError as e:
            raise AddressNotAllowed(f"Address not allowed: {e}") from e
