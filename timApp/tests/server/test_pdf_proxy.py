"""Tests fetching external PDF files."""

import socket
from collections.abc import Iterator
from contextlib import contextmanager
from http.server import BaseHTTPRequestHandler, HTTPServer
from threading import Thread
from typing import Any
from unittest.mock import patch
from urllib.parse import unquote

from urllib3.util import connection

from timApp.proxy.publicrequests import is_allowed_address
from timApp.tests.server.timroutetest import TimRouteTest

PDF = b"%PDF-1.4 test"
PUBLIC_IP = "93.184.215.14"
OTHER_PUBLIC_IP = "93.184.215.15"
HOSTS = {
    "public.example": [PUBLIC_IP],
    "other.example": [OTHER_PUBLIC_IP],
    "internal.example": ["10.0.0.5"],
    "mixed.example": [PUBLIC_IP, "10.0.0.5"],
    "internal6.example": ["::ffff:10.0.0.5"],
}
NOT_ALLOWED = "URL host is not allowed"


class ExternalHandler(BaseHTTPRequestHandler):
    """An external server that has PDF files, a web page and redirects."""

    def do_GET(self) -> None:
        """Answers to a GET request."""
        path, _, target = self.path.partition("?")
        if path == "/redirect":
            self.send_response(302)
            self.send_header("Location", unquote(target))
            self.end_headers()
            return
        self.send_response(200)
        self.send_header("Content-Type", "application/pdf")
        self.end_headers()
        if self.command != "HEAD":
            self.wfile.write(b"<html></html>" if path == "/fake.pdf" else PDF)

    do_HEAD = do_GET

    def log_message(self, *args: Any) -> None:
        """
        Keeps the output of the tests clean.

        :param args: The message, not used.
        """


class PdfProxyTest(TimRouteTest):
    """Tests /getpdfproxy and /get_mimetype."""

    @contextmanager
    def external_server(self) -> Iterator[tuple[int, list[str]]]:
        """
        Starts a server that answers in all the addresses of HOSTS.

        :return: The port of the server and the list of the addresses that TIM has connected to.
        """
        server = HTTPServer(("127.0.0.1", 0), ExternalHandler)
        Thread(target=server.serve_forever, daemon=True).start()
        connected: list[str] = []
        original_getaddrinfo = socket.getaddrinfo
        original_connect = connection.create_connection

        def getaddrinfo(host: Any, port: Any, *args: Any, **kwargs: Any) -> list[Any]:
            """
            Finds the addresses of a host.

            :param host: The host.
            :param port: The port.
            :param args: The other arguments of socket.getaddrinfo.
            :param kwargs: The other keyword arguments of socket.getaddrinfo.
            :return: The addresses in HOSTS, or the real ones for the other hosts.
            """
            if host not in HOSTS:
                return original_getaddrinfo(host, port, *args, **kwargs)
            return [
                (socket.AF_INET, socket.SOCK_STREAM, 6, "", (ip, port))
                for ip in HOSTS[host]
            ]

        def connect(address: tuple[str, int], *args: Any, **kwargs: Any) -> Any:
            """
            Connects to the test server instead of the address.

            :param address: The address and the port.
            :param args: The other arguments of create_connection.
            :param kwargs: The other keyword arguments of create_connection.
            :return: The socket.
            """
            if address[1] != server.server_port:
                return original_connect(address, *args, **kwargs)
            connected.append(address[0])
            return original_connect(("127.0.0.1", server.server_port), *args, **kwargs)

        try:
            with (
                patch("socket.getaddrinfo", getaddrinfo),
                patch.object(connection, "create_connection", connect),
                self.temp_config({"DEBUG": False}),
            ):
                yield server.server_port, connected
        finally:
            server.shutdown()
            server.server_close()

    def check(self, url: str, status: int, content: str, mimetype: str | None) -> None:
        """
        Fetches a URL with both routes.

        :param url: The URL to fetch.
        :param status: The expected status of /getpdfproxy.
        :param content: The text that /getpdfproxy is expected to return.
        :param mimetype: The expected result of /get_mimetype.
        """
        with self.subTest(url=url):
            r = self.get(
                "/getpdfproxy",
                query_string={"url": url},
                expect_status=status,
                force_return_text=True,
            )
            # A PDF file comes as bytes, an error as text.
            self.assertIn(content, r.decode() if isinstance(r, bytes) else r)
            self.get(
                "/get_mimetype",
                query_string={"url": url},
                expect_content={"mimetype": mimetype},
            )

    def test_public_pdf(self):
        """PDF files of public servers are fetched, also through redirects."""
        self.login_test1()
        with self.external_server() as (port, connected):
            pdf = f"http://public.example:{port}/a.pdf"
            other = f"http://other.example:{port}/redirect?{pdf}"
            self.check(pdf, 200, PDF.decode(), "application/pdf")
            self.check(other, 200, PDF.decode(), "application/pdf")
            self.assertEqual({PUBLIC_IP, OTHER_PUBLIC_IP}, set(connected))
            # The type is what the server says, but the content is checked.
            fake = f"http://public.example:{port}/fake.pdf"
            self.check(fake, 400, "not a valid PDF document", "application/pdf")

    def test_internal_addresses(self):
        """TIM does not connect to internal addresses, not even through redirects."""
        self.login_test1()
        with self.external_server() as (port, connected):
            for host in (
                "internal.example",
                "mixed.example",
                "internal6.example",
                "127.0.0.1",
                "[::1]",
            ):
                url = f"http://{host}:{port}/a.pdf"
                self.check(url, 400, NOT_ALLOWED, None)
                self.assertEqual([], connected)
                redirect = f"http://public.example:{port}/redirect?{url}"
                self.check(redirect, 400, NOT_ALLOWED, None)
                self.assertEqual({PUBLIC_IP}, set(connected))
                connected.clear()
            self.check(f"https://internal.example:{port}/", 400, NOT_ALLOWED, None)
            self.assertEqual([], connected)

    def test_blocked_networks(self):
        """The networks in the settings are blocked also in debug mode."""
        self.login_test1()
        with (
            self.external_server() as (port, connected),
            self.temp_config({"PROXY_BLOCKED_NETWORKS": ["93.184.215.14/32"]}),
        ):
            url = f"http://public.example:{port}/a.pdf"
            redirect = f"http://other.example:{port}/redirect?{url}"
            for debug in False, True:
                with self.temp_config({"DEBUG": debug}):
                    self.check(url, 400, NOT_ALLOWED, None)
                    self.check(redirect, 400, NOT_ALLOWED, None)
            self.assertEqual({OTHER_PUBLIC_IP}, set(connected))

    def test_login_required(self):
        """The routes need login."""
        self.logout()
        for route in "/getpdfproxy", "/get_mimetype":
            self.get(
                route, query_string={"url": "http://public.example"}, expect_status=403
            )

    def test_is_allowed_address(self):
        """Only public addresses are allowed, also when IPv4 is wrapped in IPv6."""
        with self.temp_config({"DEBUG": False}):
            for ip in (
                PUBLIC_IP,
                "2606:4700::1111",
                "::ffff:8.8.8.8",
                "64:ff9b::808:808",
            ):
                self.assertTrue(is_allowed_address(ip), ip)
            for ip in (
                "0.0.0.0",
                "10.0.0.5",
                "100.64.0.1",
                "127.0.0.1",
                "169.254.169.254",
                "172.17.0.1",
                "192.168.1.1",
                "224.0.0.1",
                "::1",
                "fc00::1",
                "fe80::1",
                "ff0e::1",
                "::ffff:10.0.0.5",
                "2002:a00:5::1",
                "64:ff9b::a00:5",
            ):
                self.assertFalse(is_allowed_address(ip), ip)
