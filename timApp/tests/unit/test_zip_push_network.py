import json
import threading
import unittest
from http.server import BaseHTTPRequestHandler, HTTPServer
from unittest.mock import patch

from timApp.item.zip_push_network import (
    resolve_push_target,
    pull_zip,
    send_zip_push,
    valid_import_result,
)
from timApp.util.flask.requesthelper import RouteException


class RecordingServer(HTTPServer):
    """An HTTP server that answers with test_status and keeps the request."""

    test_status = 200
    received: tuple[str, bytes] | None = None


class ZipPushNetworkTest(unittest.TestCase):
    result = {
        "created_documents": ["doc"],
        "updated_documents": [],
        "unchanged_documents": [],
        "created_folders": [],
        "skipped": [],
        "marked": [],
        "partial": [],
        "rights_issues": [],
        "source_owners": [],
    }

    def test_import_result_validation(self):
        self.assertTrue(valid_import_result(self.result))
        for field, value in (
            ("created_documents", [None]),
            ("skipped", [{"path": "doc"}]),
            ("partial", [None]),
            ("rights_issues", [{"path": "doc", "reason": 1}]),
            ("source_owners", [{"path": ".", "owners": [None]}]),
        ):
            with self.subTest(field=field):
                self.assertFalse(valid_import_result({**self.result, field: value}))

    def test_address_policy(self):
        with self.assertRaises(RouteException):
            resolve_push_target("http://127.0.0.1", False, ["127.0.0.1/32"])
        with self.assertRaises(RouteException):
            resolve_push_target("https://127.0.0.1", False, [])
        with self.assertRaises(RouteException):
            resolve_push_target("https://user@example.com", False, [])
        with self.assertRaises(RouteException):
            resolve_push_target("https://example.com/view/test", False, [])
        self.assertEqual(
            resolve_push_target("http://127.0.0.1:1234/", True, ["127.0.0.1/32"]),
            ("http", "127.0.0.1", 1234, "127.0.0.1"),
        )

    def test_dns_results_are_checked_and_connection_is_pinned(self):
        public = (2, 1, 6, "", ("8.8.8.8", 443))
        private = (2, 1, 6, "", ("127.0.0.1", 443))
        with patch("socket.getaddrinfo", return_value=[public, private]):
            with self.assertRaises(RouteException):
                resolve_push_target("https://example.com", False, [])
        with patch("socket.getaddrinfo", return_value=[public]):
            self.assertEqual(
                resolve_push_target("https://example.com", False, []),
                ("https", "example.com", 443, "8.8.8.8"),
            )
        translated_private = (10, 1, 6, "", ("64:ff9b::a00:1", 443, 0, 0))
        with patch("socket.getaddrinfo", return_value=[translated_private]):
            with self.assertRaises(RouteException):
                resolve_push_target("https://example.com", False, [])

    def test_http_transfer_and_redirect_rejection(self):
        class Handler(BaseHTTPRequestHandler):
            def do_POST(self):
                size = int(self.headers["Content-Length"])
                recorder = self.server
                assert isinstance(recorder, RecordingServer)
                recorder.received = (self.path, self.rfile.read(size))
                self.send_response(recorder.test_status)
                self.end_headers()
                self.wfile.write(json.dumps(ZipPushNetworkTest.result).encode())

            # The base class names the parameter format.
            # noinspection PyShadowingBuiltins
            def log_message(self, format, *args):
                pass

        server = RecordingServer(("127.0.0.1", 0), Handler)
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            url = f"http://127.0.0.1:{server.server_port}"
            push = (url, "user", "key", "pin", "folder", b"zip", True, ["127.0.0.1"])
            self.assertEqual(send_zip_push(*push), self.result)
            assert server.received is not None
            path, body = server.received
            self.assertEqual(path, "/api/zip-transfer/push")
            self.assertIn(b'filename="transfer.zip"', body)
            self.assertIn(b"zip", body)
            server.test_status = 302
            with self.assertRaises(RouteException):
                send_zip_push(*push)
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_https_uses_verified_hostname_with_pinned_address(self):
        response_data = json.dumps(self.result).encode()
        with (
            patch(
                "timApp.item.zip_push_network.resolve_push_target",
                return_value=("https", "example.com", 443, "8.8.8.8"),
            ),
            patch("timApp.item.zip_push_network.urllib3.HTTPSConnectionPool") as pool,
        ):
            response = pool.return_value.urlopen.return_value
            response.status = 200
            response.read.return_value = response_data
            self.assertEqual(
                send_zip_push(
                    "https://example.com", "u", "k", "p", "folder", b"zip", False, []
                ),
                self.result,
            )
            self.assertEqual(pool.call_args.args, ("8.8.8.8", 443))
            self.assertEqual(pool.call_args.kwargs["server_hostname"], "example.com")
            self.assertEqual(pool.call_args.kwargs["assert_hostname"], "example.com")
            self.assertFalse(pool.return_value.urlopen.call_args.kwargs["redirect"])

    def test_pull_limits_response_and_rejects_redirects(self):
        with (
            patch(
                "timApp.item.zip_push_network.resolve_push_target",
                return_value=("https", "example.com", 443, "8.8.8.8"),
            ),
            patch("timApp.item.zip_push_network.urllib3.HTTPSConnectionPool") as pool,
        ):
            response = pool.return_value.urlopen.return_value
            response.status = 200
            response.read.return_value = b"PKzip"
            args = ("https://example.com", "u", "k", "p", "folder", False, [], 5)
            self.assertEqual(pull_zip(*args), b"PKzip")
            self.assertEqual(
                pool.return_value.urlopen.call_args.args[1], "/api/zip-transfer/pull"
            )
            response.read.assert_called_with(6)
            response.read.return_value = b"longer"
            with self.assertRaises(RouteException):
                pull_zip(*args)
            response.read.return_value = b""
            response.status = 302
            with self.assertRaises(RouteException):
                pull_zip(*args)
