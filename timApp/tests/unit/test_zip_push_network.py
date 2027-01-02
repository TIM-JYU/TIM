import json
import threading
import unittest
from http.server import BaseHTTPRequestHandler, HTTPServer
from io import BytesIO
from unittest.mock import patch

from urllib3.exceptions import ReadTimeoutError

from timApp.item.zip_push_network import (
    CHUNK_SIZE,
    RemoteTim,
    resolve_push_target,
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
        "deleted": [],
        "not_recreated": [],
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
            # Larger than one part, and read from its start wherever it is.
            content = bytes(range(256)) * (CHUNK_SIZE // 100)
            archive = BytesIO(content)
            archive.read(10)
            remote = RemoteTim(url, "user", "key", "pin", "folder", True, ["127.0.0.1"])
            with remote:
                self.assertEqual(remote.push(archive, force=True), self.result)
            assert server.received is not None
            path, body = server.received
            self.assertEqual(path, "/api/zip-transfer/push")
            self.assertIn(b'filename="transfer.zip"', body)
            self.assertEqual(1, body.count(b"\r\n\r\n" + content + b"\r\n--"))
            self.assertIn(b'name="force"\r\n\r\ntrue\r\n', body)
            server.test_status = 302
            with remote, self.assertRaises(RouteException):
                remote.push(archive)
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
            response.read.side_effect = [response_data, b""]
            with RemoteTim(
                "https://example.com", "u", "k", "p", "folder", False, []
            ) as remote:
                self.assertEqual(remote.push(BytesIO(b"zip")), self.result)
                response.read.side_effect = [response_data, b""]
                remote.push(BytesIO(b"zip"), adopt=True)
            sent = b"".join(pool.return_value.urlopen.call_args.kwargs["body"])
            self.assertIn(b'name="adopt"', sent)
            self.assertEqual(pool.call_args.args, ("8.8.8.8", 443))
            self.assertEqual(pool.call_args.kwargs["server_hostname"], "example.com")
            self.assertEqual(pool.call_args.kwargs["assert_hostname"], "example.com")
            self.assertFalse(pool.return_value.urlopen.call_args.kwargs["redirect"])

    def test_slow_answer_tells_that_the_other_tim_may_still_finish(self):
        """A read timeout is not a connection error: the other TIM may have
        received the ZIP and still import it."""
        with (
            patch(
                "timApp.item.zip_push_network.resolve_push_target",
                return_value=("https", "example.com", 443, "8.8.8.8"),
            ),
            patch("timApp.item.zip_push_network.urllib3.HTTPSConnectionPool") as pool,
            RemoteTim(
                "https://example.com", "u", "k", "p", "folder", False, [], 30
            ) as remote,
        ):
            pool.return_value.urlopen.side_effect = ReadTimeoutError(
                pool.return_value, "/api/zip-transfer/push", "Read timed out."
            )
            with self.assertRaises(RouteException) as caught:
                remote.push(BytesIO(b"zip"))
        self.assertIn("30 seconds", str(caught.exception))
        self.assertEqual(30, pool.call_args.kwargs["timeout"].read_timeout)

    def test_refusal_tells_the_reason_of_the_other_tim(self):
        """The reason in the JSON body of a refusal is shown, an HTML page is not."""
        collision = "These documents have another id here: a/koti"
        cases = (
            (json.dumps({"error": collision}).encode(), f"HTTP 400: {collision}"),
            (b"<html>Bad request</html>", "HTTP 400."),
            (json.dumps({"error": "x" * 5000}).encode(), "x" * 4000 + "…"),
        )
        for body, expected in cases:
            with (
                self.subTest(body=body[:30]),
                patch(
                    "timApp.item.zip_push_network.resolve_push_target",
                    return_value=("https", "example.com", 443, "8.8.8.8"),
                ),
                patch(
                    "timApp.item.zip_push_network.urllib3.HTTPSConnectionPool"
                ) as pool,
                RemoteTim(
                    "https://example.com", "u", "k", "p", "folder", False, []
                ) as remote,
            ):
                response = pool.return_value.urlopen.return_value
                response.status = 400
                response.read.side_effect = [body, b""]
                with self.assertRaises(RouteException) as caught:
                    remote.push(BytesIO(b"zip"))
                self.assertIn(expected, str(caught.exception.description))

    def test_pull_limits_response_and_rejects_redirects(self):
        with (
            patch(
                "timApp.item.zip_push_network.resolve_push_target",
                return_value=("https", "example.com", 443, "8.8.8.8"),
            ) as resolve,
            patch("timApp.item.zip_push_network.urllib3.HTTPSConnectionPool") as pool,
            RemoteTim(
                "https://example.com", "u", "k", "p", "folder", False, []
            ) as remote,
        ):
            response = pool.return_value.urlopen.return_value
            response.status = 200
            response.read.side_effect = [b"PK", b"zip", b""]
            sink = BytesIO()
            remote.pull(sink, 3, 5, "[]")
            self.assertEqual(b"PKzip", sink.getvalue())
            self.assertEqual(
                pool.return_value.urlopen.call_args.args[1], "/api/zip-transfer/pull"
            )
            response.read.side_effect = [b"PKz", b"ips", b""]
            with self.assertRaises(RouteException):
                remote.pull(BytesIO(), 3, 5, "[]")
            # A file must have the size that the pull told.
            for parts, valid in (([b"ab", b""], False), ([b"abc", b""], True)):
                response.read.side_effect = parts
                with self.subTest(parts=parts):
                    if valid:
                        remote.fetch_file(1, BytesIO(), 3)
                    else:
                        with self.assertRaises(RouteException):
                            remote.fetch_file(1, BytesIO(), 3)
            response.status = 302
            response.read.side_effect = [b""]
            with self.assertRaises(RouteException):
                remote.pull(BytesIO(), 3, 5, "[]")
            # The address is checked once, so every request goes to it.
            resolve.assert_called_once()

    def test_answers_about_files_are_validated(self):
        """Limits that are missing or odd are None; a bad list is refused."""
        remote = RemoteTim("https://example.com", "u", "k", "p", "folder", False, [])

        def answer(content: object):
            """Make the remote answer with a JSON value.

            :param content: The value.
            :return: The patch, to be used in with.
            """

            def post(*args):
                """Write the value to the sink of the request.

                :param args: The arguments of RemoteTim._post.
                """
                sink = next(a for a in args if isinstance(a, BytesIO))
                sink.write(json.dumps(content).encode())

            return patch.object(RemoteTim, "_post", side_effect=post)

        with answer({"known": ["a.png"], "max_file_size": 5, "max_upload_size": "x"}):
            files = remote.ask_files("[]")
        self.assertEqual({"a.png"}, files.known)
        self.assertEqual(5, files.max_file_size)
        self.assertIsNone(files.max_upload_size)
        self.assertIsNone(files.max_request_size)
        for value in ([], {}, {"known": [1]}):
            with (
                self.subTest(value=value),
                answer(value),
                self.assertRaises(RouteException),
            ):
                remote.ask_files("[]")
        good = {
            "attached": [{"path": "a.png", "document": "d"}],
            "unchanged": [],
            "skipped": [],
        }
        with answer(good):
            self.assertEqual(
                good, remote.upload_file("a.png", "0" * 40, 1, BytesIO(b"a"), [], 5)
            )
        for value in ([], {**good, "attached": [1]}, {**good, "skipped": None}):
            with (
                self.subTest(value=value),
                answer(value),
                self.assertRaises(RouteException),
            ):
                remote.upload_file("a.png", "0" * 40, 1, BytesIO(b"a"), [], None)
