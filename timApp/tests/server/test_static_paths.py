"""Tests for requests to /static/ that reach Flask instead of Caddy."""

from timApp.notification.send_email import sent_mails_in_testing
from timApp.tests.server.timroutetest import TimRouteTest


class StaticPathTest(TimRouteTest):
    """Requests to static paths must not cause server errors."""

    def test_static_path_is_not_an_error(self):
        """A static path that does not exist gives 404 and sends no error report."""
        with self.temp_config(
            {
                "TRAP_HTTP_EXCEPTIONS": False,
                "PROPAGATE_EXCEPTIONS": False,
            }
        ):
            for path in (
                "/static/../../../../etc/passwd",
                "/static/%2e%2e/%2e%2e/etc/passwd",
                "/static/no-such-file.txt",
            ):
                with self.subTest(path=path):
                    sent_mails_in_testing.clear()
                    self.get(path, expect_status=404)
                    self.assertEqual([], sent_mails_in_testing)
