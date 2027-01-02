"""Tests for the rules in the Caddyfile."""

import re
import unittest
from pathlib import Path

CADDYFILE = Path(__file__).resolve().parents[3] / "caddy" / "Caddyfile"


class CaddyfileTest(unittest.TestCase):
    """Checks the rule that rejects paths with ".." segments."""

    def test_traversal_pattern(self):
        """The pattern matches only paths where a whole segment is ".."."""
        m = re.search(
            r'@traversal expression `\{http\.request\.uri\.path}\.matches\("(.+)"\)`',
            CADDYFILE.read_text(encoding="utf-8"),
        )
        if m is None:
            self.fail("The traversal rule is missing from the Caddyfile")
        pattern = re.compile(m.group(1))
        # Caddy decodes %2e and %2f before matching.
        for path in ("/static/../../etc/passwd", "/../etc/passwd", "/view/.."):
            with self.subTest(path=path):
                self.assertIsNotNone(pattern.search(path))
        for path in ("/static/a.css", "/view/course/v1..2", "/view/a...b", "/..a/b"):
            with self.subTest(path=path):
                self.assertIsNone(pattern.search(path))
