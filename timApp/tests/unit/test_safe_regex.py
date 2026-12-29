"""Tests of the regular expressions that users write."""

import re
import unittest

from timApp.util.safe_regex import compile_user_regex


class SafeRegexTest(unittest.TestCase):
    """Slow expressions are refused, ordinary ones are not."""

    def test_ordinary_expressions(self) -> None:
        """Expressions that exclude items by their paths are accepted."""
        for pattern in (
            "drafts",
            r"^users/.*/(old|test)$",
            r"(?:.*/)?[^/]*\.bak(?:/|$)|(?:^a/b(?:/.*)?$)",
            "(a|b|c)*x",
            "(?:ab){3}+",
            r"(\d{4}-){1,3}",
            "a^",
        ):
            with self.subTest(pattern=pattern):
                self.assertEqual(pattern, compile_user_regex(pattern).pattern)

    def test_slow_and_invalid_expressions(self) -> None:
        """A repeat in a repeat can take hours, so it is refused as an error."""
        for pattern in (
            "(a+)+$",
            "(a|ab)*x",
            "((x?a)*b)*",
            "(?=(a*)*b)",
            "(a+){1,9}",
            "(a?){50}",
            "(",
            "(" * 5000 + ")" * 5000,
        ):
            with self.subTest(pattern=pattern[:20]), self.assertRaises(re.error):
                compile_user_regex(pattern)
