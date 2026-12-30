"""Unit tests for remembering the compiled texts of macros."""

import unittest
from unittest.mock import patch

from jinja2 import TemplateSyntaxError
from jinja2.sandbox import SandboxedEnvironment

from timApp.markdown.autocounters import TimSandboxedEnvironment


class CompiledTemplateTest(unittest.TestCase):
    """TimSandboxedEnvironment.compiled"""

    def setUp(self) -> None:
        """Make an environment whose filters count their calls."""
        self.env = TimSandboxedEnvironment()
        self.calls = 0

        def count(value: str) -> str:
            """Give the value with a growing number.

            :param value: The value.
            :return: The value and the number of the call.
            """
            self.calls += 1
            return f"{value}{self.calls}"

        for name in ("c_", "c_eq", "ref", "shuffle"):
            self.env.filters[name] = count

    def test_one_text_is_compiled_once(self):
        original = SandboxedEnvironment.compile
        with patch.object(
            SandboxedEnvironment, "compile", autospec=True, side_effect=original
        ) as compiled:
            results = [
                self.env.compiled("a %%x%% {% set y = x %}%%y%%").render({"x": x})
                for x in (1, 2)
            ]
        self.assertEqual(["a 1 1", "a 2 2"], results)
        self.assertEqual(1, compiled.call_count)

    def test_changing_filters_are_called_each_time(self):
        """Jinja calls a filter of a constant when it compiles the text."""
        for name in ("c_", "c_eq", "ref", "shuffle"):
            text = f"%%'a'|{name}%%"
            first, second = (self.env.compiled(text).render({}) for _ in range(2))
            self.assertNotEqual(first, second, name)

    def test_syntax_error(self):
        for _ in range(2):
            with self.assertRaises(TemplateSyntaxError):
                self.env.compiled("%%x")
