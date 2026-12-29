import unittest
from typing import Any
from unittest.mock import patch

from timApp.item.zip_import import _merge_incoming_paragraphs  # type: ignore[protected-member]


class _FakeParagraph:
    """Minimal paragraph stand-in exposing .dict() for _merge_incoming_paragraphs."""

    def __init__(self, data: dict[str, Any]) -> None:
        self._data = data

    def dict(self) -> dict[str, Any]:
        return dict(self._data)


class _FakeDocumentWriter:
    """Minimal DocumentWriter stand-in for unit testing block serialization."""

    def __init__(self, blocks: list[dict[str, Any]]) -> None:
        self._blocks = blocks

    def get_text(self) -> str:
        return "\n\n".join(str(block.get("md") or "") for block in self._blocks)


class TestMergeIncomingParagraphs(unittest.TestCase):
    """Unit tests for _merge_incoming_paragraphs."""

    def test_keeps_missing_blocks(self) -> None:
        """Keep existing blocks not in incoming."""
        existing = [
            _FakeParagraph({"id": "b1", "md": "Keep me"}),
            _FakeParagraph({"id": "b2", "md": "Missing from incoming"}),
        ]
        incoming = [{"id": "b1", "md": "Keep me updated"}]

        with patch(
            "timApp.item.zip_import.DocumentWriter",
            side_effect=_FakeDocumentWriter,
        ):
            text, has_issues, summary = _merge_incoming_paragraphs(
                incoming_blocks=incoming,
                existing_pars=existing,  # type: ignore[arg-type]
            )

        self.assertIn("Missing from incoming", text)
        self.assertIsInstance(has_issues, bool)

    def test_base_keeps_tim_change_and_applies_zip_change(self) -> None:
        """With Base, keep a TIM-only change and apply a ZIP-only change and deletion."""
        base = [
            {"id": "b1", "md": "one"},
            {"id": "b2", "md": "two"},
            {"id": "b3", "md": "three"},
        ]
        existing = [
            _FakeParagraph({"id": "b1", "md": "one"}),
            _FakeParagraph({"id": "b2", "md": "two TIM"}),
            _FakeParagraph({"id": "b3", "md": "three"}),
        ]
        incoming = [{"id": "b1", "md": "one ZIP"}, {"id": "b2", "md": "two"}]

        with patch(
            "timApp.item.zip_import.DocumentWriter",
            side_effect=_FakeDocumentWriter,
        ):
            text, has_issues, summary = _merge_incoming_paragraphs(
                incoming_blocks=incoming,
                existing_pars=existing,  # type: ignore[arg-type]
                base_blocks=base,
            )

        self.assertEqual("one ZIP\n\ntwo TIM", text)
        self.assertFalse(has_issues)
        self.assertEqual(
            {"changed": 1, "added": 0, "deleted": 1, "moved": 0, "conflicts": 0},
            summary,
        )


if __name__ == "__main__":
    unittest.main()
