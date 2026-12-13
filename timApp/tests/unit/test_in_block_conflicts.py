"""Tests for conflict notes inside the conflicting block."""

import unittest

from timApp.document.block_merge import build_merged_blocks
from timApp.document.block_merge_warnings import CONFLICT_ATTR
from timApp.document.conflict_notes import (
    CONFLICT_CLASS,
    has_conflict_notes,
    strip_conflict_notes,
)
from timApp.document.documentparser import DocumentParser
from timApp.document.documentwriter import DocumentWriter


def merge(base_md, tim_md, incoming_md, attrs=None):
    attrs = attrs or {}
    return build_merged_blocks(
        [{"id": "a", "md": base_md, "attrs": dict(attrs), "t": "BASE"}],
        [{"id": "a", "md": tim_md, "attrs": dict(attrs), "t": "TIM"}],
        [{"id": "a", "md": incoming_md, "attrs": dict(attrs)}],
    )


class InBlockConflictTest(unittest.TestCase):
    def test_line_conflict_is_marked_inside_the_block(self):
        final, markers, _ = merge("x\na\ny", "x\na TIM\ny", "x\na ZIP\ny")
        self.assertEqual([], markers)
        self.assertEqual(1, len(final))
        block = final[0]
        self.assertEqual("a", block["id"])
        self.assertEqual([CONFLICT_CLASS], block["attrs"]["classes"])
        self.assertNotIn(CONFLICT_ATTR, block["attrs"])
        lines = block["md"].split("\n")
        self.assertEqual("x", lines[0])
        self.assertTrue(lines[1].startswith("{!conflict< "))
        self.assertTrue(lines[1].endswith(" conflict!}"))
        self.assertEqual("a TIM", lines[2])
        self.assertTrue(lines[3].startswith("{!conflict| "))
        self.assertEqual("a ZIP", lines[4])
        self.assertEqual("[both_changed base=BASE lines=1]", lines[6])
        self.assertEqual(["conflict!}", "y"], lines[7:])
        self.assertEqual("x\na TIM\ny", strip_conflict_notes(block["md"]))

    def test_marking_again_changes_nothing(self):
        final, _, _ = merge("x\na\ny", "x\na TIM\ny", "x\na ZIP\ny")
        again, markers, _ = merge("x\na\ny", final[0]["md"], "x\na ZIP\ny")
        self.assertEqual([], markers)
        self.assertEqual(final[0]["md"], again[0]["md"])
        self.assertEqual([CONFLICT_CLASS], again[0]["attrs"]["classes"])

    def test_heading_conflict_keeps_the_block_id_in_the_other_heading(self):
        final, _, _ = merge("# T\n\nbody", "# T TIM\n\nbody", "# T ZIP\n\nbody")
        lines = final[0]["md"].split("\n")
        # The heading stays the first line, so that the block stays one.
        self.assertEqual("# T TIM", lines[0])
        self.assertTrue(lines[1].startswith("{!conflict| "))
        self.assertEqual('# T ZIP {id="a"}', lines[2])

    def test_notes_with_headings_and_fences_stay_in_one_block(self):
        final, _, _ = merge(
            "x\na\ny", "x\na TIM\ny", "x\n## Heading\n```\ncode\n```\ny"
        )
        text = DocumentWriter(final).get_text()
        blocks = DocumentParser(text).get_blocks()
        self.assertEqual(1, len(blocks))
        self.assertEqual("a", blocks[0]["id"])
        self.assertNotIn("atom", text)
        self.assertEqual("x\na TIM\ny", strip_conflict_notes(blocks[0]["md"]))

    def test_plugins_and_attribute_conflicts_get_marker_blocks(self):
        _, markers, _ = merge("a", "a TIM", "a ZIP", {"plugin": "csPlugin"})
        self.assertEqual(1, len(markers))
        _, markers, _ = build_merged_blocks(
            [{"id": "a", "md": "a", "attrs": {"n": "0"}}],
            [{"id": "a", "md": "a TIM", "attrs": {"n": "1"}}],
            [{"id": "a", "md": "a ZIP", "attrs": {"n": "2"}}],
        )
        self.assertEqual(1, len(markers))

    def test_unfinished_note_is_kept(self):
        md = "x\n{!conflict| other\nno end"
        self.assertFalse(has_conflict_notes(md))
        self.assertEqual(md, strip_conflict_notes(md))


if __name__ == "__main__":
    unittest.main()
