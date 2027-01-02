"""Tests for conflict notes inside the conflicting block."""

import unittest

from timApp.document.block_merge import build_merged_blocks
from timApp.document.block_merge_warnings import CONFLICT_ATTR
from timApp.document.conflict_notes import (
    CONFLICT_CLASS,
    broken_conflict_lines,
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
        self.assertTrue(lines[1].startswith("<<<<<<< [conflict] "))
        self.assertEqual(
            ["a TIM", "||||||| [conflict] original:", "a", "=======", "a ZIP"],
            lines[2:7],
        )
        self.assertTrue(lines[7].startswith(">>>>>>> [conflict base=BASE] "))
        self.assertEqual("y", lines[8])
        self.assertEqual("x\na TIM\ny", strip_conflict_notes(block["md"]))

    def test_marking_again_changes_nothing(self):
        final, _, _ = merge("x\na\ny", "x\na TIM\ny", "x\na ZIP\ny")
        again, markers, _ = merge("x\na\ny", final[0]["md"], "x\na ZIP\ny")
        self.assertEqual([], markers)
        self.assertEqual(final[0]["md"], again[0]["md"])
        self.assertEqual([CONFLICT_CLASS], again[0]["attrs"]["classes"])

    def test_heading_conflict_keeps_the_block_and_its_id(self):
        final, _, _ = merge("# T\n\nbody", "# T TIM\n\nbody", "# T ZIP\n\nbody")
        text = DocumentWriter(final).get_text()
        self.assertTrue(text.startswith('#- {id="a" .tim-conflict}\n<<<<<<< '))
        blocks = DocumentParser(text).get_blocks()
        self.assertEqual(1, len(blocks))
        self.assertEqual("a", blocks[0]["id"])
        self.assertNotIn("atom", text)

        # Either version kept without the notes stays the same block.
        for kept in ("# T TIM", "# T ZIP"):
            lines = text.split("\n")
            note = [
                i for i, line in enumerate(lines) if line.startswith(("<<<", ">>>"))
            ]
            resolved = lines[: note[0]] + [kept] + lines[note[1] + 1 :]
            blocks = DocumentParser("\n".join(resolved)).get_blocks()
            self.assertEqual(
                [("a", f"{kept}\n\nbody")], [(b["id"], b["md"]) for b in blocks]
            )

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

    def test_heading_after_hash_dash_splits_without_conflict_class(self):
        blocks = DocumentParser('#- {id="a"}\n## Heading\nbody').get_blocks()
        self.assertEqual(2, len(blocks))

    def test_plugins_and_settings_are_marked_inside_the_block(self):
        for attrs in ({"plugin": "csPlugin", "taskId": "t"}, {"settings": ""}):
            final, markers, _ = merge("a: 1\nb: 1", "a: 2\nb: 1", "a: 3\nb: 1", attrs)
            self.assertEqual([], markers)
            self.assertEqual("a: 2\nb: 1", strip_conflict_notes(final[0]["md"]))
            text = DocumentWriter(final).get_text()
            blocks = DocumentParser(text).get_blocks()
            self.assertEqual(
                [("a", final[0]["md"])], [(b["id"], b["md"]) for b in blocks]
            )

    def test_references_and_attribute_conflicts_get_marker_blocks(self):
        _, markers, _ = build_merged_blocks(
            [{"id": "a", "md": "a", "attrs": {"rd": "1", "rp": "x"}}],
            [{"id": "a", "md": "a TIM", "attrs": {"rd": "1", "rp": "x"}}],
            [{"id": "a", "md": "a ZIP", "attrs": {"rd": "1", "rp": "x"}}],
        )
        self.assertEqual(1, len(markers))
        _, markers, _ = build_merged_blocks(
            [{"id": "a", "md": "a", "attrs": {"n": "0"}}],
            [{"id": "a", "md": "a TIM", "attrs": {"n": "1"}}],
            [{"id": "a", "md": "a ZIP", "attrs": {"n": "2"}}],
        )
        self.assertEqual(1, len(markers))

    def test_own_conflict_markers_get_marker_blocks(self):
        """A guide to Git may have conflict markers of its own."""
        guide = "<<<<<<< HEAD\nmine\n=======\ntheirs\n>>>>>>> branch"
        _, markers, _ = merge(f"a\n{guide}", f"a TIM\n{guide}", f"a ZIP\n{guide}")
        self.assertEqual(1, len(markers))
        self.assertFalse(has_conflict_notes(guide))
        self.assertEqual(guide, strip_conflict_notes(guide))
        self.assertEqual([], broken_conflict_lines(guide))

    def test_base_part_is_optional_and_not_in_force(self):
        start = "<<<<<<< [conflict] text"
        end = ">>>>>>> [conflict base=x] ZIP"
        for md in (
            f"x\n{start}\nmine\n||||||| [conflict] original:\nold\n=======\ntheirs\n{end}",
            f"x\n{start}\nmine\n=======\ntheirs\n{end}",
        ):
            self.assertEqual([], broken_conflict_lines(md))
            self.assertEqual("x\nmine", strip_conflict_notes(md))

    def test_broken_notes_are_found_and_kept(self):
        start = "<<<<<<< [conflict] text"
        end = ">>>>>>> [conflict base=x] ZIP"
        for md in (
            f"x\n{start}\nmine\ntheirs\n{end}",
            f"x\n{start}\nmine\n=======\ntheirs",
            f"x\nmine\n=======\ntheirs\n{end}",
            f"x\n{start}\na\n=======\nb\n=======\nc\n{end}",
            f"x\n{start}\na\n=======\nb\n||||||| [conflict] original:\nc\n{end}",
            "x\n||||||| [conflict] original:\nold",
        ):
            self.assertTrue(has_conflict_notes(md))
            self.assertTrue(broken_conflict_lines(md))
            self.assertEqual(md, strip_conflict_notes(md))


if __name__ == "__main__":
    unittest.main()
