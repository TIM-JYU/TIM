"""Tests for the line-level 3-way merge of one block."""

import unittest

from timApp.document.line_merge import (
    MergeChunk,
    merge3_attrs,
    merge3_lines,
    merge3_text,
)


class LineMergeTest(unittest.TestCase):
    def test_changes_on_separate_lines_are_merged(self) -> None:
        base = "# Title\n- a\n- c\n- e"
        tim = "# Title\n- a\n- c TIM\n- e"
        incoming = "# Title TOO\n- a\n- c\n- e"
        self.assertEqual(
            "# Title TOO\n- a\n- c TIM\n- e", merge3_text(base, tim, incoming)
        )

    def test_added_line_and_changed_line_are_merged(self) -> None:
        # One side added b, the other changed the last line; nobody removed a.
        base = "- 1\n- a\n- 2"
        tim = "- 1\n- a\n- b\n- 2"
        incoming = "- 1 x\n- a\n- 2"
        self.assertEqual("- 1 x\n- a\n- b\n- 2", merge3_text(base, tim, incoming))

    def test_deleted_line_and_added_line_are_merged(self) -> None:
        base = "- a\n- b\n- c\n- d"
        tim = "- b\n- c\n- d"
        incoming = "- a\n- b\n- c\n- d\n- e"
        self.assertEqual("- b\n- c\n- d\n- e", merge3_text(base, tim, incoming))

    def test_same_change_on_both_sides_is_taken_once(self) -> None:
        base = "- a\n- b\n- c"
        tim = "- a\n- B\n- c"
        incoming = "- a x\n- a\n- B\n- c"
        self.assertEqual("- a x\n- a\n- B\n- c", merge3_text(base, tim, incoming))

    def test_same_line_changed_differently_conflicts(self) -> None:
        base = "- a\n- b\n- c"
        self.assertIsNone(merge3_text(base, "- a\n- B1\n- c", "- a\n- B2\n- c"))

    def test_insertions_at_same_place_conflict(self) -> None:
        base = "- a\n- c"
        self.assertIsNone(merge3_text(base, "- a\n- b1\n- c", "- a\n- b2\n- c"))

    def test_changes_on_adjacent_lines_conflict(self) -> None:
        base = "- a\n- b\n- c\n- d"
        self.assertIsNone(merge3_text(base, "- a\n- B\n- c\n- d", "- a\n- b\n- C\n- d"))

    def test_conflict_chunk_holds_all_versions(self) -> None:
        chunks = merge3_lines(["a", "b", "c"], ["a", "B1", "c"], ["a", "B2", "c"])
        self.assertEqual(
            [
                MergeChunk(["a"]),
                MergeChunk(["B1"], True, ("b",), ("B2",)),
                MergeChunk(["c"]),
            ],
            chunks,
        )

    def test_conflict_at_the_end(self) -> None:
        chunks = merge3_lines(["a"], ["a", "x"], ["a", "y"])
        self.assertEqual(
            [MergeChunk(["a"]), MergeChunk(["x"], True, (), ("y",))], chunks
        )

    def test_empty_texts(self) -> None:
        self.assertEqual("x", merge3_text("", "x", ""))
        self.assertEqual("", merge3_text("x", "", "x"))


class AttrMergeTest(unittest.TestCase):
    def test_different_keys_are_merged(self) -> None:
        self.assertEqual(
            {"a": "1", "b": "2", "c": "3"},
            merge3_attrs({"a": "1"}, {"a": "1", "b": "2"}, {"a": "1", "c": "3"}),
        )

    def test_removed_key_stays_removed(self) -> None:
        self.assertEqual(
            {"b": "2"},
            merge3_attrs({"a": "1"}, {}, {"a": "1", "b": "2"}),
        )

    def test_same_key_changed_differently_conflicts(self) -> None:
        self.assertIsNone(merge3_attrs({"a": "1"}, {"a": "2"}, {"a": "3"}))

    def test_key_removed_and_changed_conflicts(self) -> None:
        self.assertIsNone(merge3_attrs({"a": "1"}, {}, {"a": "3"}))


if __name__ == "__main__":
    unittest.main()
