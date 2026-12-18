import unittest
from unittest import mock

# noinspection protected-member
from timApp.document.block_merge import (
    classify_blocks,
    merge_blocks,
    build_merged_blocks,
    MergeContext,
    MergeResult,
    _imp,
    summarize_merge,
)
from timApp.document.block_order_compare import merge_block_order
from timApp.document.conflict_notes import MERGE_NOTE_CLASS
from timApp.document.block_merge_warnings import (
    CONFLICT_AFTER_ATTR,
    CONFLICT_ATTR,
    CONFLICT_BASE_AFTER_ATTR,
    CONFLICT_HERE_AFTER_ATTR,
    CONFLICT_TYPE_ATTR,
    SNIPPET_LENGTH,
    build_order_conflict_block,
    describe_block,
    missing_block_message,
)


def without_in_block_notes(test_class):
    """Test the marker blocks, which are used where notes do not fit a block."""
    return mock.patch(
        "timApp.document.in_block_conflicts.apply_in_block_conflicts",
        new=lambda *args: set(),
    )(test_class)


class TestBlockMerge(unittest.TestCase):
    """Unit tests for 0/1/2 classification and MERGE_TABLE resolution."""

    def test_classify_blocks_indices_and_missing_incoming_id(self) -> None:
        """Verify 0/1/2 states, index maps, and synthetic ids for incoming blocks."""
        base = [
            {"id": "p1", "md": "Base 1"},
            {"id": "p2", "md": "Base 2"},
        ]
        tim = [
            {"id": "p1", "md": "Base 1"},
            {"id": "p3", "md": "Added in TIM"},
        ]
        incoming = [
            {"md": "New without id first"},
            {"id": "p1", "md": "Changed in incoming"},
            {"md": "New without id second"},
        ]

        result = classify_blocks(base, tim, incoming)

        self.assertEqual(result["indices"]["base"], {"p1": 0, "p2": 1})
        self.assertEqual(result["indices"]["tim"], {"p1": 0, "p3": 1})
        self.assertEqual(
            result["indices"]["incoming"],
            {
                "__new_incoming_0": 0,
                "p1": 1,
                "__new_incoming_1": 2,
            },
        )

        self.assertEqual(result["states"]["p1"], {"base": 1, "tim": 1, "incoming": 2})
        self.assertEqual(result["states"]["p2"], {"base": 1, "tim": 0, "incoming": 0})
        self.assertEqual(result["states"]["p3"], {"base": 0, "tim": 2, "incoming": 0})
        self.assertEqual(
            result["states"]["__new_incoming_0"],
            {"base": 0, "tim": 0, "incoming": 2},
        )
        self.assertEqual(
            result["states"]["__new_incoming_1"],
            {"base": 0, "tim": 0, "incoming": 2},
        )

    def test_merge_blocks_delete_from_tim_vs_added_in_tim(self) -> None:
        """Distinguish (1, 1, 0) deletion from TIM from (0, 2, 0) TIM-only block."""
        base = [{"id": "p_del", "md": "To be deleted"}]
        tim = [
            {"id": "p_del", "md": "To be deleted"},
            {"id": "p_tim_new", "md": "TIM only"},
        ]
        incoming: list[dict[str, object]] = []

        merged = merge_blocks(base, tim, incoming)
        by_id = {entry["id"]: entry for entry in merged.entries}

        self.assertEqual(by_id["p_del"]["triple"], (1, 1, 0))
        self.assertIsNone(by_id["p_del"]["block"])
        self.assertTrue(by_id["p_del"]["delete_from_tim"])
        self.assertFalse(by_id["p_del"]["conflict"])

        self.assertEqual(by_id["p_tim_new"]["triple"], (0, 2, 0))
        self.assertEqual(
            by_id["p_tim_new"]["block"],
            {"id": "p_tim_new", "md": "TIM only"},
        )
        self.assertFalse(by_id["p_tim_new"]["delete_from_tim"])
        self.assertFalse(by_id["p_tim_new"]["conflict"])
        self.assertEqual(merged.content_conflicts, [])

    def test_merge_blocks_already_deleted_in_tim_and_delete_conflicts(self) -> None:
        """Verify (1, 0, 1) omission and (1, 2, 0) / (1, 0, 2) conflict flagging."""
        base = [
            {"id": "p_del_tim", "md": "Base A"},
            {"id": "p_mod_tim_del_inc", "md": "Base B"},
            {"id": "p_del_tim_mod_inc", "md": "Base C"},
        ]
        tim = [
            {"id": "p_mod_tim_del_inc", "md": "Edited in TIM"},
        ]
        incoming = [
            {"id": "p_del_tim", "md": "Base A"},
            {"id": "p_del_tim_mod_inc", "md": "Edited in Incoming"},
        ]

        merged = merge_blocks(base, tim, incoming)
        by_id = {entry["id"]: entry for entry in merged.entries}

        self.assertEqual(by_id["p_del_tim"]["triple"], (1, 0, 1))
        self.assertIsNone(by_id["p_del_tim"]["block"])
        self.assertFalse(by_id["p_del_tim"]["delete_from_tim"])
        self.assertFalse(by_id["p_del_tim"]["conflict"])

        self.assertEqual(by_id["p_mod_tim_del_inc"]["triple"], (1, 2, 0))
        self.assertTrue(by_id["p_mod_tim_del_inc"]["conflict"])

        self.assertEqual(by_id["p_del_tim_mod_inc"]["triple"], (1, 0, 2))
        self.assertTrue(by_id["p_del_tim_mod_inc"]["conflict"])

        conflict_ids = {c["id"] for c in merged.content_conflicts}
        self.assertEqual(conflict_ids, {"p_mod_tim_del_inc", "p_del_tim_mod_inc"})

    def test_merge_blocks_both_changed_identical_attrs_and_conflict(self) -> None:
        """Verify identical (1, 2, 2) merges cleanly while differing changes conflict."""
        base = [
            {"id": "p_same", "md": "Old", "attrs": {"align": "left"}},
            {"id": "p_attrs_only", "md": "Same md", "attrs": {"align": "left"}},
            {"id": "p_diff", "md": "Old"},
        ]
        tim = [
            {"id": "p_same", "md": "New", "attrs": {"align": "left"}},
            {"id": "p_attrs_only", "md": "Same md", "attrs": {"align": "center"}},
            {"id": "p_diff", "md": "TIM edit"},
        ]
        incoming = [
            {"id": "p_same", "md": "New", "attrs": {"align": "left"}},
            {"id": "p_attrs_only", "md": "Same md", "attrs": {"align": "left"}},
            {"id": "p_diff", "md": "Incoming edit"},
        ]

        merged = merge_blocks(base, tim, incoming)
        by_id = {entry["id"]: entry for entry in merged.entries}

        self.assertEqual(by_id["p_same"]["triple"], (1, 2, 2))
        self.assertFalse(by_id["p_same"]["conflict"])
        self.assertEqual(
            by_id["p_same"]["block"],
            {"id": "p_same", "md": "New", "attrs": {"align": "left"}},
        )

        self.assertEqual(by_id["p_attrs_only"]["triple"], (1, 2, 1))
        self.assertFalse(by_id["p_attrs_only"]["conflict"])
        self.assertEqual(
            by_id["p_attrs_only"]["block"],
            {"id": "p_attrs_only", "md": "Same md", "attrs": {"align": "center"}},
        )

        self.assertEqual(by_id["p_diff"]["triple"], (1, 2, 2))
        self.assertTrue(by_id["p_diff"]["conflict"])
        self.assertEqual(len(merged.content_conflicts), 1)
        self.assertEqual(merged.content_conflicts[0]["id"], "p_diff")

    def test_merge_blocks_new_incoming_and_both_added_same_id(self) -> None:
        """Verify (0, 0, 2) new incoming blocks and (0, 2, 2) same vs different content."""
        base: list[dict[str, object]] = []
        tim = [
            {"id": "n_same", "md": "Identical new"},
            {"id": "n_diff", "md": "TIM new"},
        ]
        incoming = [
            {"md": "Brand new anonymous"},
            {"id": "n_same", "md": "Identical new"},
            {"id": "n_diff", "md": "Incoming new"},
        ]

        merged = merge_blocks(base, tim, incoming)
        by_id = {entry["id"]: entry for entry in merged.entries}

        self.assertEqual(by_id["__new_incoming_0"]["triple"], (0, 0, 2))
        self.assertFalse(by_id["__new_incoming_0"]["conflict"])
        self.assertEqual(
            by_id["__new_incoming_0"]["block"],
            {"md": "Brand new anonymous"},
        )

        self.assertEqual(by_id["n_same"]["triple"], (0, 2, 2))
        self.assertFalse(by_id["n_same"]["conflict"])

        self.assertEqual(by_id["n_diff"]["triple"], (0, 2, 2))
        self.assertTrue(by_id["n_diff"]["conflict"])


class TestMergeBlockOrder(unittest.TestCase):
    """Unit tests for Base-aware block order merging."""

    def test_move_only_in_zip_is_applied(self) -> None:
        """Use the Incoming position for a block that only the ZIP moved."""
        res = merge_block_order(["a", "b", "c"], ["a", "b", "c"], ["b", "c", "a"])
        self.assertEqual(["b", "c", "a"], res.ordered_ids)
        self.assertEqual([], res.conflicts)

    def test_move_only_in_tim_is_kept(self) -> None:
        """Keep the TIM position for a block that only TIM moved."""
        res = merge_block_order(["a", "b", "c"], ["c", "a", "b"], ["a", "b", "c"])
        self.assertEqual(["c", "a", "b"], res.ordered_ids)
        self.assertEqual([], res.conflicts)

    def test_opposite_moves_of_same_block_conflict(self) -> None:
        """TIM moves b to the beginning and the ZIP to the end: keep TIM, report b."""
        res = merge_block_order(
            ["a", "b", "c", "d"], ["b", "a", "c", "d"], ["a", "c", "d", "b"]
        )
        self.assertEqual(["b", "a", "c", "d"], res.ordered_ids)
        self.assertEqual(
            [
                {
                    "type": "order",
                    "id": "b",
                    "incoming_prev": "d",
                    "tim_prev": None,
                    "base_prev": "a",
                }
            ],
            res.conflicts,
        )

    def test_opposite_moves_keep_other_zip_moves(self) -> None:
        """Only the conflicting block keeps its TIM order; another ZIP move is applied."""
        res = merge_block_order(
            ["a", "b", "c", "d", "e"],
            ["b", "a", "c", "d", "e"],  # TIM: b to the beginning
            ["e", "a", "c", "d", "b"],  # ZIP: b to the end, e to the beginning
        )
        self.assertEqual(["b", "e", "a", "c", "d"], res.ordered_ids)
        self.assertEqual(["b"], [c["id"] for c in res.conflicts])

    def test_zip_move_further_than_tim_move_is_not_a_conflict(self) -> None:
        """Both moved forward, the ZIP further: both changes hold, no conflict."""
        res = merge_block_order(
            ["a", "b", "c", "d"], ["b", "c", "a", "d"], ["b", "c", "d", "a"]
        )
        self.assertEqual(["b", "c", "d", "a"], res.ordered_ids)
        self.assertEqual([], res.conflicts)

    def test_moves_affecting_same_block_combine(self) -> None:
        """TIM moves y before x and the ZIP moves z to the front: both hold."""
        res = merge_block_order(["x", "y", "z"], ["y", "x", "z"], ["z", "x", "y"])
        self.assertEqual(["z", "y", "x"], res.ordered_ids)
        self.assertEqual([], res.conflicts)

    def test_moves_of_different_blocks_far_apart_combine(self) -> None:
        """TIM moves "d" to the front and the ZIP moves "a" to the end."""
        res = merge_block_order(
            ["a", "b", "c", "d"], ["d", "a", "b", "c"], ["b", "c", "d", "a"]
        )
        self.assertEqual(["d", "b", "c", "a"], res.ordered_ids)
        self.assertEqual([], res.conflicts)

    def test_tim_only_blocks_follow_their_tim_neighbour(self) -> None:
        """A TIM-only block (e.g. a marker) moves with the block before it."""
        res = merge_block_order(["a", "b", "c"], ["a", "m", "b", "c"], ["b", "c", "a"])
        self.assertEqual(["b", "c", "a", "m"], res.ordered_ids)

    def test_same_move_on_both_sides_is_not_a_conflict(self) -> None:
        """Accept a block moved to the same place on both sides."""
        res = merge_block_order(["a", "b", "c"], ["b", "c", "a"], ["b", "c", "a"])
        self.assertEqual(["b", "c", "a"], res.ordered_ids)
        self.assertEqual([], res.conflicts)

    def test_moves_on_both_sides_of_different_blocks_combine(self) -> None:
        """Apply a ZIP move and keep a TIM move of another block."""
        base = ["a", "b", "c", "d", "e"]
        tim = ["b", "a", "c", "d", "e"]  # TIM swapped a and b
        incoming = ["a", "b", "c", "e", "d"]  # ZIP swapped d and e
        res = merge_block_order(base, tim, incoming)
        self.assertEqual(["b", "a", "c", "e", "d"], res.ordered_ids)
        self.assertEqual([], res.conflicts)

    def test_new_blocks_follow_their_neighbours(self) -> None:
        """Place ZIP-only blocks after their ZIP predecessor, also at the start."""
        res = merge_block_order(
            ["a", "b"], ["a", "t", "b"], ["z0", "a", "b", "z1", "z2"]
        )
        self.assertEqual(["z0", "a", "t", "b", "z1", "z2"], res.ordered_ids)
        self.assertEqual([], res.conflicts)


# noinspection DuplicatedCode
@without_in_block_notes
class TestBuildMergedBlocks(unittest.TestCase):
    """Unit tests for build_merged_blocks with and without order conflicts."""

    def test_build_merged_blocks_without_order_conflicts(self) -> None:
        """Return ordered blocks without warning blocks when order_conflicts is empty."""
        base = [
            {"id": "b1", "md": "Base 1"},
            {"id": "b2", "md": "Base 2"},
        ]
        tim = [
            {"id": "b1", "md": "TIM 1"},
            {"id": "b2", "md": "Base 2"},
        ]
        incoming = [
            {"id": "b1", "md": "Incoming 1"},
            {"id": "b2", "md": "Base 2"},
        ]

        final_blocks, warning_blocks, merge_result = build_merged_blocks(
            base_blocks=base,
            tim_blocks=tim,
            incoming_blocks=incoming,
        )

        self.assertEqual(merge_result.order_conflicts, [])
        self.assertTrue(any(c["id"] == "b1" for c in merge_result.content_conflicts))
        # Conflict keeps the TIM version, followed by the conflict marker.
        self.assertEqual(1, len(warning_blocks))
        self.assertEqual(
            [("b1", "TIM 1"), warning_blocks[0], ("b2", "Base 2")],
            [b if b is warning_blocks[0] else (b["id"], b["md"]) for b in final_blocks],
        )
        self.assertNotIn("has_content_conflict", final_blocks[0])

    def test_build_merged_blocks_uses_merge_table_choice(self) -> None:
        """Use the block chosen by MERGE_TABLE, not the Incoming block with the same ID."""
        base = [
            {"id": "a", "md": "A"},
            {"id": "b", "md": "B"},
            {"id": "c", "md": "C"},
            {"id": "d", "md": "D"},
        ]
        tim = [
            {"id": "a", "md": "A"},
            {"id": "b", "md": "B changed in TIM"},
            {"id": "c", "md": "C"},
            {"id": "d", "md": "D"},
            {"id": "t", "md": "Added in TIM"},
        ]
        incoming = [
            {"id": "a", "md": "A changed in ZIP"},
            {"id": "b", "md": "B"},
            {"id": "d", "md": "D"},
            {"md": "Added in ZIP without id"},
        ]
        tim_copy = [dict(b) for b in tim]

        final_blocks, warning_blocks, merge_result = build_merged_blocks(
            base_blocks=base,
            tim_blocks=tim,
            incoming_blocks=incoming,
        )

        self.assertEqual([], warning_blocks)
        self.assertEqual([], merge_result.content_conflicts)
        mds = [b["md"] for b in final_blocks]
        self.assertIn("A changed in ZIP", mds)  # (1,1,2)
        self.assertIn("B changed in TIM", mds)  # (1,2,1)
        self.assertNotIn("C", mds)  # (1,1,0)
        self.assertIn("D", mds)  # (1,1,1)
        self.assertIn("Added in TIM", mds)  # (0,2,0)
        self.assertIn("Added in ZIP without id", mds)  # (0,0,2)
        self.assertEqual(5, len(final_blocks))
        self.assertEqual(
            [
                "A changed in ZIP",
                "B changed in TIM",
                "D",
                "Added in ZIP without id",  # placed right after its ZIP neighbor D
                "Added in TIM",
            ],
            mds,
        )
        self.assertNotIn("id", final_blocks[mds.index("Added in ZIP without id")])
        self.assertEqual(tim_copy, tim)

    def test_build_merged_blocks_keeps_tim_order_of_tim_only_blocks(self) -> None:
        """Keep a block added in the middle of TIM in place and place ZIP additions by neighbors."""
        base = [{"id": "a", "md": "A"}, {"id": "b", "md": "B"}, {"id": "c", "md": "C"}]
        tim = [
            {"id": "a", "md": "A"},
            {"id": "t", "md": "Added in TIM"},
            {"id": "b", "md": "B"},
            {"id": "c", "md": "C"},
        ]
        incoming = [
            {"id": "a", "md": "A"},
            {"id": "b", "md": "B"},
            {"id": "z", "md": "Added in ZIP"},
            {"id": "c", "md": "C"},
        ]

        final_blocks, warning_blocks, merge_result = build_merged_blocks(
            base, tim, incoming
        )

        self.assertEqual([], warning_blocks)
        self.assertEqual([], merge_result.order_conflicts)
        self.assertEqual(["a", "t", "b", "z", "c"], [b["id"] for b in final_blocks])

    def test_build_merged_blocks_with_order_conflict(self) -> None:
        """Keep TIM position and add one order marker when both sides moved a block."""
        base = [{"id": i, "md": i.upper()} for i in ("a", "b", "c", "d")]
        tim = [{"id": i, "md": i.upper()} for i in ("b", "a", "c", "d")]
        incoming = [{"id": i, "md": i.upper()} for i in ("a", "c", "d", "b")]
        originals = [dict(b) for b in tim + incoming]

        final_blocks, warning_blocks, merge_result = build_merged_blocks(
            base_blocks=base,
            tim_blocks=tim,
            incoming_blocks=incoming,
        )

        self.assertEqual(
            [
                {
                    "type": "order",
                    "id": "b",
                    "incoming_prev": "d",
                    "tim_prev": None,
                    "base_prev": "a",
                }
            ],
            merge_result.order_conflicts,
        )
        self.assertEqual(1, len(warning_blocks))
        marker = warning_blocks[0]
        self.assertEqual(
            {
                CONFLICT_ATTR: "b",
                CONFLICT_TYPE_ATTR: "order",
                CONFLICT_AFTER_ATTR: "d",
                CONFLICT_HERE_AFTER_ATTR: "",
                CONFLICT_BASE_AFTER_ATTR: "a",
                "classes": [MERGE_NOTE_CLASS],
            },
            marker["attrs"],
        )
        self.assertIn("(#d)", marker["md"])
        self.assertEqual(
            ["b", marker["id"], "a", "c", "d"], [b["id"] for b in final_blocks]
        )
        self.assertEqual(originals, tim + incoming)

        again, new_markers, _ = build_merged_blocks(base, final_blocks, incoming)
        self.assertEqual([], new_markers)
        self.assertEqual([b["id"] for b in final_blocks], [b["id"] for b in again])

    def test_imp_returns_red_block_with_context_info(self) -> None:
        """Return a red warning block containing context fields for _imp."""
        ctx = MergeContext(
            block_id="b99",
            states={"base": 2, "tim": 0, "incoming": 0},
            blocks={"base": {"id": "b99", "md": "Base"}, "tim": None, "incoming": None},
            indices={"base": 0, "tim": None, "incoming": None},
        )

        result = _imp(ctx)

        self.assertIsInstance(result, MergeResult)
        self.assertTrue(result.conflict)
        self.assertEqual(result.reason, "impossible_case")
        self.assertIsNotNone(result.block)
        assert result.block is not None
        self.assertEqual(result.block["attrs"]["bg"], "red")
        self.assertIn("b99", result.block["md"])


class TestSummarizeMerge(unittest.TestCase):
    """Unit tests for counting what a merge changed."""

    def test_counts_changes_moves_and_conflicts(self) -> None:
        base = [{"id": i, "md": i} for i in ("a", "b", "c", "d", "e")]
        tim = [
            {"id": "b", "md": "b"},  # TIM moves b to the beginning
            {"id": "a", "md": "a"},
            {"id": "c", "md": "c TIM"},
            {"id": "d", "md": "d"},
            {"id": "e", "md": "e"},
        ]
        incoming = [
            {"id": "e", "md": "e ZIP"},  # changed and moved to the beginning
            {"id": "a", "md": "a"},
            {"id": "c", "md": "c ZIP"},  # content conflict
            {"id": "b", "md": "b"},  # moved to the end: order conflict
            {"id": "n", "md": "new"},
        ]  # d deleted

        _, _, merge_result = build_merged_blocks(base, tim, incoming)

        self.assertEqual(
            {"changed": 1, "added": 1, "deleted": 1, "moved": 1, "conflicts": 2},
            summarize_merge(merge_result),
        )


# noinspection DuplicatedCode
class TestOrderMarkerDescription(unittest.TestCase):
    """Unit tests for describing the ZIP position in order conflict markers."""

    def test_text_block_first_line_is_quoted_and_escaped(self) -> None:
        text = describe_block({"md": "\n## Otsikko *tähti* [x] $a$\nmore"}, "id1")
        self.assertEqual("“Otsikko \\*tähti\\* \\[x\\] \\$a\\$”", text)

    def test_long_line_is_shortened(self) -> None:
        text = describe_block({"md": "x" * 100}, "id1")
        self.assertEqual("“" + "x" * (SNIPPET_LENGTH - 1) + "…”", text)

    def test_plugin_is_described_by_plugin_and_task(self) -> None:
        block = {"md": "stem: x", "attrs": {"plugin": "csPlugin", "taskId": "t1"}}
        self.assertEqual("plugin csPlugin\\, task t1", describe_block(block, "p"))
        block = {"md": "", "attrs": {"plugin": "csPlugin"}}
        self.assertEqual("plugin csPlugin", describe_block(block, "p"))

    def test_empty_or_unknown_block_uses_id(self) -> None:
        self.assertEqual("abc", describe_block({"md": "  \n"}, "abc"))
        self.assertEqual("abc", describe_block(None, "abc"))

    def test_marker_describes_and_links_zip_predecessor(self) -> None:
        marker = build_order_conflict_block(
            "b", "d", {"id": "d", "md": "dd4"}, {"id": "b", "md": "bb2"}
        )
        self.assertIn("the block “bb2” ([go to block](#b)) was moved", marker["md"])
        self.assertIn("after the block “dd4” ([go to block](#d))", marker["md"])
        self.assertEqual("d", marker["attrs"][CONFLICT_AFTER_ATTR])
        first = build_order_conflict_block("b", None)
        self.assertIn("at the beginning of the document", first["md"])

    def test_missing_block_note_describes_and_links_block(self) -> None:
        """The note does not rely on being right before the missing block."""
        text = missing_block_message({"md": "Ohjeet\nlisää"}, "p1")
        self.assertIn("The block “Ohjeet” ([go to block](#p1)) is missing", text)
        plugin = {"md": "stem: x", "attrs": {"plugin": "csPlugin", "taskId": "t1"}}
        self.assertIn(
            "The block plugin csPlugin\\, task t1 ([go to block](#p2))",
            missing_block_message(plugin, "p2"),
        )

    def test_changed_predecessor_text_does_not_duplicate_marker(self) -> None:
        """Order markers are matched by predecessor ID, not by their text."""
        base = [{"id": i, "md": i.upper()} for i in ("a", "b", "c", "d")]
        tim = [{"id": i, "md": i.upper()} for i in ("b", "a", "c", "d")]
        incoming = [{"id": i, "md": i.upper()} for i in ("a", "c", "d", "b")]

        first, markers, _ = build_merged_blocks(base, tim, incoming)
        self.assertEqual(1, len(markers))
        self.assertIn("“D”", markers[0]["md"])

        changed_tim = [
            dict(b, md="D changed in TIM") if b["id"] == "d" else b for b in first
        ]
        second, new_markers, _ = build_merged_blocks(base, changed_tim, incoming)
        self.assertEqual([], new_markers)
        self.assertEqual([b["id"] for b in first], [b["id"] for b in second])


@without_in_block_notes
class TestContentConflictBlocks(unittest.TestCase):
    """Unit tests for visible red TODO blocks of content conflicts."""

    @staticmethod
    def _markers(blocks: list[dict]) -> list[dict]:
        return [b for b in blocks if (b.get("attrs") or {}).get(CONFLICT_ATTR)]

    def test_both_changed_keeps_tim_and_shows_zip_version(self) -> None:
        """Place a marker with the ZIP version right after the kept TIM block."""
        base = [{"id": "a", "md": "A"}, {"id": "b", "md": "B"}]
        tim = [{"id": "a", "md": "A TIM"}, {"id": "b", "md": "B"}]
        incoming = [
            {"id": "a", "md": "A ZIP\n```\ncode\n```", "attrs": {"classes": ["x"]}},
            {"id": "b", "md": "B"},
        ]

        final_blocks, warning_blocks, _ = build_merged_blocks(base, tim, incoming)

        self.assertEqual(3, len(final_blocks))
        self.assertEqual(("a", "A TIM"), (final_blocks[0]["id"], final_blocks[0]["md"]))
        self.assertEqual("b", final_blocks[2]["id"])
        marker = final_blocks[1]
        self.assertEqual(
            {
                CONFLICT_ATTR: "a",
                CONFLICT_TYPE_ATTR: "both_changed",
                "classes": [MERGE_NOTE_CLASS],
            },
            marker["attrs"],
        )
        self.assertIn("{.red}", marker["md"])
        self.assertIn("A ZIP", marker["md"])
        self.assertIn(".x", marker["md"])
        # With the ID, so that keeping the ZIP version keeps the block ID.
        self.assertIn('id="a"', marker["md"])
        self.assertIn("````\n", marker["md"])  # fence longer than the inner ```
        self.assertEqual([marker], warning_blocks)

    def test_markers_name_and_link_their_block(self) -> None:
        """Markers do not rely on being right after the block they concern."""
        base = [{"id": "a", "md": "A"}, {"id": "b", "md": "B"}]
        tim = [{"id": "a", "md": "A TIM"}, {"id": "b", "md": "B TIM"}]
        incoming = [{"id": "a", "md": "A ZIP"}]

        final_blocks, _, _ = build_merged_blocks(base, tim, incoming)

        texts = {
            m["attrs"][CONFLICT_TYPE_ATTR]: m["md"] for m in self._markers(final_blocks)
        }
        self.assertIn(
            "the block “A TIM” ([go to block](#a)) was changed on both sides",
            texts["both_changed"],
        )
        self.assertIn(
            "the block “B TIM” ([go to block](#b)) was deleted in the ZIP",
            texts["deleted_in_zip"],
        )
        self.assertNotIn("above", texts["both_changed"])

    def test_editing_described_block_does_not_duplicate_marker(self) -> None:
        """Content markers are matched by the ZIP version, not by the description."""
        base = [{"id": "a", "md": "A"}]
        tim = [{"id": "a", "md": "A TIM"}]
        incoming = [{"id": "a", "md": "A ZIP"}]
        first, markers, _ = build_merged_blocks(base, tim, incoming)
        self.assertEqual(1, len(markers))

        edited = [dict(b, md="A TIM edited") if b["id"] == "a" else b for b in first]
        second, new_markers, _ = build_merged_blocks(base, edited, incoming)

        self.assertEqual([], new_markers)
        self.assertEqual(1, len(self._markers(second)))

        # A different ZIP version is a new conflict and gets its own marker.
        _, other_markers, _ = build_merged_blocks(
            base, edited, [{"id": "a", "md": "A ZIP 2"}]
        )
        self.assertEqual(1, len(other_markers))

    def test_delete_conflicts_get_markers(self) -> None:
        """Mark (1,0,2) as restored from the ZIP and (1,2,0) as kept from TIM."""
        base = [{"id": "a", "md": "A"}, {"id": "b", "md": "B"}]
        tim = [{"id": "b", "md": "B TIM"}]
        incoming = [{"id": "a", "md": "A ZIP"}]

        final_blocks, _, _ = build_merged_blocks(base, tim, incoming)

        types = {
            m["attrs"][CONFLICT_ATTR]: m["attrs"][CONFLICT_TYPE_ATTR]
            for m in self._markers(final_blocks)
        }
        self.assertEqual({"a": "deleted_in_tim", "b": "deleted_in_zip"}, types)
        mds = [b["md"] for b in final_blocks]
        self.assertIn("A ZIP", mds)
        self.assertIn("B TIM", mds)
        for block_id in ("a", "b"):
            idx = next(i for i, b in enumerate(final_blocks) if b.get("id") == block_id)
            self.assertEqual(block_id, final_blocks[idx + 1]["attrs"][CONFLICT_ATTR])

    def test_existing_marker_is_not_duplicated(self) -> None:
        """Importing the same ZIP again keeps the single existing marker."""
        base = [{"id": "a", "md": "A"}]
        tim = [{"id": "a", "md": "A TIM"}]
        incoming = [{"id": "a", "md": "A ZIP"}]

        first, _, _ = build_merged_blocks(base, tim, incoming)
        second, new_markers, merge_result = build_merged_blocks(base, first, incoming)

        self.assertEqual([], new_markers)
        self.assertEqual(1, len(self._markers(second)))
        self.assertEqual(1, len(merge_result.content_conflicts))

    def test_changed_zip_version_gets_new_marker(self) -> None:
        """A different ZIP version of the conflicting block gets its own marker."""
        base = [{"id": "a", "md": "A"}]
        tim = [{"id": "a", "md": "A TIM"}]

        first, _, _ = build_merged_blocks(base, tim, [{"id": "a", "md": "A ZIP"}])
        second, new_markers, _ = build_merged_blocks(
            base, first, [{"id": "a", "md": "A ZIP 2"}]
        )

        self.assertEqual(1, len(new_markers))
        self.assertEqual(2, len(self._markers(second)))


if __name__ == "__main__":
    unittest.main()
