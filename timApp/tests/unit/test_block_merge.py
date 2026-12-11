import unittest

# noinspection protected-member
from timApp.document.block_merge import (
    classify_blocks,
    merge_blocks,
    build_merged_blocks,
    MergeContext,
    MergeResult,
    _imp,
    apply_merged_blocks_to_doc,
    _block_to_markdown,
)
from timApp.document.block_order_compare import compare_block_orders
from timApp.document.block_merge_warnings import (
    build_red_warning_block,
    ensure_block_anchor,
    apply_order_conflict_warnings,
)

from unittest.mock import patch

from timApp.document.block_merge import BlockMergeResult
from timApp.document.block_order_compare import OrderMergeResult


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

    def test_compare_block_orders_identical_and_new_blocks(self) -> None:
        """Verify matching orders with new blocks produce no conflicts."""
        tim_ids = ["b1", "b2", "tim_new", "b3"]
        incoming_ids = ["b1", "inc_new", "b2", "b3"]

        res = compare_block_orders(tim_ids, incoming_ids)

        self.assertEqual(res.conflicts, [])
        self.assertIn("b1", res.ordered_ids)
        self.assertIn("b2", res.ordered_ids)
        self.assertIn("b3", res.ordered_ids)
        self.assertIn("tim_new", res.ordered_ids)
        self.assertIn("inc_new", res.ordered_ids)
        self.assertLess(res.ordered_ids.index("b1"), res.ordered_ids.index("b2"))
        self.assertLess(res.ordered_ids.index("b2"), res.ordered_ids.index("b3"))

    def test_compare_block_orders_scrambled_swap_conflicts(self) -> None:
        """Verify scrambled order like 1 2 3 4 5 vs 5 2 1 4 3 flags swap conflicts."""
        tim_ids = ["1", "2", "3", "4", "5"]
        incoming_ids = ["5", "2", "1", "4", "3"]

        res = compare_block_orders(tim_ids, incoming_ids)

        self.assertEqual(set(res.ordered_ids), {"1", "2", "3", "4", "5"})
        self.assertTrue(len(res.conflicts) > 0)
        conflict_pairs = {c["pair"] for c in res.conflicts}
        self.assertIn(("1", "5"), conflict_pairs)
        self.assertTrue(len(res.accepted) > 0)


class TestBlockMergeWarnings(unittest.TestCase):
    """Unit tests for block anchor generation and red order-conflict warning blocks."""

    def test_ensure_block_anchor_adds_block_id_when_missing(self) -> None:
        """Add #block<id> to header when no anchor exists."""
        updated_md, anchor = ensure_block_anchor("# Otsikko", "42")

        self.assertEqual(anchor, "block42")
        self.assertEqual(updated_md, "# Otsikko {#block42}")

    def test_ensure_block_anchor_keeps_existing_anchor(self) -> None:
        """Preserve an existing #name anchor in the block header."""
        original = "# Otsikko {#oma-ankkuri}"
        updated_md, anchor = ensure_block_anchor(original, "42")

        self.assertEqual(anchor, "oma-ankkuri")
        self.assertEqual(updated_md, original)

    def test_build_red_warning_block_contains_anchor_link_and_red_bg(self) -> None:
        """Build a red TIM warning block linking to the target anchor."""
        conflict = {"winner_id": "10", "loser_id": "5"}
        warning = build_red_warning_block(conflict, "block10")

        self.assertEqual(warning["attrs"]["bg"], "red")
        self.assertIn("(#block10)", warning["md"])
        self.assertIn("poista", warning["md"].lower())


class TestApplyOrderConflictWarnings(unittest.TestCase):
    """Unit tests for applying anchors and red order-conflict warning blocks."""

    def test_apply_order_conflict_warnings_adds_anchor_and_places_red_block(
        self,
    ) -> None:
        """Ensure winner gets #block<id> anchor and red warning sits after loser."""
        blocks_by_id = {
            "1": {"id": "1", "md": "# Ensimmäinen"},
            "2": {"id": "2", "md": "# Toinen"},
            "5": {"id": "5", "md": "# Viides"},
        }
        merge_result = BlockMergeResult(
            entries=[],
            content_conflicts=[],
            order=OrderMergeResult(
                ordered_ids=["5", "1", "2"],
                accepted=[],
                conflicts=[{"winner_id": "5", "loser_id": "1"}],
            ),
        )

        ordered_blocks, warning_blocks = apply_order_conflict_warnings(
            merge_result,
            blocks_by_id,
        )

        # 1. Voittajalohkolla ("5") on nyt #block5-ankkuri
        self.assertEqual(blocks_by_id["5"]["md"], "# Viides {#block5}")

        # 2. Punainen huomiolohko luotiin ja linkittää ankkuriin #block5
        self.assertEqual(len(warning_blocks), 1)
        warning = warning_blocks[0]
        self.assertEqual(warning["attrs"]["bg"], "red")
        self.assertIn("(#block5)", warning["md"])

        # 3. Häviäjän ("1") perässä heti seuraavana on punainen huomiolohko
        ordered_ids = [b["id"] for b in ordered_blocks]
        loser_pos = ordered_ids.index("1")
        self.assertEqual(ordered_blocks[loser_pos + 1], warning)
        self.assertEqual(ordered_ids[-1], "2")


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
        blocks_by_id = {
            "b1": {"id": "b1", "md": "# Lohko 1"},
            "b2": {"id": "b2", "md": "# Lohko 2"},
        }

        final_blocks, warning_blocks, merge_result = build_merged_blocks(
            base_blocks=base,
            tim_blocks=tim,
            incoming_blocks=incoming,
            blocks_by_id=blocks_by_id,
        )

        self.assertEqual(merge_result.order_conflicts, [])
        self.assertEqual(warning_blocks, [])
        self.assertEqual(blocks_by_id["b1"]["md"], "# Lohko 1")
        self.assertEqual(blocks_by_id["b2"]["md"], "# Lohko 2")
        self.assertTrue(any(c["id"] == "b1" for c in merge_result.content_conflicts))
        self.assertTrue(blocks_by_id["b1"].get("has_content_conflict"))
        self.assertEqual(
            [b["id"] for b in final_blocks],
            [bid for bid in merge_result.ordered_ids if bid in blocks_by_id],
        )

    def test_build_merged_blocks_with_order_conflict(self) -> None:
        """Add winner anchor and place red warning after loser when order_conflicts exists."""
        base = [
            {"id": "1", "md": "Base 1"},
            {"id": "5", "md": "Base 5"},
        ]
        tim = [
            {"id": "1", "md": "TIM 1"},
            {"id": "5", "md": "TIM 5"},
        ]
        incoming = [
            {"id": "5", "md": "Incoming 5"},
            {"id": "1", "md": "Incoming 1"},
        ]
        blocks_by_id = {
            "1": {"id": "1", "md": "# Ykkönen"},
            "5": {"id": "5", "md": "# Vitonen"},
        }

        mocked_result = BlockMergeResult(
            entries=[],
            content_conflicts=[{"id": "1", "reason": "both_modified"}],
            order=OrderMergeResult(
                ordered_ids=["5", "1"],
                accepted=[],
                conflicts=[{"winner_id": "5", "loser_id": "1"}],
            ),
        )

        with patch(
            "timApp.document.block_merge.merge_blocks",
            return_value=mocked_result,
        ):
            final_blocks, warning_blocks, merge_result = build_merged_blocks(
                base_blocks=base,
                tim_blocks=tim,
                incoming_blocks=incoming,
                blocks_by_id=blocks_by_id,
            )

        self.assertEqual(len(merge_result.order_conflicts), 1)
        self.assertEqual(blocks_by_id["5"]["md"], "# Vitonen {#block5}")
        self.assertTrue(blocks_by_id["1"].get("has_content_conflict"))

        self.assertEqual(len(warning_blocks), 1)
        warning = warning_blocks[0]
        self.assertEqual(warning["attrs"]["bg"], "red")
        self.assertIn("(#block5)", warning["md"])

        loser_idx = final_blocks.index(blocks_by_id["1"])
        self.assertEqual(final_blocks[loser_idx + 1], warning)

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


class _DummyParagraph:
    """Minimal paragraph stand-in for unit testing document updates."""

    def __init__(self, par_id: str, md: str = "") -> None:
        self.id = par_id
        self.md = md
        self.saved = False

    def set_markdown(self, md: str) -> None:
        self.md = md

    def save(self) -> None:
        self.saved = True


class _DummyDoc:
    """Minimal Document stand-in recording updated and added paragraphs."""

    def __init__(self, initial_paragraphs: dict[str, str] | None = None) -> None:
        self._paragraphs = {
            pid: _DummyParagraph(pid, md)
            for pid, md in (initial_paragraphs or {}).items()
        }
        self.added_paragraphs: list[tuple[str, str | None]] = []

    def has_paragraph(self, par_id: str) -> bool:
        return par_id in self._paragraphs

    def get_paragraph(self, par_id: str) -> _DummyParagraph:
        return self._paragraphs[par_id]

    def add_paragraph(self, md: str, par_id: str | None = None) -> None:
        self.added_paragraphs.append((md, par_id))
        if par_id:
            self._paragraphs[par_id] = _DummyParagraph(par_id, md)


class TestApplyMergedBlocksToDoc(unittest.TestCase):
    """Unit tests for apply_merged_blocks_to_doc warning and conflict propagation."""

    def test_propagates_warning_blocks_and_content_conflicts(self) -> None:
        """Return warning_blocks and content_conflicts and write warnings to doc."""
        doc = _DummyDoc({"1": "# Lohko 1", "5": "# Lohko 5"})
        base = [{"id": "1", "md": "Base 1"}, {"id": "5", "md": "Base 5"}]
        tim = [{"id": "1", "md": "TIM 1"}, {"id": "5", "md": "TIM 5"}]
        incoming = [{"id": "5", "md": "Incoming 5"}, {"id": "1", "md": "Incoming 1"}]
        blocks_by_id = {
            "1": {"id": "1", "md": "# Lohko 1"},
            "5": {"id": "5", "md": "# Lohko 5"},
        }

        mocked_result = BlockMergeResult(
            entries=[],
            content_conflicts=[{"id": "1", "reason": "conflict_both_changed"}],
            order=OrderMergeResult(
                ordered_ids=["5", "1"],
                accepted=[],
                conflicts=[{"winner_id": "5", "loser_id": "1"}],
            ),
        )

        with patch(
            "timApp.document.block_merge.merge_blocks",
            return_value=mocked_result,
        ):
            summary = apply_merged_blocks_to_doc(
                doc=doc,
                base_blocks=base,
                tim_blocks=tim,
                incoming_blocks=incoming,
                blocks_by_id=blocks_by_id,
            )

        self.assertEqual(len(summary["content_conflicts"]), 1)
        self.assertEqual(summary["content_conflicts"][0]["id"], "1")
        self.assertEqual(len(summary["warning_blocks"]), 1)
        self.assertEqual(summary["warning_blocks"][0]["attrs"]["bg"], "red")
        self.assertTrue(
            any("bg='red'" in md or 'bg="red"' in md for md, _ in doc.added_paragraphs)
        )

    def test_block_to_markdown_formats_tim_attributes(self) -> None:
        """Format block attributes with double quotes inside a TIM attribute block."""
        block = {
            "id": "w1",
            "md": "Warning text",
            "attrs": {"bg": "red", "conflict_type": "order_conflict"},
        }

        rendered = _block_to_markdown(block)

        self.assertIn('{bg="red" conflict_type="order_conflict"}', rendered)
        self.assertNotIn("bg='red'", rendered)


if __name__ == "__main__":
    unittest.main()
