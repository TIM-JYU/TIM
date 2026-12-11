"""Unit tests for version_blocks base block reconstruction."""

from datetime import datetime, timedelta, timezone

from timApp.document.version_blocks import get_base_blocks
from timApp.tests.db.timdbtest import TimDbTest


class VersionBlocksTest(TimDbTest):
    def test_get_base_blocks_latest_and_subset(self):
        """Verify latest blocks, par_ids filtering, and missing document behavior."""
        d = self.create_doc().document
        p1 = d.add_paragraph("First paragraph")
        p2 = d.add_paragraph("Second paragraph")
        p3 = d.add_paragraph("Third paragraph")

        blocks = get_base_blocks(d.doc_id, None)
        self.assertEqual(
            [p1.get_id(), p2.get_id(), p3.get_id()], [b["id"] for b in blocks]
        )
        self.assertEqual("First paragraph", blocks[0]["md"])
        self.assertEqual(p1.get_hash(), blocks[0]["t"])

        filtered = get_base_blocks(d.doc_id, None, par_ids=[p3.get_id(), p1.get_id()])
        self.assertEqual([p1.get_id(), p3.get_id()], [b["id"] for b in filtered])

        self.assertEqual([], get_base_blocks(999999999, None))

    def test_get_base_blocks_historical_timestamp(self):
        """Verify historical version resolution using changelog timestamps."""
        d = self.create_doc().document
        p1 = d.add_paragraph("Initial text")
        p2 = d.add_paragraph("Keep me")

        # Read timestamp recorded for the version where p1 was initially added
        changelog_entries = d.get_changelog().entries
        self.assertTrue(changelog_entries)
        first_entry = next(e for e in changelog_entries if e.par_id == p1.get_id())

        # Modify p1 and delete p2 after the captured timestamp
        d.modify_paragraph(p1.get_id(), "Updated text")
        d.delete_paragraph(p2.get_id())

        before_all = first_entry.time - timedelta(seconds=10)
        self.assertEqual([], get_base_blocks(d.doc_id, before_all))

        # Timestamp right at first_entry should reflect p1 before later modification
        at_first = first_entry.time.astimezone(timezone.utc)
        historical_blocks = get_base_blocks(d.doc_id, at_first)
        p1_block = next((b for b in historical_blocks if b["id"] == p1.get_id()), None)
        self.assertIsNotNone(p1_block)
        assert p1_block is not None
        self.assertEqual("Initial text", p1_block["md"])
        self.assertEqual(p1.get_hash(), p1_block["t"])

        # Current document state should reflect the modification and deletion
        current_blocks = get_base_blocks(
            d.doc_id, datetime.now(timezone.utc) + timedelta(seconds=5)
        )
        self.assertEqual([p1.get_id()], [b["id"] for b in current_blocks])
        self.assertEqual("Updated text", current_blocks[0]["md"])
