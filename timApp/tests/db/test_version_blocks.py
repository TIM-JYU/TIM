"""Unit tests for version_blocks base block reconstruction."""

from datetime import datetime, timedelta, timezone

from timApp.document.version_blocks import get_base_blocks, is_unchanged_since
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

    def test_base_version_below_newer_changes(self):
        """The base version is found also when there are many changes after it,
        and when the files of the versions next to it have been deleted."""
        d = self.create_doc().document
        par = d.add_paragraph("Text 0")
        for i in range(1, 6):
            d.modify_paragraph(par.get_id(), f"Text {i}")
        # The newest change is first.
        entries = d.get_changelog().entries[:6]
        for i, entry in enumerate(reversed(entries)):
            blocks = get_base_blocks(d.doc_id, entry.time)
            self.assertEqual([f"Text {i}"], [b["md"] for b in blocks])
            self.assertEqual(i == 5, is_unchanged_since(d.doc_id, entry.time))
            just_before = entry.time - timedelta(microseconds=1)
            self.assertEqual(
                [f"Text {i - 1}"] if i else [],
                [b["md"] for b in get_base_blocks(d.doc_id, just_before)],
            )
        self.assertFalse(
            is_unchanged_since(d.doc_id, entries[-1].time - timedelta(seconds=10))
        )

        major, minor = entries[2].version
        (d.get_doc_dir() / str(major) / str(minor)).unlink()
        blocks = get_base_blocks(d.doc_id, entries[2].time)
        self.assertEqual(["Text 2"], [b["md"] for b in blocks])

    def test_changelog_is_read_only_down_to_base(self):
        """The part of the changelog that is older than the base is not read."""
        d = self.create_doc().document
        par = d.add_paragraph("Old text")
        d.modify_paragraph(par.get_id(), "Base text")
        base_time = d.get_changelog().entries[0].time
        d.modify_paragraph(par.get_id(), "New text")
        log = d.getlogfilename()
        lines = log.read_text(encoding="utf-8").splitlines()
        lines[2:] = ["this line cannot be read"]
        log.write_text("\n".join(lines) + "\n", encoding="utf-8")

        blocks = get_base_blocks(d.doc_id, base_time)
        self.assertEqual(["Base text"], [b["md"] for b in blocks])
        self.assertFalse(is_unchanged_since(d.doc_id, base_time))
        self.assertTrue(is_unchanged_since(d.doc_id, datetime.now(timezone.utc)))
