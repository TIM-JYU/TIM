"""Tests for flushing many files to the disk at once."""

import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from timApp.document.docparagraph import write_atomic
from timApp.util import disk_sync
from timApp.util.disk_sync import flushed_together


class DiskSyncTest(unittest.TestCase):
    """The real flushes are counted, but not done."""

    def setUp(self) -> None:
        """Make a folder for the files."""
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.folder = Path(folder.name)

    def write(self, *names: str) -> None:
        """Write files as the blocks of documents are written.

        :param names: Names of the files, which are also their contents.
        """
        for name in names:
            write_atomic(str(self.folder / name), name)

    def test_each_file_is_flushed_by_default(self) -> None:
        with patch.object(disk_sync.os, "fsync") as fsync:
            self.write("a", "b")
        self.assertEqual(2, fsync.call_count)

    def test_files_are_flushed_once_together(self) -> None:
        """A block inside another leaves the flush to the outer one, and after
        the block, each file is flushed again."""
        with (
            patch.object(disk_sync.os, "fsync") as fsync,
            patch.object(disk_sync, "_flush_file_system", return_value=True) as all_,
        ):
            with flushed_together(self.folder):
                self.write("a")
                with flushed_together(self.folder):
                    self.write("b")
                all_.assert_not_called()
            all_.assert_called_once_with(self.folder)
            fsync.assert_not_called()
            self.write("c")
            fsync.assert_called_once()
            with flushed_together(self.folder):
                pass
            all_.assert_called_once()
        self.assertEqual("b", (self.folder / "b").read_text())

    def test_files_are_flushed_after_an_error(self) -> None:
        with patch.object(disk_sync, "_flush_file_system", return_value=True) as all_:
            with self.assertRaises(ValueError), flushed_together(self.folder):
                self.write("a")
                raise ValueError
            all_.assert_called_once()
            with patch.object(disk_sync.os, "fsync") as fsync:
                self.write("b")
            fsync.assert_called_once()

    def test_files_are_flushed_one_by_one_if_not_together(self) -> None:
        """If the system cannot flush all, each file that still exists is
        flushed once."""
        with (
            patch.object(disk_sync.os, "fsync") as fsync,
            patch.object(disk_sync, "_flush_file_system", return_value=False),
            flushed_together(self.folder),
        ):
            self.write("a", "a", "b", "removed")
            (self.folder / "removed").unlink()
            fsync.assert_not_called()
        self.assertEqual(2, fsync.call_count)

    def test_file_system_is_flushed(self) -> None:
        """The real call works where the system has it, as in the containers."""
        self.assertIsInstance(disk_sync._flush_file_system(self.folder), bool)
        with patch.object(disk_sync.ctypes, "CDLL", side_effect=OSError):
            self.assertFalse(disk_sync._flush_file_system(self.folder))
