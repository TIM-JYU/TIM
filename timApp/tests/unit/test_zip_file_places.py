"""Tests for the places of the files of documents in a ZIP."""

import unittest

from timApp.item.zip_file_places import (
    beside_document,
    in_local_files,
    own_file_path,
    owner_path,
)


class FilePlacesTest(unittest.TestCase):
    """The path of a file tells its document."""

    def test_files_of_documents(self):
        """A file in local.files has an owner, and the owner gives its place."""
        for path, owner, beside in (
            ("local.files/a/x.png", "a", "x.png"),
            ("sub/b/local.files/a.md/x.png", "sub/b/a.md", "sub/b/x.png"),
            ("local.files/a[en-US]/x.png", "a[en-US]", "x.png"),
        ):
            with self.subTest(path=path):
                self.assertTrue(in_local_files(path))
                self.assertEqual(owner, owner_path(path))
                self.assertEqual(beside, beside_document(path))
                self.assertEqual(path, own_file_path(owner, "x.png"))

    def test_other_paths(self):
        """A path that is not that of a file of a document has no owner."""
        for path, is_in in (
            ("x.png", False),
            ("sub/x.png", False),
            ("mylocal.files/a/x.png", False),
            ("local.files", True),
            ("local.files/x.png", True),
            ("local.files/a/sub/x.png", True),
            ("local.files/local.files/x.png", True),
            ("local.files/a/local.files/b/x.png", True),
        ):
            with self.subTest(path=path):
                self.assertEqual(is_in, in_local_files(path))
                self.assertIsNone(owner_path(path))
                self.assertEqual(path, beside_document(path))
