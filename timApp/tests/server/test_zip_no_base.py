"""Imports of files without metadata: the common version is not known."""

import zipfile
from datetime import timedelta
from io import BytesIO
from typing import Any

from timApp.document.docentry import DocEntry
from timApp.document.document import Document
from timApp.item.zip_no_base import read_block_history, was_here
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.util.utils import get_current_time


class ZipNoBaseTest(TimRouteTest):
    def make(self, name: str) -> tuple[str, Document, str]:
        """Make a folder with a document doc of one block, "original".

        :param name: Name of the folder.
        :return: Path of the folder, the document and the id of the block.
        """
        self.login_test1()
        folder = self.get_personal_item_path(name)
        doc = self.try_create_doc(f"{folder}/doc")
        par = doc.document.add_paragraph("original")
        return folder, doc.document, par.get_id()

    def send(
        self, folder: str, par_id: str, text: str, days: int, attrs: str = ""
    ) -> dict[str, Any]:
        """Import the document of make as a file without metadata.

        :param folder: Path of the folder.
        :param par_id: Id of the block.
        :param text: Text of the block.
        :param days: How much newer than now the file is.
        :param attrs: Attributes of the block as in the text of a document.
        :return: The result of the import.
        """
        buf = BytesIO()
        time = (get_current_time() + timedelta(days=days)).timetuple()[:6]
        with zipfile.ZipFile(buf, "w") as zf:
            zf.writestr(
                zipfile.ZipInfo("doc", time), f'#- {{{attrs} id="{par_id}"}}\n{text}\n'
            )
        return self.post(
            f"/unzip/{self.folder_at(folder).id}",
            data={"file": (BytesIO(buf.getvalue()), "x.zip")},
        )

    @staticmethod
    def texts(folder: str) -> list[str]:
        """Read the blocks of the document of make.

        :param folder: Path of the folder.
        :return: The texts of the blocks.
        """
        doc = Document(DocEntry.try_find_by_path(f"{folder}/doc").id)
        return [p.get_markdown() for p in doc.get_paragraphs()]

    def test_changed_only_in_the_file(self):
        """The block has not been changed here since it came, so the text of a file
        saved after that is newer."""
        folder, _document, par_id = self.make("no-base-file")
        result = self.send(folder, par_id, "changed in the file", 1)
        self.assertEqual([], result["marked"])
        self.assertEqual(["changed in the file"], self.texts(folder))

    def test_changed_only_here(self):
        """The file has an old text of the block, whatever the time of the file."""
        for days in (-1, 1):
            with self.subTest(days=days):
                folder, document, par_id = self.make(f"no-base-here{days}")
                document.modify_paragraph(par_id, "changed here")
                document.modify_paragraph(par_id, "changed again")
                for old in ("original", "changed here"):
                    result = self.send(folder, par_id, old, days)
                    self.assertEqual([], result["marked"])
                    self.assertEqual(["changed again"], self.texts(folder))

    def test_changed_on_both_sides(self):
        """Neither text is lost, and a second import adds no second note."""
        for days in (-1, 1):
            with self.subTest(days=days):
                folder, document, par_id = self.make(f"no-base-both{days}")
                document.modify_paragraph(par_id, "changed here")
                result = self.send(folder, par_id, "changed in the file", days)
                self.assertEqual(["doc"], result["marked"])
                self.assertEqual(1, result["summary"]["doc"]["conflicts"])
                self.assertEqual([], result["partial"])
                texts = self.texts(folder)
                self.assertEqual(1, len(texts))
                self.assertIn("\nchanged here\n", texts[0])
                self.assertIn("\nchanged in the file\n", texts[0])
                self.send(folder, par_id, "changed in the file", days)
                self.assertEqual(texts, self.texts(folder))

    def test_file_older_than_the_block(self):
        """The file was saved before the block came here, so it is not known
        whether its text is older or a change of the other side."""
        folder, _document, par_id = self.make("no-base-older")
        result = self.send(folder, par_id, "some other text", -1)
        self.assertEqual(["doc"], result["marked"])
        text = "\n".join(self.texts(folder))
        self.assertIn("original", text)
        self.assertIn("some other text", text)

    def test_different_attributes(self):
        """If the attributes differ too, a note after the block tells the other
        version, and a second import adds no second note."""
        folder, document, par_id = self.make("no-base-attrs")
        document.modify_paragraph(par_id, "changed here", {"a": "1"})
        for _i in range(2):
            result = self.send(folder, par_id, "in the file", 1, 'a="2"')
            self.assertEqual(["doc"], result["marked"])
            texts = self.texts(folder)
            self.assertEqual(2, len(texts))
            self.assertEqual("changed here", texts[0])
            self.assertIn("in the file", texts[1])

    def test_history_compares_attributes_in_any_order(self):
        """The hash of a block depends on the order of its attributes."""
        _folder, document, par_id = self.make("no-base-order")
        document.modify_paragraph(par_id, "x", {"a": "1", "b": "2"})
        document.modify_paragraph(par_id, "y", {"a": "1", "b": "2"})
        history = read_block_history(document, [par_id])[par_id]
        self.assertIsNotNone(history.arrived)
        for attrs, known in (({"b": "2", "a": "1"}, True), ({"b": "3"}, False)):
            block = {"id": par_id, "md": "x", "attrs": attrs}
            self.assertEqual(known, was_here(document, block, history.versions))
