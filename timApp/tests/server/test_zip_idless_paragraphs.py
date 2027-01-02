"""Paragraphs without ids in an imported ZIP, as in a ZIP made by hand."""

from timApp.document.docentry import DocEntry
from timApp.item.zip_import import MISSING_PAR_ATTR
from timApp.tests.server.test_zip_attachments import make_zip
from timApp.tests.server.timroutetest import TimRouteTest


class IdlessParagraphTest(TimRouteTest):
    """A paragraph without an id that is the same as one here keeps its id."""

    def import_text(self, folder_id: int, text: str) -> None:
        """Import a ZIP with the document d and no metadata.

        :param folder_id: The folder to import into.
        :param text: The text of d.
        """
        self.post(
            f"/unzip/{folder_id}", data={"file": (make_zip({"d": text}), "t.zip")}
        )

    @staticmethod
    def paragraphs(path: str) -> list[tuple[str, str, bool]]:
        """Return the paragraphs of a document.

        :param path: TIM path of the document.
        :return: The id, the text and whether it is a missing-paragraph note,
            of each paragraph.
        """
        doc = DocEntry.find_by_path(path)
        assert doc is not None
        doc.document.clear_mem_cache()
        return [
            (
                p.get_id(),
                p.get_markdown().strip(),
                p.get_attr(MISSING_PAR_ATTR) is not None,
            )
            for p in doc.document.get_paragraphs()
        ]

    def test_same_text_keeps_the_paragraph(self):
        """The same text again changes nothing, also with equal paragraphs."""
        self.login_test1()
        path = self.get_personal_item_path("zip-idless-same")
        root = self.create_folder(path)
        text = "#-\nA\n\n#-\nX\n\n#-\nX\n"
        self.import_text(root["id"], text)
        before = self.paragraphs(f"{path}/d")
        self.assertEqual(["A", "X", "X"], [md for _, md, _ in before])
        self.import_text(root["id"], text)
        self.assertEqual(before, self.paragraphs(f"{path}/d"))

    def test_changed_text_is_a_new_paragraph(self):
        """A changed paragraph is new, and the old one is kept and marked;
        the unchanged ones keep their ids."""
        self.login_test1()
        path = self.get_personal_item_path("zip-idless-changed")
        root = self.create_folder(path)
        self.import_text(root["id"], "#-\nA\n\n#-\nB\n")
        (a_id, _, _), (b_id, _, _) = self.paragraphs(f"{path}/d")
        self.import_text(root["id"], "#-\nA\n\n#-\nB2\n")
        after = self.paragraphs(f"{path}/d")
        self.assertEqual((a_id, "A", False), after[0])
        self.assertIn("B2", [md for _, md, _ in after])
        self.assertIn((b_id, "B", False), after)
        self.assertTrue(any(note for _, _, note in after))
