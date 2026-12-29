"""Local files edited while tim_sync waits for TIM are kept, and so are the
changes of TIM."""

import contextlib
import io
import tempfile
from pathlib import Path
from typing import Any, Callable
from unittest.mock import patch

from timApp.document.docentry import DocEntry
from timApp.document.document import Document
from timApp.item import tim_sync, zip_import
from timApp.tests.server import test_zip_push
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db


class EditDuringSyncTest(TimRouteTest):
    """One sync with an edit in the middle, and another sync after it."""

    def setUp(self) -> None:
        """Makes a folder in TIM and a local one, and serves TIM over HTTP."""
        super().setUp()
        self.login_test1()
        name = self._testMethodName
        self.folder = self.get_personal_item_path(name)
        self.create_folder(self.folder)
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": name,
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]
        server, thread, self.remote = test_zip_push.ZipPushTest.start_remote(
            self.folder, key
        )
        self.addCleanup(server.server_close)
        self.addCleanup(thread.join)
        self.addCleanup(server.shutdown)
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.file = self.root / "a"

    def text_in_tim(self) -> str:
        """Read the document of TIM.

        :return: The text.
        """
        db.session.expire_all()
        doc = DocEntry.find_by_path(f"{self.folder}/a")
        assert doc is not None
        # A new object, as the test may have the old one with its old version.
        return Document(doc.id).export_markdown()

    def edit_local(self, old: str, new: str) -> None:
        """Change the local file.

        :param old: A text in it.
        :param new: What replaces it.
        """
        text = self.file.read_text(encoding="utf-8")
        self.assertIn(old, text)
        self.file.write_text(text.replace(old, new), encoding="utf-8")

    def pull(self) -> None:
        """Make the local folder from TIM."""
        with contextlib.redirect_stdout(io.StringIO()):
            tim_sync.do_pull(self.root, self.remote, self.remote["key"], "test")

    def sync(
        self, during: Callable[[], None] = lambda: None, fast: bool = False
    ) -> str:
        """Synchronize.

        :param during: Called after TIM has answered, before the local folder
            is updated.
        :param fast: Whether to leave the files out.
        :return: What the script printed.
        """
        post = tim_sync.post_multipart

        def post_and_edit(url: str, endpoint: str, *args: Any, **kwargs: Any) -> Any:
            """Send a request, and edit after that of the sync.

            :param url: Passed on.
            :param endpoint: Passed on.
            :param args: Passed on.
            :param kwargs: Passed on.
            :return: The answer.
            """
            answer = post(url, endpoint, *args, **kwargs)
            if endpoint.endswith("/sync"):
                during()
            return answer

        with (
            patch.object(tim_sync, "post_multipart", post_and_edit),
            contextlib.redirect_stdout(io.StringIO()) as out,
        ):
            tim_sync.do_sync(
                self.root, self.remote, self.remote["key"], "test", fast=fast
            )
        return out.getvalue()

    def check_both(self, words: tuple[str, ...]) -> None:
        """Synchronize again, and check that both sides have the same text with
        each word once and without conflicts.

        :param words: The words.
        """
        out = self.sync()
        self.assertNotIn("Edited during", out)
        for text in (self.text_in_tim(), self.file.read_text(encoding="utf-8")):
            self.assertEqual({w: 1 for w in words}, {w: text.count(w) for w in words})
            self.assertNotIn("CONFLICT", text)
            self.assertNotIn("TODO", text)
        self.assertFalse((self.root / tim_sync.REMOTE_COPY_DIR).exists())

    def check_changes_of_both_sides(self, fast: bool) -> None:
        """Edit locally before the sync and during it, and in TIM before it;
        all are in both after the next sync.

        :param fast: Whether the first sync leaves the files out.
        """
        self.create_doc(f"{self.folder}/a", initial_par=["alku1", "alku2", "alku3"])
        self.pull()
        self.edit_local("alku1", "before")
        doc = DocEntry.find_by_path(f"{self.folder}/a")
        assert doc is not None
        par = doc.document.get_paragraphs()[1]
        doc.document.modify_paragraph(par.get_id(), "intim")
        doc.update_last_modified()
        db.session.commit()
        out = self.sync(lambda: self.edit_local("alku3", "during"), fast)
        self.assertIn("Edited during the sync", out)
        self.assertIn("during", self.file.read_text(encoding="utf-8"))
        self.assertIn("intim", self.text_in_tim())
        self.check_both(("before", "intim", "during"))

    def test_changes_of_both_sides_survive(self) -> None:
        """No change is lost in a normal sync."""
        self.check_changes_of_both_sides(False)

    def test_changes_of_both_sides_survive_fast(self) -> None:
        """No change is lost in a sync with --fast."""
        self.check_changes_of_both_sides(True)

    def test_same_block_edited_before_and_during(self) -> None:
        """Going on with the same block is no conflict, when only the user has
        changed the document."""
        self.create_doc(f"{self.folder}/a", initial_par=["alku1", "alku2"])
        self.pull()
        self.edit_local("alku1", "before")
        self.sync(lambda: self.edit_local("before", "before during"))
        self.check_both(("before during", "alku2"))

    def test_new_block_goes_on(self) -> None:
        """A new block that is edited during the sync is not doubled, also in a
        new document."""
        for new in (False, True):
            with self.subTest(new=new):
                if new:
                    self.file.write_text("alku\n", encoding="utf-8")
                else:
                    self.create_doc(f"{self.folder}/a", initial_par="alku")
                    self.pull()
                text = self.file.read_text(encoding="utf-8")
                self.file.write_text(f"{text}\n#-\nbefore\n", encoding="utf-8")
                self.sync(lambda: self.edit_local("before", "before during"))
                self.check_both(("alku", "before during"))
                self.assertEqual(1, self.text_in_tim().count("before"))
                self.file.unlink()
                self.sync()

    def test_file_deleted_in_tim_but_edited_during_the_sync(self) -> None:
        """The edited file is not moved away, and the next sync tells of it."""
        self.create_doc(f"{self.folder}/a", initial_par="alku")
        self.create_doc(f"{self.folder}/b", initial_par="other")
        self.pull()
        doc = DocEntry.find_by_path(f"{self.folder}/a")
        assert doc is not None
        self.json_delete(f"/documents/{doc.id}")
        out = self.sync(lambda: self.edit_local("alku", "during"))
        self.assertIn("Edited during the sync", out)
        self.assertIn("during", self.file.read_text(encoding="utf-8"))
        self.sync()
        self.assertIn("during", self.file.read_text(encoding="utf-8"))
        self.assertIn("during", self.text_in_tim())

    def test_pull_takes_the_deletions_of_tim(self) -> None:
        """A pull alone moves the files of the documents deleted in TIM away, so
        that the next sync does not create them again; an edited one is kept."""
        for name in ("a", "edited", "stays"):
            self.create_doc(f"{self.folder}/{name}", initial_par="alku")
        self.pull()
        for name in ("a", "edited"):
            doc = DocEntry.find_by_path(f"{self.folder}/{name}")
            assert doc is not None
            self.json_delete(f"/documents/{doc.id}")
        edited = self.root / "edited"
        edited.write_text(
            edited.read_text(encoding="utf-8") + "\n#-\nmine\n", encoding="utf-8"
        )
        with contextlib.redirect_stdout(io.StringIO()) as out:
            tim_sync.do_pull(
                self.root, self.remote, self.remote["key"], "test", only_pull=True
            )
        self.assertIn("Moved files that are not in TIM", out.getvalue())
        self.assertIn("Deleted in TIM, but edited here", out.getvalue())
        self.assertFalse(self.file.exists())
        self.assertEqual(1, len(list(self.root.glob(".tim-local/*/a"))))
        self.assertTrue(edited.is_file() and (self.root / "stays").is_file())
        self.sync()
        db.session.expire_all()
        self.assertIsNone(DocEntry.find_by_path(f"{self.folder}/a"))
        self.assertIsNotNone(DocEntry.find_by_path(f"{self.folder}/edited"))
        self.assertIn("mine", edited.read_text(encoding="utf-8"))

    def test_document_locked_by_another_import(self) -> None:
        """A document that another import writes is skipped after a wait, and the
        next sync imports it."""
        self.create_doc(f"{self.folder}/a", initial_par="alku")
        self.pull()
        self.edit_local("alku", "before")
        doc = DocEntry.find_by_path(f"{self.folder}/a")
        assert doc is not None
        with (
            patch.object(zip_import, "LOCK_TIMEOUT", 0.1),
            doc.document.get_lock(),
        ):
            self.assertIn("1 skipped", self.sync())
        self.assertNotIn("before", self.text_in_tim())
        self.check_both(("before",))

    def test_save_in_tim_during_the_merge(self) -> None:
        """A save after the text was read is merged too, not overwritten."""
        self.create_doc(f"{self.folder}/a", initial_par="alku")
        self.pull()
        self.edit_local("alku", "before")
        prepare = zip_import.ZipImport.prepare

        def prepare_and_save(*args: Any) -> Any:
            """Read the texts, and save another change after that.

            :param args: Passed on.
            :return: What the merge needs.
            """
            prepared = prepare(*args)
            Document(prepared.doc.id).add_paragraph("intim")
            return prepared

        with patch.object(zip_import.ZipImport, "prepare", prepare_and_save):
            self.sync()
        self.check_both(("before", "intim"))
