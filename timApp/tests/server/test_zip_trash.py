"""ZIP import of documents that are in the trash of this TIM."""

import json
import zipfile
from io import BytesIO
from typing import Any
from unittest.mock import patch

from sqlalchemy import select

from timApp.answer.answer import Answer
from timApp.auth.accesstype import AccessType
from timApp.document.docentry import DocEntry
from timApp.document.validationresult import ValidationException
from timApp.item.zip_export import ZIP_METADATA_NAME
from timApp.item.zip_import import ZipImport
from timApp.tests.server.test_zip_attachments import make_zip
from timApp.tests.server.test_zip_global_ids import other_machine_zip
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db, run_sql
from timApp.util.utils import get_current_time


class ZipTrashTest(TimRouteTest):
    """A document in the trash is restored if the import would create it."""

    def import_zip(self, folder_id: int, zip_file: BytesIO, **fields: str) -> dict:
        """Import a ZIP as machine 100.

        :param folder_id: The folder to import into.
        :param zip_file: The ZIP.
        :param fields: Other fields of the form.
        :return: The result of the import.
        """
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            return self.post(
                f"/unzip/{folder_id}", data={"file": (zip_file, "t.zip"), **fields}
            )

    def make_folder(self, name: str) -> tuple[str, int, dict[str, int]]:
        """Make a folder with the documents s/a and s/b; a has an answer, and
        test user 2 may view it.

        :param name: Name of the folder.
        :return: The path and the id of the folder, and the ids of the documents.
        """
        self.login_test1()
        path = self.get_personal_item_path(name)
        folder_id = self.create_folder(path)["id"]
        ids = {}
        for doc_path in ("s/a", "s/b"):
            doc = self.try_create_doc(
                f"{path}/{doc_path}", initial_par=f"old {doc_path}"
            )
            ids[doc_path] = doc.id
        a = DocEntry.find_by_path(f"{path}/s/a")
        assert a is not None
        self.add_answer(a, "t1", "answer here")
        self.test_user_2.grant_access(a, AccessType.view)
        db.session.commit()
        return path, folder_id, ids

    @staticmethod
    def path_of(doc_id: int) -> str:
        """Tell where a document is now.

        :param doc_id: The id of the document.
        :return: Its path.
        """
        db.session.expire_all()
        doc = DocEntry.find_by_id(doc_id)
        assert doc is not None
        return doc.path

    def check_restored_a(self, path: str, doc_id: int, text: str) -> None:
        """Check that a is back as the same document, with the text of the ZIP.

        :param path: Path of the folder.
        :param doc_id: The id that a had.
        :param text: The text that it must have.
        """
        self.assertEqual(f"{path}/s/a", self.path_of(doc_id))
        doc = DocEntry.find_by_id(doc_id)
        assert doc is not None
        pars = [p.get_markdown().strip() for p in doc.document.get_paragraphs()]
        self.assertEqual([text], pars)
        answers = run_sql(select(Answer).filter(Answer.task_id == f"{doc_id}.t1"))
        self.assertEqual(1, len(answers.scalars().all()))
        self.assertTrue(self.test_user_2.has_view_access(doc))

    def test_document_and_folder_are_restored(self) -> None:
        """A document, or all the documents of a folder, come back from the trash
        with their answers and rights. A copy leaves them there."""
        for how in ("document", "folder"):
            with self.subTest(how=how):
                path, folder_id, ids = self.make_folder(f"trash-{how}")
                if how == "document":
                    self.json_delete(f"/documents/{ids['s/a']}")
                else:
                    self.json_delete(f"/folders/{self.folder_at(f'{path}/s').id}")
                files = {"s/a": "new\n", "s/b": "old s/b\n"}
                copy = self.create_folder(f"{path}-copy")["id"]
                result = self.import_zip(
                    copy, other_machine_zip(files, ids), copy="true"
                )
                self.assertEqual([], result["restored_documents"])
                self.assertTrue(self.path_of(ids["s/a"]).startswith("roskis/"))

                result = self.import_zip(folder_id, other_machine_zip(files, ids))
                restored = ["s/a"] if how == "document" else ["s/a", "s/b"]
                self.assertEqual(restored, sorted(result["restored_documents"]))
                self.assertEqual([], result["skipped"])
                self.assertEqual([], result["marked"])
                self.check_restored_a(path, ids["s/a"], "new")
                self.assertEqual(f"{path}/s/b", self.path_of(ids["s/b"]))

    def test_sync_restores_only_what_the_other_side_changed(self) -> None:
        """In a sync, a document deleted here stays deleted if the other machine
        has not changed it since, and is restored if it has."""
        path, folder_id, ids = self.make_folder("trash-sync")
        base_time = get_current_time().isoformat()
        for doc_id in ids.values():
            self.json_delete(f"/documents/{doc_id}")
        archive = other_machine_zip({"s/a": "new\n", "s/b": "old s/b\n"}, ids)
        with zipfile.ZipFile(archive) as zf:
            files: dict[str, Any] = {n: zf.read(n) for n in ("s/a", "s/b")}
            metadata = json.loads(zf.read(ZIP_METADATA_NAME))
        for item in metadata["items"]:
            item["unchanged_since_base"] = item["path"] == "s/b"
        files[ZIP_METADATA_NAME] = json.dumps(metadata)
        result = self.import_zip(folder_id, make_zip(files), base_time=base_time)
        self.assertEqual(["s/a"], result["restored_documents"])
        self.assertEqual(["s/b"], result["not_recreated"])
        self.check_restored_a(path, ids["s/a"], "new")
        self.assertTrue(self.path_of(ids["s/b"]).startswith("roskis/"))

    def test_zip_that_comes_back_restores(self) -> None:
        """A document edited with tim_sync but deleted in TIM is the same document
        after the sync, so that it does not collide with that of another TIM."""
        path, folder_id, ids = self.make_folder("trash-back")
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            archive = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            files = {n: zf.read(n) for n in zf.namelist() if not n.endswith("/")}
        files["s/a"] = files["s/a"].replace(b"old s/a", b"new")
        for doc_id in ids.values():
            self.json_delete(f"/documents/{doc_id}")
        result = self.import_zip(folder_id, make_zip(files), sync_deletions="true")
        self.assertEqual(["s/a"], result["restored_documents"])
        self.assertEqual(["s/b"], result["not_recreated"])
        self.check_restored_a(path, ids["s/a"], "new")
        self.assertTrue(self.path_of(ids["s/b"]).startswith("roskis/"))

    def test_restoring_needs_the_right_to_move(self) -> None:
        """Without manage access, the document stays in the trash and is reported,
        and the others are imported."""
        path, folder_id, ids = self.make_folder("trash-rights")
        folder = self.folder_at(path)
        for item in (folder, self.folder_at(f"{path}/s")):
            self.test_user_2.grant_access(item, AccessType.edit)
        db.session.commit()
        self.json_delete(f"/documents/{ids['s/a']}")
        self.login_test2()
        archive = other_machine_zip(
            {"s/a": "new\n", "s/c": "C\n"}, {**ids, "s/c": 7 * 10**11 + 901}
        )
        result = self.import_zip(folder_id, archive)
        self.assertEqual(["s/a"], [item["path"] for item in result["skipped"]])
        self.assertIn("in the trash", result["skipped"][0]["reason"])
        self.assertEqual(["s/c"], result["created_documents"])
        self.assertTrue(self.path_of(ids["s/a"]).startswith("roskis/"))

    def test_failed_import_leaves_the_document_in_the_trash(self) -> None:
        """If the text cannot be saved, the document stays in the trash whole."""
        _path, folder_id, ids = self.make_folder("trash-fail")
        self.json_delete(f"/documents/{ids['s/a']}")
        with patch.object(
            ZipImport, "merge_until_stable", side_effect=ValidationException("bad")
        ):
            result = self.import_zip(
                folder_id, other_machine_zip({"s/a": "new\n"}, ids)
            )
        self.assertEqual(["s/a"], [item["path"] for item in result["skipped"]])
        self.assertTrue(self.path_of(ids["s/a"]).startswith("roskis/"))
        doc = DocEntry.find_by_id(ids["s/a"])
        assert doc is not None
        self.assertIn("old s/a", doc.document.export_markdown())
