"""Tests for adopting the ids of another TIM in a ZIP import (step 8g)."""

from io import BytesIO
from unittest.mock import patch

from timApp.answer.answer import Answer
from timApp.auth.accesstype import AccessType
from timApp.document.docentry import DocEntry
from timApp.document.exceptions import ValidationException
from timApp.document.document import Document
from timApp.item.block import Block, BlockType
from timApp.note.usernote import UserNote
from timApp.readmark.readparagraph import ReadParagraph
from timApp.tests.server.test_zip_global_ids import OTHER_MACHINE_ID, other_machine_zip
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.dbaccess import get_files_path
from timApp.timdb.sqa import db, run_sql
from timApp.upload.uploadedfile import PluginUploadInfo, UploadedFile
from timApp.velp.velp_models import VelpGroup, VelpGroupsInDocument
from sqlalchemy import select


class ZipAdoptTest(TimRouteTest):
    """A document here at the path of a ZIP document with another id."""

    def try_import(
        self,
        folder_id: int,
        zip_file: BytesIO,
        adopt: bool,
        machine: int = 100,
        **kwargs,
    ) -> dict:
        """Import a ZIP of machine 7 with the ZIP upload form.

        :param folder_id: The folder to import into.
        :param zip_file: The ZIP.
        :param adopt: Whether to use the ids of the other TIM.
        :param machine: The machine id of this TIM.
        :param kwargs: Passed to post, such as expect_status.
        :return: The result of the import.
        """
        with self.temp_config({"TIM_MACHINE_ID": machine}):
            return self.post(
                f"/unzip/{folder_id}",
                data={"file": (zip_file, "t.zip"), "adopt": str(adopt).lower()},
                **kwargs,
            )

    def make_course(self, name: str) -> tuple[dict, int, int]:
        """Make a folder with document a, which has an answer, a read mark and a
        right, and document b, which refers to a.

        :param name: Name of the folder in the personal folder.
        :return: The folder, the id of a and the id of b.
        """
        path = self.get_personal_item_path(name)
        root = self.create_folder(path)
        a = self.try_create_doc(f"{path}/a", initial_par="Here")
        a_id = a.id
        b = self.try_create_doc(
            f"{path}/b",
            initial_par=f"[A](/view/{a_id}) and the field {a_id}.t1",
        )
        b_id = b.id
        par = a.document.get_paragraphs()[0]
        self.mark_as_read(a, par.get_id())
        self.add_answer(a, "t1", "answer here")
        self.test_user_2.grant_access(a, AccessType.view)
        db.session.commit()
        return root, a_id, b_id

    @staticmethod
    def failed_references(result: dict) -> list[dict]:
        """List the documents whose references to the old ids were not changed.

        :param result: The result of the import.
        :return: Their items in partial, without those of an older ZIP.
        """
        return [p for p in result["partial"] if "old ids" in p["reason"]]

    def test_adopted_document_keeps_what_refers_to_it(self):
        """The document gets the id of the ZIP with its answers, read marks,
        rights and files, and the other documents refer to the new id."""
        self.login_test1()
        root, a_id, b_id = self.make_course("zip-adopt")
        new_id = OTHER_MACHINE_ID + 81
        old_pars = get_files_path() / "pars" / str(a_id)
        self.assertTrue(old_pars.exists())
        result = self.try_import(
            root["id"], other_machine_zip({"a": "Here\n"}, {"a": new_id}), adopt=True
        )
        self.assertEqual(["a"], result["adopted_documents"])
        a = DocEntry.find_by_path(self.get_personal_item_path("zip-adopt/a"))
        assert a is not None
        self.assertEqual(new_id, a.id)
        self.assertIsNone(db.session.get(Block, a_id))
        self.assertIn("Here", a.document.export_markdown())
        answers = (
            run_sql(select(Answer).filter(Answer.task_id == f"{new_id}.t1"))
            .scalars()
            .all()
        )
        self.assertEqual(1, len(answers))
        reads = (
            run_sql(select(ReadParagraph).filter(ReadParagraph.doc_id == new_id))
            .scalars()
            .all()
        )
        self.assertEqual(1, len(reads))
        self.assertTrue(self.test_user_2.has_view_access(a))
        self.assertFalse(old_pars.exists())
        self.assertTrue((get_files_path() / "pars" / str(new_id)).exists())
        b = DocEntry.find_by_id(b_id)
        assert b is not None
        text = b.document.export_markdown()
        self.assertIn(f"/view/{new_id})", text)
        self.assertIn(f"{new_id}.t1", text)
        self.assertNotIn(f"/view/{a_id})", text)
        self.get(f"/view/{a.path}")

    def test_everything_that_has_the_id_follows(self):
        """The files of answers, a translation, comments and the preferences of
        users get the new id too."""
        self.login_test1()
        root, a_id, b_id = self.make_course("zip-adopt-all")
        a, b = DocEntry.find_by_id(a_id), DocEntry.find_by_id(b_id)
        assert a is not None and b is not None
        upload = UploadedFile.save_new(
            "f.txt",
            BlockType.Upload,
            file_data=b"my file",
            upload_info=PluginUploadInfo("t2", a, self.test_user_1),
        )
        upload_id = upload.id
        old_url = f"/uploads/{upload.block.description}"
        upload.block.set_owner(self.test_user_1.get_personal_group())
        answer = self.add_answer(a, "t2", {"uploadedFiles": [{"path": old_url}]})
        db.session.commit()
        answer_id = answer.id
        tr = self.create_translation(b, "B en", "en")
        assert tr is not None
        tr.document.add_text(f"[A](/view/{a_id})")
        tr_id = tr.id
        note = UserNote(
            usergroup=self.test_user_1.get_personal_group(),
            doc_id=b_id,
            par_id=b.document.get_paragraphs()[0].get_id(),
            par_hash="x",
            content=f"See /view/{a_id} and {a_id}.5 kg",
            access="everyone",
            tags="",
            html=f'<a href="/view/{a_id}">A</a>',
        )
        db.session.add(note)
        prefs = self.test_user_1.get_prefs()
        prefs.style_doc_ids = [a_id, b_id]
        prefs.last_answer_fetch = {f"{a_id}.t1": "x"}
        self.test_user_1.set_prefs(prefs)
        db.session.commit()
        note_id = note.id
        new_id = OTHER_MACHINE_ID + 91
        result = self.try_import(
            root["id"], other_machine_zip({"a": "Here\n"}, {"a": new_id}), adopt=True
        )
        self.assertEqual([], self.failed_references(result))
        moved = UploadedFile.find_by_id(upload_id)
        assert moved is not None
        self.assertEqual(b"my file", moved.data)
        new_url = old_url.replace(f"/{a_id}/", f"/{new_id}/")
        self.assertEqual("my file", self.get(new_url))
        saved = db.session.get(Answer, answer_id)
        assert saved is not None
        self.assertIn(new_url, saved.content)
        self.assertIn(f"/view/{new_id})", Document(tr_id).export_markdown())
        note = db.session.get(UserNote, note_id)
        assert note is not None
        self.assertEqual(f"See /view/{new_id} and {a_id}.5 kg", note.content)
        self.assertEqual(f'<a href="/view/{new_id}">A</a>', note.html)
        prefs = self.test_user_1.get_prefs()
        self.assertEqual([new_id, b_id], prefs.style_doc_ids)
        self.assertEqual({f"{new_id}.t1": "x"}, prefs.last_answer_fetch)

    def test_failed_reference_is_reported(self):
        """A document whose text cannot be saved is reported, and the import goes on."""
        self.login_test1()
        root, a_id, _ = self.make_course("zip-adopt-fail")
        update = Document.update

        def failing(document: Document, text: str, *args, **kwargs):
            """Fail for the document that refers to a.

            :param document: The document.
            :param text: Its new text.
            :param args: Passed to update.
            :param kwargs: Passed to update.
            :return: The result of update.
            """
            if "the field" in text:
                raise ValidationException("broken")
            return update(document, text, *args, **kwargs)

        with patch.object(Document, "update", failing):
            result = self.try_import(
                root["id"],
                other_machine_zip({"a": "Here\n"}, {"a": OTHER_MACHINE_ID + 92}),
                adopt=True,
            )
        self.assertEqual(["a"], result["adopted_documents"])
        self.assertEqual(["a"], result["imported"])
        failed = self.failed_references(result)
        self.assertEqual(["b"], [item["path"] for item in failed])
        self.assertIn("broken", failed[0]["reason"])

    def test_without_adopt_the_advice_tells_the_option(self):
        """Without the option, the import stops and tells about it."""
        self.login_test1()
        root, a_id, _ = self.make_course("zip-adopt-advice")
        error = self.try_import(
            root["id"],
            other_machine_zip({"a": "Here\n"}, {"a": OTHER_MACHINE_ID + 82}),
            adopt=False,
            expect_status=400,
        )["error"]
        self.assertIn("Match the same paths by id", error)
        a = DocEntry.find_by_path(self.get_personal_item_path("zip-adopt-advice/a"))
        assert a is not None
        self.assertEqual(a_id, a.id)

    def test_official_tim_keeps_its_ids(self):
        """An official TIM refuses to adopt, and advises to pull from it."""
        self.login_test1()
        root, a_id, _ = self.make_course("zip-adopt-official")
        error = self.try_import(
            root["id"],
            other_machine_zip({"a": "Here\n"}, {"a": OTHER_MACHINE_ID + 83}),
            adopt=True,
            machine=0,
            expect_status=400,
        )["error"]
        self.assertIn("This machine is an official TIM", error)
        without = self.try_import(
            root["id"],
            other_machine_zip({"a": "Here\n"}, {"a": OTHER_MACHINE_ID + 83}),
            adopt=False,
            machine=0,
            expect_status=400,
        )["error"]
        self.assertIn("pull the folder from this machine", without)
        self.assertIsNotNone(db.session.get(Block, a_id))

    def test_id_used_here_is_not_adopted(self):
        """An id of the ZIP that another document has here stops the import."""
        self.login_test1()
        root, a_id, _ = self.make_course("zip-adopt-used")
        other = self.try_create_doc(self.get_personal_item_path("zip-adopt-other"))
        error = self.try_import(
            root["id"],
            other_machine_zip({"a": "Here\n"}, {"a": other.id}),
            adopt=True,
            expect_status=400,
        )["error"]
        self.assertIn("cannot get the ids of the other machine", error)
        self.assertIn(other.path, error)
        self.assertIsNotNone(db.session.get(Block, a_id))

    def test_velp_group_moves_with_its_document(self):
        """A velp group is a document that other tables refer to through
        velpgroup: those rows move too."""
        self.login_test1()
        root, a_id, _ = self.make_course("zip-adopt-velp")
        g = self.json_post(
            f"/{a_id}/create_velp_group", {"name": "g", "target_type": 1}
        )
        group_id = g["id"]
        group = DocEntry.find_by_id(group_id)
        assert group is not None
        zip_path = group.path.removeprefix(
            self.get_personal_item_path("zip-adopt-velp") + "/"
        )
        new_id = OTHER_MACHINE_ID + 84
        text = group.document.export_markdown()
        self.try_import(
            root["id"], other_machine_zip({zip_path: text}, {zip_path: new_id}), True
        )
        self.assertIsNone(db.session.get(VelpGroup, group_id))
        self.assertIsNotNone(db.session.get(VelpGroup, new_id))
        in_doc = (
            run_sql(
                select(VelpGroupsInDocument).filter(
                    VelpGroupsInDocument.velp_group_id == new_id
                )
            )
            .scalars()
            .all()
        )
        self.assertTrue(in_doc)

    def test_sync_refuses_the_option(self):
        """The option works in a pull and in a push, not in a sync."""
        self.login_test1()
        root = self.create_folder(self.get_personal_item_path("zip-adopt-sync"))
        data = {
            "url": "https://other.example",
            "folder": "elsewhere",
            "username": "someone",
            "key": "key",
            "pin": "1234",
            "adopt": True,
        }
        result = self.json_post(
            f"/manage/zip-push/{root['id']}/sync", data, expect_status=400
        )
        self.assertIn("not in a sync", result["error"])

    def test_push_with_the_option_adopts_on_the_receiving_machine(self):
        """A push from another machine, with the option, gives the documents
        of the receiving machine its ids; without it, the advice does not
        offer the copy option of the upload form."""
        self.login_test1()
        root, a_id, _ = self.make_course("zip-adopt-push")
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "push",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        new_id = OTHER_MACHINE_ID + 85

        def push(adopt: bool, status: int = 200) -> dict:
            """Push the ZIP of machine 7 into the folder through the API.

            :param adopt: Whether to send the option.
            :param status: The expected HTTP status.
            :return: The result.
            """
            with self.temp_config({"TIM_MACHINE_ID": 100}):
                return self.post(
                    "/api/zip-transfer/push",
                    data={
                        "username": "testuser1",
                        "key": created["key"],
                        "pin": "test",
                        "folder": self.get_personal_item_path("zip-adopt-push"),
                        "adopt": str(adopt).lower(),
                        "file": (
                            other_machine_zip({"a": "Here\n"}, {"a": new_id}),
                            "t.zip",
                        ),
                    },
                    expect_status=status,
                )

        error = push(False, 400)["error"]
        self.assertNotIn("Import as a copy", error)
        self.assertIsNotNone(db.session.get(Block, a_id))
        self.assertEqual(["a"], push(True)["adopted_documents"])
        self.assertIsNone(db.session.get(Block, a_id))
        self.assertIsNotNone(db.session.get(Block, new_id))

    def test_translations_keep_and_adopt_their_ids(self):
        """A new translation keeps the id of the ZIP, and one here gets it
        with the option, as documents do. The original gets the language of
        the ZIP."""
        self.login_test1()
        root, a_id, _ = self.make_course("zip-adopt-tr")
        a = DocEntry.find_by_id(a_id)
        assert a is not None
        tr = self.create_translation(a, "A en", "en")
        assert tr is not None
        tr_id = tr.id
        new_a, new_tr, new_sv = (OTHER_MACHINE_ID + n for n in (86, 87, 88))
        result = self.try_import(
            root["id"],
            other_machine_zip(
                {"a": "Here\n", "a[en]": "Here in English\n", "a[sv]": "Här\n"},
                {"a": new_a, "a[en]": new_tr, "a[sv]": new_sv},
                langs={"a": "fi"},
            ),
            adopt=True,
        )
        self.assertEqual(["a", "a[en]"], sorted(result["adopted_documents"]))
        self.assertIsNone(db.session.get(Block, tr_id))
        self.assertIsNotNone(db.session.get(Block, new_tr))
        self.assertIsNotNone(db.session.get(Block, new_sv))
        a = DocEntry.find_by_id(new_a)
        assert a is not None
        self.assertEqual({new_a, new_tr, new_sv}, {t.doc_id for t in a.trs} | {new_a})
        self.assertEqual("fi", a.lang_id)
