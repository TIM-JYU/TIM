import hashlib
import json
import struct
import zipfile
from datetime import datetime, timedelta, timezone
from io import BytesIO

from sqlalchemy import event

from timApp.item.deleting import TRASH_FOLDER_PATH
from timApp.auth.accesstype import AccessType
from timApp.document.docentry import DocEntry
from timApp.folder.folder import Folder
from timApp.item.block import BlockType
from timApp.item.zip_export import ZIP_METADATA_NAME
from timApp.item.zip_import import MISSING_PAR_ATTR
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.user.user import User
from timApp.user.userutils import grant_access, get_or_create_default_right_document
from timApp.util.utils import get_current_time, local_timezone


def require_folder_by_id(folder_id: int) -> Folder:
    """Return a folder by ID or fail if it does not exist."""
    folder = Folder.get_by_id(folder_id)
    assert folder is not None, f"Folder not found: {folder_id}"
    return folder


class FolderTest(TimRouteTest):
    def test_folder_manage(self):
        self.login_test3()
        f = self.create_folder(self.get_personal_item_path("test_manage"))
        self.get(f'/manage/{f["path"]}')
        self.login_test2()
        self.get(f'/manage/{f["path"]}', expect_status=403)
        self.test_user_2.grant_access(require_folder_by_id(f["id"]), AccessType.manage)
        db.session.commit()
        self.get(f'/manage/{f["path"]}')

    def test_folder_delete(self):
        self.login_test1()
        to_delete = self.get_personal_item_path("delete/this")
        f = self.create_folder(to_delete)
        f2 = Folder.find_by_path(self.get_personal_item_path("delete"))
        assert f is not None and f2 is not None

        self.delete(f"/folders/{f2.id}")
        self.get(f"/folders/{f2.id}", expect_status=404)
        User.get_anon().grant_access(require_folder_by_id(f["id"]), AccessType.view)
        db.session.commit()
        self.delete(f'/folders/{f["id"]}', expect_content=self.ok_resp)
        doc_path = self.get_personal_item_path("delete/somedoc")
        self.try_create_doc(doc_path)
        self.delete(
            f"/folders/{f2.id}",
            expect_status=400,
            expect_content="Folder is already deleted.",
        )
        self.get(f"/folders/{f2.id}", expect_status=404)
        d2 = DocEntry.find_by_path(doc_path)
        d2.name = "asd"
        db.session.commit()
        f2 = Folder.find_by_path(self.get_personal_item_path("delete"))
        assert f2 is not None
        self.delete(f"/folders/{f2.id}", expect_content=self.ok_resp)

    def test_intermediate_folders(self):
        self.login_test1()
        fname = self.get_personal_item_path("a/b/c/d")
        self.create_folder(fname)

    def test_route_names_not_allowed_at_top_level(self):
        self.login_test1()
        self.make_admin(self.test_user_1)
        for name in ("view", "manage", "teacher"):
            self.create_folder(
                name,
                expect_status=400,
                expect_content={
                    "error": f"The top-level folder cannot be named {name}, "
                    "because it is a part of TIM addresses."
                },
            )
        self.create_folder(self.get_personal_item_path("view"))

    def test_folders(self):
        self.login_test1()
        user = self.current_user
        assert user is not None
        user_folder = user.get_personal_folder().path
        fname = self.get_personal_item_path("testing")

        f = self.create_folder(fname)
        self.create_folder(
            fname,
            expect_content={"error": "Item with a same name already exists."},
            expect_status=403,
        )
        new_name = fname + "1"
        f2 = self.json_put(f'/rename/{f["id"]}', {"new_name": new_name})
        self.assertEqual(new_name, f2["new_name"])
        self.json_put(
            f'/rename/{f["id"]}',
            {"new_name": new_name + "/testing1"},
            expect_status=403,
            expect_content={"error": "A folder cannot contain itself."},
        ),

        # Create another folder and give access to anonymous users
        fname2 = self.get_personal_item_path("testing2")
        f3 = self.create_folder(fname2)
        User.get_anon().grant_access(require_folder_by_id(f3["id"]), AccessType.view)
        db.session.commit()
        t1g = self.get_test_user_1_group_id()

        response_json = self.get("/getItems", query_string={"folder": user_folder})
        expected_date = response_json[0]["modifiedTimeFull"]
        expected_date2 = response_json[1]["modifiedTimeFull"]
        self.assertEqual(
            response_json,
            [
                {
                    "name": "testing1",
                    "title": "foldertitle",
                    "id": f["id"],
                    "isFolder": True,
                    "modified": "just now",
                    "modifiedTimeFull": expected_date,
                    "path": new_name,
                    "location": user_folder,
                    "owners": [{"id": t1g, "name": "testuser1"}],
                    "rights": {
                        "browse_own_answers": True,
                        "can_comment": True,
                        "can_mark_as_read": True,
                        "copy": True,
                        "editable": True,
                        "manage": True,
                        "owner": True,
                        "see_answers": True,
                        "teacher": True,
                    },
                    "unpublished": True,
                    "public": True,
                },
                {
                    "name": "testing2",
                    "title": "foldertitle",
                    "id": f3["id"],
                    "isFolder": True,
                    "modified": "just now",
                    "modifiedTimeFull": expected_date2,
                    "path": fname2,
                    "location": user_folder,
                    "owners": [{"id": t1g, "name": "testuser1"}],
                    "rights": {
                        "browse_own_answers": True,
                        "can_comment": True,
                        "can_mark_as_read": True,
                        "copy": True,
                        "editable": True,
                        "manage": True,
                        "owner": True,
                        "see_answers": True,
                        "teacher": True,
                    },
                    "unpublished": False,
                    "public": True,
                },
            ],
        )
        self.logout()
        self.get("/getItems", query_string={"folder": user_folder}, expect_status=403)
        User.get_anon().grant_access(
            self.test_user_1.get_personal_folder(), AccessType.view
        )
        db.session.commit()
        response_json2 = self.get("/getItems", query_string={"folder": user_folder})
        expected_date3 = response_json2[0]["modifiedTimeFull"]
        self.assertEqual(
            response_json2,
            [
                {
                    "name": "testing2",
                    "title": "foldertitle",
                    "id": f3["id"],
                    "isFolder": True,
                    "modified": "just now",
                    "modifiedTimeFull": expected_date3,
                    "path": fname2,
                    "location": user_folder,
                    "owners": [{"id": t1g, "name": "testuser1"}],
                    "rights": {
                        "browse_own_answers": False,
                        "can_comment": False,
                        "can_mark_as_read": False,
                        "copy": False,
                        "editable": False,
                        "manage": False,
                        "owner": False,
                        "see_answers": False,
                        "teacher": False,
                    },
                    "unpublished": False,
                    "public": True,
                }
            ],
        )

    def test_folder_view_perf(self):
        self.login_test3()
        self.try_create_doc(self.get_personal_item_path("perf/x"))
        d = self.try_create_doc(self.get_personal_item_path("perf/y"))
        self.get(d.url)
        eng = db.engine

        stmts = 0
        db.session.expunge_all()

        def before_cursor_execute(
            _conn, _cursor, statement: str, _parameters, _context, _executemany
        ):
            _stmt = statement.replace("\n", " ")
            # print(f"{parameters}\n{stmt}")
            nonlocal stmts
            stmts += 1

        item_path = self.get_personal_item_path("perf")
        event.listen(eng, "before_cursor_execute", before_cursor_execute)
        self.get(f"/view/{item_path}")
        event.remove(eng, "before_cursor_execute", before_cursor_execute)

        # NOTE: In general, the number of statements should be kept as low as possible for fast performance.
        # Usually the main reason for statement number increase is the use of eager relationship loading.
        # However, one should also balance the amount of data loaded.
        # For example, selectinload() will always increase statement count, but will likely simplify queries
        # and will reduce the amount of data the database has to return.
        #
        # In general, if this test fails, then
        # 1. Place a breakpoint into before_cursor_execute()
        # 2. Debug the test
        # 3. Step through each statement and check the call stack to see where the statement is originating from
        # 4. Check the queries that generate the statements and inspect any relationships.
        #    - Check if any relationships are loaded lazily (e.g. lazy="select"). Check if they can be loaded eagerly.
        #    - By default, use selectinload()
        #    - Any relationships that return only one object (one-to-one, many-to-one) may use joinedload()
        #       to reduce the number of statements
        #    - If unsure, try joinedload() and see if the test fails. If so, use selectinload().
        # 5. If all optimizations are done, update the expected statement count below.

        self.assertEqual(stmts, 14)


# noinspection DuplicatedCode
class FolderCopyTest(TimRouteTest):
    def test_import_zip(self):
        self.login_test1()
        source_path = self.get_personal_item_path("import-source")
        dest_path = self.get_personal_item_path("import-dest")
        source = self.try_create_doc(f"{source_path}/sub/doc", initial_par="source")
        source.title = "Long document title"
        test_group = self.test_user_2.get_personal_group()
        assert test_group is not None
        grant_access(test_group, source, AccessType.view)
        source_time = datetime(2021, 1, 2, 10, 11, 13, tzinfo=timezone.utc)
        source.block.modified = source_time
        db.session.commit()
        source_folder = Folder.find_by_path(source_path)
        assert source_folder is not None
        archive = self.json_post(f"/zip/{source_folder.id}", {"exclude": ""})
        assert isinstance(archive, bytes)
        dest_info = self.create_folder(dest_path)
        dest_id = dest_info["id"]

        def upload(data: bytes):
            return self.post(
                f"/unzip/{dest_id}",
                data={"file": (BytesIO(data), "test.zip")},
            )

        result = upload(archive)
        self.assertEqual([], result["skipped"])
        self.assertEqual({"sub/", "sub/doc"}, set(result["imported"]))
        self.assertEqual(["sub"], result["created_folders"])
        self.assertEqual(["sub/doc"], result["created_documents"])
        self.assertEqual([], result["updated_documents"])
        self.assertEqual([], result["unchanged_documents"])
        self.assertTrue(result["source_owners"])
        imported = DocEntry.try_find_by_path(f"{dest_path}/sub/doc")
        self.assertEqual("Long document title", imported.title)
        self.assertEqual(source_time, imported.block.modified)
        self.assertIn("source", imported.document.export_markdown())
        self.assertIsNone(DocEntry.find_by_path(f"{dest_path}/.tim-metadata.json"))
        original_rights = {
            (a.usergroup_id, a.type) for a in imported.block.accesses.values()
        }
        self.assertIn((test_group.id, AccessType.view.value), original_rights)

        result = upload(archive)
        self.assertEqual([], result["skipped"])
        self.assertEqual(["sub/doc"], result["unchanged_documents"])
        self.assertEqual([], result["created_folders"])
        imported = DocEntry.try_find_by_path(f"{dest_path}/sub/doc")
        self.assertEqual(source_time, imported.block.modified)

        imported.document.add_paragraph("local change")
        local_time = datetime(2022, 1, 2, tzinfo=timezone.utc)
        imported.block.modified = local_time
        db.session.commit()
        result = upload(archive)
        self.assertEqual([], result["skipped"])
        self.assertEqual("sub/doc", result["partial"][0]["path"])
        self.assertEqual(f"/view/{dest_path}/sub/doc", result["partial"][0]["url"])
        imported = DocEntry.try_find_by_path(f"{dest_path}/sub/doc")
        self.assertIn("local change", imported.document.export_markdown())
        self.assertEqual(local_time, imported.block.modified)

        source = DocEntry.try_find_by_path(f"{source_path}/sub/doc")
        source_par = source.document.get_paragraphs()[0]
        source.document.modify_paragraph(source_par.id, "older ZIP changed text")
        source.document.add_paragraph("older ZIP addition")
        source_folder = Folder.find_by_path(source_path)
        assert source_folder is not None
        older_archive = self.json_post(f"/zip/{source_folder.id}", {"exclude": ""})
        assert isinstance(older_archive, bytes)
        result = upload(older_archive)
        self.assertEqual([], result["skipped"])
        self.assertEqual("sub/doc", result["partial"][0]["path"])
        imported = DocEntry.try_find_by_path(f"{dest_path}/sub/doc")
        self.assertIn("older ZIP addition", imported.document.export_markdown())
        self.assertIn("local change", imported.document.export_markdown())
        self.assertIn("source", imported.document.export_markdown())
        self.assertNotIn("older ZIP changed text", imported.document.export_markdown())
        self.assertEqual(["sub/doc"], result["marked"])
        self.assertEqual(["sub/doc"], result["updated_documents"])
        self.assertEqual(local_time, imported.block.modified)
        upload(older_archive)
        imported = DocEntry.try_find_by_path(f"{dest_path}/sub/doc")
        self.assertEqual(
            1, imported.document.export_markdown().count("older ZIP addition")
        )
        self.assertEqual(
            1,
            imported.document.export_markdown().count(
                "is missing from the ZIP. If it should be deleted, delete it and this note"
            ),
        )

        source = DocEntry.try_find_by_path(f"{source_path}/sub/doc")
        source.document.add_paragraph("newer source")
        newer = datetime(2023, 1, 2, tzinfo=timezone.utc)
        source.block.modified = newer
        source.title = "Updated title"
        db.session.commit()
        source_folder = Folder.find_by_path(source_path)
        assert source_folder is not None
        newer_archive = self.json_post(f"/zip/{source_folder.id}", {"exclude": ""})
        assert isinstance(newer_archive, bytes)
        result = upload(newer_archive)
        self.assertEqual([], result["skipped"])
        imported = DocEntry.try_find_by_path(f"{dest_path}/sub/doc")
        self.assertIn("newer source", imported.document.export_markdown())
        self.assertIn("local change", imported.document.export_markdown())
        self.assertIn(
            "is missing from the ZIP. If it should be deleted, delete it and this note",
            imported.document.export_markdown(),
        )
        self.assertEqual(["sub/doc"], result["marked"])
        self.assertEqual("Updated title", imported.title)
        self.assertEqual(newer, imported.block.modified)
        self.assertEqual(
            original_rights,
            {(a.usergroup_id, a.type) for a in imported.block.accesses.values()},
        )
        dest_folder = Folder.find_by_path(dest_path)
        assert dest_folder is not None
        archive_with_todo = self.json_post(f"/zip/{dest_folder.id}", {"exclude": ""})
        assert isinstance(archive_with_todo, bytes)
        result = upload(archive_with_todo)
        self.assertEqual([], result["skipped"])
        self.assertEqual(["sub/doc"], result["marked"])
        self.assertEqual(["sub/doc"], result["unchanged_documents"])

        plain = BytesIO()
        with zipfile.ZipFile(plain, "w") as zf:
            info = zipfile.ZipInfo("plain.md", (2024, 7, 1, 12, 0, 0))
            zf.writestr(info, "plain text")
        result = upload(plain.getvalue())
        self.assertEqual([], result["skipped"])
        imported_plain = DocEntry.try_find_by_path(f"{dest_path}/plain.md")
        self.assertEqual("plain", imported_plain.title)
        self.assertIn("plain text", imported_plain.document.export_markdown())
        self.assertEqual(
            datetime(2024, 7, 1, 9, 0, tzinfo=timezone.utc),
            imported_plain.block.modified,
        )

        invalid = BytesIO()
        with zipfile.ZipFile(invalid, "w") as zf:
            zf.writestr("../escape", "bad")
        self.post(
            f"/unzip/{dest_id}",
            data={"file": (BytesIO(invalid.getvalue()), "test.zip")},
            expect_status=400,
        )
        self.assertIsNone(DocEntry.find_by_path(f"{dest_path}/escape"))
        invalid = BytesIO()
        with zipfile.ZipFile(invalid, "w") as zf:
            zf.writestr("safe", "valid")
            # A document that is not UTF-8; without the metadata the file
            # would be an attachment.
            zf.writestr(
                ".tim-metadata.json",
                '{"version": 1, "items": [{"path": "bad", "type": "document"}]}',
            )
            zf.writestr("bad", b"\xff")
        self.post(
            f"/unzip/{dest_id}",
            data={"file": (BytesIO(invalid.getvalue()), "test.zip")},
            expect_status=400,
        )
        self.assertIsNone(DocEntry.find_by_path(f"{dest_path}/safe"))

    def test_import_zip_missing_paragraphs(self):
        self.login_test1()
        root_path = self.get_personal_item_path("missing-paragraphs")
        doc_path = f"{root_path}/doc"
        doc = self.try_create_doc(doc_path)
        document = doc.document
        document.set_settings({"texplain": True})
        settings = list(document.get_settings_pars())[0]
        first = document.add_paragraph("first")
        missing = document.add_paragraph("keep me", attrs={"classes": ["example"]})
        plugin = document.add_paragraph(
            "stem: Test", attrs={"plugin": "csPlugin", "taskId": "test"}
        )
        last = document.add_paragraph("last")
        doc.block.modified = datetime(2020, 1, 1, tzinfo=timezone.utc)
        db.session.commit()
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id
        ids = [settings.id, first.id, missing.id, plugin.id, last.id]

        data = BytesIO()
        with zipfile.ZipFile(data, "w") as archive:
            info = zipfile.ZipInfo("doc", (2024, 7, 1, 12, 0, 0))
            archive.writestr(
                info,
                f'#- {{id="{first.id}"}}\nfirst\n#- {{id="{last.id}"}}\nlast\n',
            )

        def upload(delete_missing: bool = False):
            return self.post(
                f"/unzip/{root_id}",
                data={
                    "file": (BytesIO(data.getvalue()), "test.zip"),
                    "delete_missing": str(delete_missing).lower(),
                },
            )

        result = upload()
        self.assertEqual(["doc"], result["marked"])
        doc = DocEntry.try_find_by_path(doc_path)
        pars = doc.document.get_paragraphs()
        self.assertEqual(
            [ids[0], ids[1], ids[2], ids[3], ids[4]],
            [p.id for p in pars if not p.get_attr(MISSING_PAR_ATTR)],
        )
        for par_id in (ids[2], ids[3]):
            index = next(i for i, par in enumerate(pars) if par.id == par_id)
            self.assertEqual(par_id, pars[index - 1].get_attr(MISSING_PAR_ATTR))
            self.assertIn("{.red}", pars[index - 1].get_markdown())
        self.assertEqual(
            ["example"], next(p for p in pars if p.id == ids[2]).get_attr("classes")
        )
        result = upload()
        self.assertEqual(["doc"], result["marked"])
        doc = DocEntry.try_find_by_path(doc_path)
        pars = doc.document.get_paragraphs()
        self.assertEqual(2, sum(bool(p.get_attr(MISSING_PAR_ATTR)) for p in pars))

        result = upload(True)
        self.assertEqual([], result["marked"])
        doc = DocEntry.try_find_by_path(doc_path)
        self.assertEqual(
            [ids[0], ids[1], ids[4]], [p.id for p in doc.document.get_paragraphs()]
        )

    def test_import_zip_permissions(self):
        self.login_test1()
        root_path = self.get_personal_item_path("import-permissions")
        allowed = self.try_create_doc(f"{root_path}/allowed", initial_par="before")
        denied = self.try_create_doc(f"{root_path}/denied", initial_par="before")
        self.try_create_doc(f"{root_path}/inaccessible/doc", initial_par="before")
        root = Folder.find_by_path(root_path)
        assert root is not None
        group = self.test_user_2.get_personal_group()
        assert group is not None
        grant_access(group, root, AccessType.view)
        grant_access(group, allowed, AccessType.edit)
        grant_access(group, denied, AccessType.view)
        old = datetime(2000, 1, 1, tzinfo=timezone.utc)
        allowed.block.modified = old
        db.session.commit()
        root_id = root.id
        self.login_test2()

        data = BytesIO()
        with zipfile.ZipFile(data, "w") as archive:
            for name in ("allowed", "denied", "new", "inaccessible/doc"):
                archive.writestr(name, "after")
        result = self.post(
            f"/unzip/{root_id}",
            data={"file": (BytesIO(data.getvalue()), "test.zip")},
        )
        self.assertEqual(["allowed"], result["imported"])
        self.assertEqual(
            {"denied", "new", "inaccessible", "inaccessible/doc"},
            {entry["path"] for entry in result["skipped"]},
        )
        allowed = DocEntry.try_find_by_path(f"{root_path}/allowed")
        denied = DocEntry.try_find_by_path(f"{root_path}/denied")
        self.assertIn("after", allowed.document.export_markdown())
        self.assertIn("before", denied.document.export_markdown())
        self.assertIsNone(DocEntry.find_by_path(f"{root_path}/new"))

    def test_reference_needs_view_access(self):
        """A reference by id or by path needs view access, also in a ZIP."""
        self.login_test1()
        secret = self.try_create_doc(
            self.get_personal_item_path("ref-secret"), initial_par="S"
        )
        pid = secret.document.get_paragraphs()[0].get_id()
        root_path = self.get_personal_item_path("ref-import")
        a = self.try_create_doc(f"{root_path}/a", initial_par="before")
        old = self.try_create_doc(
            f"{root_path}/old", initial_par=f'#- {{rd="{secret.id}" rp="{pid}"}}'
        )
        root = Folder.find_by_path(root_path)
        assert root is not None
        group = self.test_user_2.get_personal_group()
        for item in (root, a, old):
            grant_access(group, item, AccessType.edit)
        # Older than the ZIP, so that its blocks without ids are additions.
        for doc in (a, old):
            doc.block.modified = datetime(2000, 1, 1, tzinfo=timezone.utc)
        db.session.commit()
        root_id = root.id
        secret_path, secret_id = secret.path, secret.id
        self.login_test2()
        own = self.try_create_doc(self.get_personal_item_path("ref-own"))
        for rd in (secret_path, str(secret_id), "../test-user-1/ref-secret"):
            self.new_par(
                own.document,
                f'#- {{rd="{rd}" rp="{pid}"}}',
                expect_status=400,
                expect_content={
                    "error": f"You don't have view access to document {rd}"
                },
            )
        data = BytesIO()
        with zipfile.ZipFile(data, "w") as archive:
            archive.writestr("a", f'#- {{rd="{secret_path}" rp="{pid}"}}\n')
            # A reference that the document has already does not stop it.
            archive.writestr(
                "old", f'#- {{rd="{secret_id}" rp="{pid}"}}\n\n#-\nafter\n'
            )
        result = self.post(
            f"/unzip/{root_id}",
            data={"file": (BytesIO(data.getvalue()), "test.zip")},
        )
        self.assertEqual(["old"], result["imported"])
        self.assertEqual(
            [
                {
                    "path": "a",
                    "reason": f"You don't have view access to document {secret_path}",
                }
            ],
            result["skipped"],
        )
        stored = DocEntry.find_by_id(old.id)
        assert stored is not None
        self.assertIn("after", stored.document.export_markdown())

    def test_zip_block_written_differently_is_not_counted_as_changed(self):
        """A block that TIM saves the same as before is not a change."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-same-block")
        doc = self.try_create_doc(f"{root_path}/a", initial_par="Koira")
        # Older TIM saved the id of a heading in its Markdown.
        doc.document.add_paragraph("# %%docname%%{#docname}", attrs={"mt": "x"})
        root = Folder.find_by_path(root_path)
        assert root is not None
        exported = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        result = self.post(
            f"/unzip/{root.id}",
            data={"file": (BytesIO(exported), "t.zip"), "sync_deletions": "true"},
        )
        self.assertEqual(["a"], result["unchanged_documents"])
        self.assertEqual({}, result["summary"])

    def test_zip_document_unchanged_since_base_is_not_merged(self):
        """The text of a document that the ZIP side did not change is not
        read, but a newer title is taken."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-unchanged-base")
        self.try_create_doc(f"{root_path}/a", initial_par="Koira")
        self.try_create_doc(f"{root_path}/b", initial_par="Kana")
        root = Folder.find_by_path(root_path)
        assert root is not None
        exported = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        archive = BytesIO()
        with zipfile.ZipFile(BytesIO(exported)) as src, zipfile.ZipFile(
            archive, "w"
        ) as zf:
            metadata = json.loads(src.read(ZIP_METADATA_NAME))
            # tim_sync compares the SHA-1 of the text with its local file.
            [a_meta] = [i for i in metadata["items"] if i["path"] == "a"]
            self.assertEqual(hashlib.sha1(src.read("a")).hexdigest(), a_meta["sha1"])
            for item in metadata["items"]:
                if item["path"] in ("a", "b"):
                    item["unchanged_since_base"] = True
                if item["path"] == "b":
                    item["title"] = "Uusi otsikko"
            for name in src.namelist():
                if name == ZIP_METADATA_NAME:
                    zf.writestr(name, json.dumps(metadata))
                else:
                    # Newer than the documents, so that the title is taken.
                    text = src.read(name).replace(b"Koira", b"Kissa")
                    zf.writestr(
                        zipfile.ZipInfo(name, (2099, 1, 1, 0, 0, 0)),
                        text.replace(b"Kana", b"Hevonen"),
                    )
        result = self.post(
            f"/unzip/{root.id}",
            data={"file": (BytesIO(archive.getvalue()), "t.zip")},
        )
        self.assertEqual(["a"], result["unchanged_documents"])
        self.assertEqual(["b"], result["updated_documents"])
        a = DocEntry.find_by_path(f"{root_path}/a")
        b = DocEntry.find_by_path(f"{root_path}/b")
        assert a is not None and b is not None
        self.assertIn("Koira", a.document.export_markdown())
        self.assertIn("Kana", b.document.export_markdown())
        self.assertEqual("Uusi otsikko", b.title)

    def test_zip_document_with_structure_errors(self):
        """Errors that the save of TIM lets through are imported with a
        warning, as the document is where it came from; critical ones are
        refused. The errors are listed as plain text with a link to the
        source."""
        self.login_test1()
        root = self.create_folder(self.get_personal_item_path("zip-structure"))
        metadata = {
            "version": 1,
            "source": {"url": "https://other.tim/", "folder": "kurssit/k"},
            "items": [
                {"path": "rikki", "type": "document"},
                {"path": "kahdesti", "type": "document"},
            ],
        }
        archive = BytesIO()
        with zipfile.ZipFile(archive, "w") as zf:
            zf.writestr("rikki", '#- {area="a&b"}\nTeksti\n')
            zf.writestr(
                "kahdesti",
                '#- {id="aaaaaaaaaaaa"}\nYksi\n\n#- {id="aaaaaaaaaaaa"}\nKaksi\n',
            )
            zf.writestr(ZIP_METADATA_NAME, json.dumps(metadata))
        result = self.post(
            f"/unzip/{root['id']}",
            data={"file": (BytesIO(archive.getvalue()), "t.zip")},
        )
        self.assertEqual(["rikki"], result["created_documents"])
        [warning] = result["structure_warnings"]
        self.assertEqual(
            (
                "rikki",
                "Imported, but the document has errors in its structure, as it "
                "has where it came from. Fix them there.",
                "https://other.tim/view/kurssit/k/rikki",
            ),
            (warning["path"], warning["reason"], warning["source_url"]),
        )
        # Each error on its own as plain text: not HTML, the name not escaped.
        self.assertEqual(2, len(warning["issues"]), warning["issues"])
        self.assertEqual("Illegal chars in area name 'a&b'", warning["issues"][0])
        self.assertTrue(
            warning["issues"][1].startswith(
                "Area without end noticed for area 'a&b' in paragraph"
            ),
            warning["issues"],
        )
        [skip] = [s for s in result["skipped"] if s["path"] == "kahdesti"]
        self.assertEqual(
            "The document has errors in its structure. Fix them where it "
            "came from, and transfer again.",
            skip["reason"],
        )
        self.assertIsNone(
            DocEntry.find_by_path(self.get_personal_item_path("zip-structure/kahdesti"))
        )

    def test_zip_force_import_keeps_documents_with_other_paths(self):
        """A path missing from the ZIP goes, but not the document's other paths."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-alias-force")
        outside = self.try_create_doc(
            f"{root_path}/sisalla", initial_par="Ulkopuolinen"
        )
        self.json_put(f"/alias/{outside.id}/{self.get_personal_item_path('ulkona')}")
        both = self.try_create_doc(f"{root_path}/kaksi", initial_par="Kaksi")
        self.json_put(f"/alias/{both.id}/{root_path}/kaksi-alias")
        kept = self.try_create_doc(f"{root_path}/pidetty", initial_par="Pidetty")
        self.json_put(f"/alias/{kept.id}/{root_path}/pidetty-alias")
        root = Folder.find_by_path(root_path)
        assert root is not None
        archive = BytesIO()
        with zipfile.ZipFile(archive, "w") as zf:
            zf.writestr("pidetty", "Pidetty\n")
        result = self.post(
            f"/unzip/{root.id}",
            data={"file": (BytesIO(archive.getvalue()), "t.zip"), "force": "true"},
        )
        # The document of two paths is told once, by the path found first.
        [both_path, outside_path] = sorted(result["deleted"])
        self.assertIn(both_path, ("kaksi", "kaksi-alias"))
        self.assertEqual("sisalla", outside_path)
        # The path outside the folder stays, and so does the document.
        self.assertIsNone(DocEntry.find_by_path(f"{root_path}/sisalla"))
        rest = DocEntry.find_by_path(self.get_personal_item_path("ulkona"))
        assert rest is not None
        self.assertEqual(outside.id, rest.id)
        self.assertFalse(rest.path.startswith(TRASH_FOLDER_PATH))
        # A document with all its paths in the folder goes to the trash.
        self.assertIsNone(DocEntry.find_by_path(f"{root_path}/kaksi"))
        self.assertIsNone(DocEntry.find_by_path(f"{root_path}/kaksi-alias"))
        self.assertEqual(
            [True],
            [
                a.path.startswith(TRASH_FOLDER_PATH + "/")
                for a in DocEntry.find_all_by_id(both.id)
            ],
        )
        # A document of which the ZIP has a path keeps its other paths.
        self.assertIsNotNone(DocEntry.find_by_path(f"{root_path}/pidetty-alias"))

    def test_zip_document_of_two_paths_is_one_document(self):
        """A document of two paths in the folder is written once, and the
        import makes the other path a path of the same document."""
        self.login_test1()
        source_path = self.get_personal_item_path("zip-alias-src")
        dest_path = self.get_personal_item_path("zip-alias-dst")
        doc = self.try_create_doc(f"{source_path}/a/doc", initial_par="Kaksi")
        self.create_folder(f"{source_path}/b")
        self.json_put(f"/alias/{doc.id}/{source_path}/b/doc")
        source = self.folder_at(source_path)
        archive = self.json_post(f"/zip/{source.id}", {"exclude": ""})
        names = zipfile.ZipFile(BytesIO(archive)).namelist()
        self.assertEqual(1, sum(n.endswith("/doc") for n in names), names)
        dest_id = self.create_folder(dest_path)["id"]

        result = self.post(
            f"/unzip/{dest_id}", data={"file": (BytesIO(archive), "t.zip")}
        )
        again = self.post(
            f"/unzip/{dest_id}", data={"file": (BytesIO(archive), "t.zip")}
        )

        self.assertEqual([], result["skipped"])
        [chosen] = result["created_documents"]
        [other] = result["added_aliases"]
        self.assertEqual({"a/doc", "b/doc"}, {chosen, other})
        first = DocEntry.try_find_by_path(f"{dest_path}/a/doc")
        second = DocEntry.try_find_by_path(f"{dest_path}/b/doc")
        self.assertEqual(first.id, second.id)
        self.assertEqual([], again["skipped"])
        self.assertEqual([], again["added_aliases"])
        self.assertEqual([chosen], again["unchanged_documents"])

    def test_zip_paths_of_one_document_here_are_imported_once(self):
        """Two documents of the ZIP that are one document here: the second
        is not merged into it again."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-alias-twice")
        doc = self.try_create_doc(f"{root_path}/x", initial_par="Yksi")
        self.json_put(f"/alias/{doc.id}/{root_path}/y")
        root = self.folder_at(root_path)
        archive = BytesIO()
        with zipfile.ZipFile(archive, "w") as zf:
            zf.writestr(zipfile.ZipInfo("x", (2099, 1, 1, 0, 0, 0)), "Yksi\n")
            zf.writestr(zipfile.ZipInfo("y", (2099, 1, 1, 0, 0, 0)), "Toinen\n")

        result = self.post(
            f"/unzip/{root.id}",
            data={"file": (BytesIO(archive.getvalue()), "t.zip")},
        )

        self.assertEqual(["y"], [item["path"] for item in result["skipped"]])
        doc.document.clear_mem_cache()
        self.assertNotIn("Toinen", doc.document.export_markdown())

    def test_tim_sync_keeps_a_document_listed_at_its_other_path(self):
        """An older local metadata lists each path of a document; the path
        that the ZIP no longer has does not take the document to the trash."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-alias-sync")
        doc = self.try_create_doc(f"{root_path}/x", initial_par="Yksi")
        self.json_put(f"/alias/{doc.id}/{root_path}/y")
        root = self.folder_at(root_path)
        exported = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        source = zipfile.ZipFile(BytesIO(exported))
        metadata = json.loads(source.read(ZIP_METADATA_NAME))
        [item] = [i for i in metadata["items"] if i.get("aliases")]
        old = {k: v for k, v in item.items() if k != "aliases"}
        old["path"] = item["aliases"][0]["path"]
        item.pop("aliases")
        metadata["items"].append(old)
        out = BytesIO()
        with zipfile.ZipFile(out, "w") as zf:
            for info in source.infolist():
                data = source.read(info)
                if info.filename == ZIP_METADATA_NAME:
                    data = json.dumps(metadata).encode()
                zf.writestr(info, data)

        result = self.post(
            f"/unzip/{root.id}",
            data={
                "file": (BytesIO(out.getvalue()), "sync.zip"),
                "sync_deletions": "true",
            },
        )

        self.assertEqual([], result["deleted"])
        self.assertIsNotNone(DocEntry.find_by_path(f"{root_path}/x"))
        self.assertIsNotNone(DocEntry.find_by_path(f"{root_path}/y"))

    def test_zip_translation_of_a_document_with_an_alias(self):
        """A translation is found by the path of any alias of its document."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-tr-alias")
        doc = self.try_create_doc(f"{root_path}/a/kissat", initial_par="Kissa")
        self.try_create_translation(doc, doc_title="Cats", lang="en")
        self.json_put(f"/alias/{doc.id}/{root_path}/kissat")
        root = Folder.find_by_path(root_path)
        assert root is not None
        archive = BytesIO()
        with zipfile.ZipFile(archive, "w") as zf:
            # Newer than the translation, so that it replaces the text.
            zf.writestr(
                zipfile.ZipInfo("kissat[en]", (2099, 1, 1, 0, 0, 0)), "Cats sit\n"
            )
        result = self.post(
            f"/unzip/{root.id}",
            data={"file": (BytesIO(archive.getvalue()), "t.zip")},
        )
        self.assertEqual([], result["skipped"])
        self.assertEqual([], result["created_documents"])
        tr = DocEntry.find_by_path(f"{root_path}/a/kissat/en")
        assert tr is not None
        tr.document.clear_mem_cache()
        self.assertIn("Cats sit", tr.document.export_markdown())

    def test_zip_translations(self):
        """A translation is <document>[<language>] in a ZIP, both ways, and the
        extension .md is last."""
        self.login_test1()
        for number, (name, tr_name) in enumerate(
            (("kissat", "kissat[en]"), ("kissat.md", "kissat[en].md"))
        ):
            with self.subTest(name=name):
                self.check_zip_translation(number, name, tr_name)

    def check_zip_translation(self, number: int, name: str, tr_name: str) -> None:
        """Export, change and import a document with a translation.

        :param number: A number for the names of the folders.
        :param name: Name of the document.
        :param tr_name: Name of the translation in a ZIP.
        """
        root_path = self.get_personal_item_path(f"zip-tr-{number}")
        doc = self.try_create_doc(f"{root_path}/{name}", initial_par="Kissa")
        tr = self.try_create_translation(doc, doc_title="Cats", lang="en")
        tr_par = tr.document.get_paragraphs()[0]
        tr_par.set_markdown("Cat")
        tr.document.modify_paragraph_obj(tr_par.get_id(), tr_par)
        root = Folder.find_by_path(root_path)
        assert root is not None
        data = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        assert isinstance(data, bytes)
        with zipfile.ZipFile(BytesIO(data)) as archive:
            text = archive.read(tr_name).decode()
            metadata = json.loads(archive.read(ZIP_METADATA_NAME))
        self.assertIn("Cat", text)
        self.assertIn('r="tr"', text)
        meta = next(i for i in metadata["items"] if i["path"] == tr_name)
        self.assertEqual(
            (name, "en", "Cats"),
            (meta["translation_of"], meta["lang"], meta["title"]),
        )

        # A change in the translation goes back to it.
        changed = BytesIO()
        with zipfile.ZipFile(BytesIO(data)) as source, zipfile.ZipFile(
            changed, "w"
        ) as out:
            for info in source.infolist():
                content = source.read(info)
                if info.filename == tr_name:
                    content = content.replace(b"Cat", b"Cats sit")
                out.writestr(info, content)
        result = self.post(
            f"/unzip/{root.id}",
            data={"file": (BytesIO(changed.getvalue()), "t.zip")},
        )
        self.assertEqual([], result["skipped"])
        self.assertEqual([tr_name], result["updated_documents"])
        tr.document.clear_mem_cache()
        self.assertIn("Cats sit", tr.document.export_markdown())

        # In another folder, the translation is made for the new document.
        copy = self.create_folder(self.get_personal_item_path(f"zip-tr-copy-{number}"))
        result = self.post(
            f"/unzip/{copy['id']}", data={"file": (BytesIO(data), "t.zip")}
        )
        self.assertEqual([], result["skipped"])
        self.assertEqual([name, tr_name], result["created_documents"])
        new_doc = DocEntry.find_by_path(f"{copy['path']}/{name}")
        new_tr = DocEntry.find_by_path(f"{copy['path']}/{name}/en")
        assert new_doc is not None and new_tr is not None
        self.assertEqual(new_doc.id, new_tr.src_docid)
        self.assertNotEqual(new_doc.id, new_tr.id)
        self.assertEqual("Cats", new_tr.title)
        self.assertIn("Cat", new_tr.document.export_markdown())

    def test_zip_file_of_replaced_document_is_skipped(self):
        """A file of a deleted document is not merged into a new one at its path."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-replaced")
        old = self.try_create_doc(f"{root_path}/aikataulu", initial_par="Old text")
        root = Folder.find_by_path(root_path)
        assert root is not None
        data = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        assert isinstance(data, bytes)
        self.delete(f"/documents/{old.id}")
        new = self.try_create_doc(f"{root_path}/aikataulu", initial_par="New text")
        root_id = root.id

        def push(force: bool) -> dict:
            changed = BytesIO()
            with (
                zipfile.ZipFile(BytesIO(data)) as source,
                zipfile.ZipFile(changed, "w") as out,
            ):
                for info in source.infolist():
                    content = source.read(info)
                    if info.filename == "aikataulu":
                        content += b"\n\nAdded locally\n"
                    out.writestr(info, content)
            return self.post(
                f"/unzip/{root_id}",
                data={
                    "file": (BytesIO(changed.getvalue()), "t.zip"),
                    "force": "true" if force else "false",
                },
            )

        result = push(False)
        self.assertEqual(["aikataulu"], [s["path"] for s in result["skipped"]])
        self.assertIn("another document", result["skipped"][0]["reason"])
        new.document.clear_mem_cache()
        self.assertNotIn("Old text", new.document.export_markdown())
        self.assertEqual([], push(True)["skipped"])
        new.document.clear_mem_cache()
        text = new.document.export_markdown()
        self.assertIn("Added locally", text)
        self.assertNotIn("New text", text)

    def test_import_zip_restores_rights(self):
        self.login_test1()
        root_path = self.get_personal_item_path("import-rights")
        root = self.create_folder(root_path)
        group = self.test_user_2.get_personal_group()
        assert group is not None
        group_name = group.name
        time = "2021-01-02T10:11:13+00:00"
        rights = [
            {"group": group_name, "type": "owner"},
            {
                "group": group_name,
                "type": "view",
                "accessible_from": time,
                "accessible_to": time,
                "duration_microseconds": 1234567,
                "duration_from": time,
                "duration_to": time,
                "require_confirm": True,
            },
            {"group": "missing-zip-group", "type": "edit"},
            {"group": "missing-zip-group", "type": "view"},
            {"group": "other-missing-group", "type": "view"},
        ]
        metadata = {
            "version": 1,
            "items": [
                {"path": "sub", "type": "folder", "rights": rights},
                {"path": "sub/doc", "type": "document", "rights": rights},
            ],
        }
        data = BytesIO()
        with zipfile.ZipFile(data, "w") as archive:
            archive.writestr("sub/", "")
            archive.writestr("sub/doc", "document")
            archive.writestr(ZIP_METADATA_NAME, json.dumps(metadata))
        result = self.post(
            f'/unzip/{root["id"]}',
            data={"file": (BytesIO(data.getvalue()), "test.zip")},
        )
        # Once for each item, with all the missing groups.
        self.assertEqual(
            [
                {
                    "path": "sub",
                    "reason": "Groups not found: missing-zip-group, other-missing-group",
                },
                {
                    "path": "sub/doc",
                    "reason": "Groups not found: missing-zip-group, other-missing-group",
                },
            ],
            result["rights_issues"],
        )
        group = self.test_user_2.get_personal_group()
        importer = self.test_user_1.get_personal_group()
        folder = Folder.find_by_path(f"{root_path}/sub")
        doc = DocEntry.try_find_by_path(f"{root_path}/sub/doc")
        assert group is not None and importer is not None and folder is not None
        for item in (folder, doc):
            block = item.block
            assert block is not None
            self.assertIn((importer.id, AccessType.owner.value), block.accesses)
            self.assertIn((group.id, AccessType.owner.value), block.accesses)
            right = block.accesses[(group.id, AccessType.view.value)]
            self.assertEqual(datetime.fromisoformat(time), right.accessible_from)
            self.assertEqual(datetime.fromisoformat(time), right.duration_to)
            self.assertEqual(timedelta(microseconds=1234567), right.duration)
            self.assertTrue(right.require_confirm)

    def test_zip_reference_by_path(self):
        """References by document id are exported with the path of the document."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-ref")
        target = self.try_create_doc(f"{root_path}/kohde", initial_par="Teksti")
        self.login_test2()
        hidden = self.try_create_doc(self.get_personal_item_path("zip-ref-hidden"))
        self.login_test1()
        par_id = target.document.get_paragraphs()[0].get_id()
        self.try_create_doc(
            f"{root_path}/viittaaja",
            initial_par=f'#- {{rd="{target.id}" rp="{par_id}"}}\n\n'
            f'#- {{rd="{target.id}" ra="a"}}\n\n'
            f'#- {{rd="{hidden.id}" rp="{par_id}"}}\n\n'
            '#- {rd="kurssit/x" ra="b"}',
        )
        db.session.commit()
        root = Folder.find_by_path(root_path)
        assert root is not None
        data = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        assert isinstance(data, bytes)
        with zipfile.ZipFile(BytesIO(data)) as archive:
            text = archive.read("viittaaja").decode()
        self.assertIn(f'rd="{target.path}" rp="{par_id}"', text)
        self.assertIn(f'rd="{target.path}" ra="a"', text)
        # A document that the user cannot see keeps its id.
        self.assertIn(f'rd="{hidden.id}"', text)
        self.assertIn('rd="kurssit/x"', text)
        # The document in TIM is not changed.
        self.assertIn(
            f'rd="{target.id}"',
            self.doc_markdown(f"{root_path}/viittaaja"),
        )

    def test_zip_folder_timestamps(self):
        self.login_test1()
        doc_path = self.get_personal_item_path("zip-times/sub/doc")
        self.try_create_doc(doc_path)
        empty_info = self.create_folder(self.get_personal_item_path("zip-times/empty"))
        doc = DocEntry.try_find_by_path(doc_path)
        root = Folder.find_by_path(self.get_personal_item_path("zip-times"))
        sub = Folder.find_by_path(self.get_personal_item_path("zip-times/sub"))
        empty = Folder.get_by_id(empty_info["id"])
        assert root is not None and sub is not None and empty is not None
        sub_block = sub.block
        empty_block = empty.block
        assert sub_block is not None and empty_block is not None

        doc_time = datetime(2021, 1, 2, 10, 11, 13, tzinfo=timezone.utc)
        sub_time = datetime(2022, 7, 3, 10, 11, 15, tzinfo=timezone.utc)
        empty_time = datetime(2020, 5, 6, 12, 30, 20, tzinfo=timezone.utc)
        doc.block.modified = doc_time
        sub_block.modified = sub_time
        empty_block.created = empty_time
        empty_block.modified = None
        db.session.commit()
        db.session.expire_all()
        self.assertEqual(doc_time, doc.block.modified)
        self.assertEqual(sub_time, sub_block.modified)
        self.assertEqual(empty_time, empty_block.created)
        self.assertIsNone(empty_block.modified)

        data = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        assert isinstance(data, bytes)
        with zipfile.ZipFile(BytesIO(data)) as archive:
            self.assertEqual(
                {"sub/", "sub/doc", "empty/", ZIP_METADATA_NAME},
                set(archive.namelist()),
            )
            for path, modified in (
                ("sub/doc", doc_time),
                ("sub/", sub_time),
                ("empty/", empty_time),
            ):
                info = archive.getinfo(path)
                local_time = modified.astimezone(local_timezone)
                self.assertEqual(
                    (
                        local_time.year,
                        local_time.month,
                        local_time.day,
                        local_time.hour,
                        local_time.minute,
                        local_time.second // 2 * 2,
                    ),
                    info.date_time,
                )
                self.assertEqual(
                    (0x5455, 5, 1, int(modified.timestamp())),
                    struct.unpack("<HHBI", info.extra),
                )
            self.assertEqual(
                doc.document.export_markdown(), archive.read("sub/doc").decode("utf-8")
            )

    def test_zip_folder_rights_metadata(self):
        self.login_test1()
        root_path = self.get_personal_item_path("zip-rights")
        doc_path = f"{root_path}/sub/doc"
        self.try_create_doc(doc_path)
        self.try_create_doc(f"{root_path}/sub/excluded")
        self.try_create_doc(f"{root_path}/hidden/doc")
        root = Folder.find_by_path(root_path)
        sub = Folder.find_by_path(f"{root_path}/sub")
        doc = DocEntry.try_find_by_path(doc_path)
        assert root is not None and sub is not None
        group = self.test_user_2.get_personal_group()
        assert group is not None
        start = datetime(2021, 1, 1, tzinfo=timezone.utc)
        end = datetime(2021, 2, 1, tzinfo=timezone.utc)
        duration = timedelta(days=1, seconds=17, microseconds=123)
        grant_access(group, root, AccessType.manage)
        grant_access(group, sub, AccessType.view)
        grant_access(group, doc, AccessType.copy)
        grant_access(
            group,
            doc,
            AccessType.edit,
            accessible_from=start,
            accessible_to=end,
            duration_from=start,
            duration_to=end,
            duration=duration,
            require_confirm=True,
        )
        db.session.commit()
        root_id = root.id

        data = self.json_post(f"/zip/{root_id}", {"exclude": "excluded"})
        assert isinstance(data, bytes)
        with zipfile.ZipFile(BytesIO(data)) as archive:
            metadata = json.loads(archive.read(ZIP_METADATA_NAME))
            self.assertEqual(1, metadata["version"])
            items = {entry["path"]: entry for entry in metadata["items"]}
            self.assertEqual({"", "sub", "sub/doc", "hidden", "hidden/doc"}, set(items))
            self.assertEqual("folder", items[""]["type"])
            self.assertEqual("document", items["sub/doc"]["type"])
            self.assertEqual(doc.title, items["sub/doc"]["title"])
            self.assertEqual(sub.title, items["sub"]["title"])
            edit = next(
                r
                for r in items["sub/doc"]["rights"]
                if r["group"] == group.name and r["type"] == "edit"
            )
            self.assertEqual(
                {
                    "group": group.name,
                    "type": "edit",
                    "accessible_from": start.isoformat(),
                    "accessible_to": end.isoformat(),
                    "duration_microseconds": 86417000123,
                    "duration_from": start.isoformat(),
                    "duration_to": end.isoformat(),
                    "require_confirm": True,
                },
                edit,
            )
            self.assertTrue(any(r["type"] == "owner" for r in items[""]["rights"]))
            self.assertNotIn("sub/excluded", archive.namelist())

        self.login_test2()
        data = self.json_post(f"/zip/{root_id}", {"exclude": ""})
        assert isinstance(data, bytes)
        with zipfile.ZipFile(BytesIO(data)) as archive:
            metadata = json.loads(archive.read(ZIP_METADATA_NAME))
            items = {entry["path"]: entry for entry in metadata["items"]}
            self.assertEqual({"", "sub", "sub/doc"}, set(items))
            self.assertIsNotNone(items[""]["rights"])
            self.assertIsNone(items["sub"]["rights"])
            self.assertIsNone(items["sub/doc"]["rights"])
            self.assertEqual(
                {ZIP_METADATA_NAME, "sub/", "sub/doc"}, set(archive.namelist())
            )

    def test_folder_copy(self):
        self.login_test1()
        d1 = self.try_create_doc(self.get_personal_item_path("a/d1"))
        d2 = self.try_create_doc(self.get_personal_item_path("a/d2"))
        f1d1 = self.try_create_doc(self.get_personal_item_path("a/f1/d1"))
        _ = self.try_create_doc(self.get_personal_item_path("a/a-b/x_y"))
        _ = self.try_create_doc(self.get_personal_item_path("a/a-b/x-y"))
        _ = self.try_create_doc(self.get_personal_item_path("a/f1/d2"))
        _ = self.try_create_doc(
            self.get_personal_item_path("a/f1/d3"),
            initial_par="""
#- {#t1 plugin=csPlugin}
#- {#t1 plugin=csPlugin}""",
        )
        f2d1 = self.try_create_doc(self.get_personal_item_path("a/f2/d1"))
        f1d1tren = self.try_create_translation(f1d1, "title_en", "en")
        f1d1trsv = self.try_create_translation(f1d1, "title_sv", "sv")
        f1d1tren.document.add_paragraph("hello_en")
        f1d1trsv.document.add_paragraph("hello_sv")

        a = Folder.find_by_path(self.get_personal_item_path("a"))
        a.title = "oldtitle"
        f1 = Folder.find_by_path(self.get_personal_item_path("a/f1"))
        f2 = Folder.find_by_path(self.get_personal_item_path("a/f2"))

        t2g = self.test_user_2.get_personal_group()

        assert f1 is not None and f2 is not None and t2g is not None and a is not None

        grant_access(t2g, f1, AccessType.view)
        grant_access(t2g, f2, AccessType.edit)
        grant_access(t2g, d2, AccessType.teacher)
        db.session.commit()
        d1.document.add_paragraph("hello")
        f2d1.document.add_paragraph("hi")

        self.json_post(
            f"/copy/{a.id}",
            {"destination": self.get_personal_item_path("a/b"), "exclude": None},
            expect_status=403,
            expect_content={"error": "Cannot copy folder inside of itself."},
        )
        self.json_post(
            f"/copy/{a.id}",
            {"destination": self.get_personal_item_path("b"), "exclude": None},
        )
        preview = self.json_post(
            f"/copy/{a.id}/preview",
            {"destination": self.get_personal_item_path("b"), "exclude": ""},
        )
        self.assertEqual(
            {
                "dest_exists": True,
                "preview": [
                    {"from": "users/test-user-1/a/d1", "to": "users/test-user-1/b/d1"},
                    {"from": "users/test-user-1/a/d2", "to": "users/test-user-1/b/d2"},
                    {"from": "users/test-user-1/a/f1", "to": "users/test-user-1/b/f1"},
                    {
                        "from": "users/test-user-1/a/f1/d1",
                        "to": "users/test-user-1/b/f1/d1",
                    },
                    {
                        "from": "users/test-user-1/a/f1/d2",
                        "to": "users/test-user-1/b/f1/d2",
                    },
                    {
                        "from": "users/test-user-1/a/f1/d3",
                        "to": "users/test-user-1/b/f1/d3",
                    },
                    {
                        "from": "users/test-user-1/a/a-b",
                        "to": "users/test-user-1/b/a-b",
                    },
                    {
                        "from": "users/test-user-1/a/a-b/x_y",
                        "to": "users/test-user-1/b/a-b/x_y",
                    },
                    {
                        "from": "users/test-user-1/a/a-b/x-y",
                        "to": "users/test-user-1/b/a-b/x-y",
                    },
                    {"from": "users/test-user-1/a/f2", "to": "users/test-user-1/b/f2"},
                    {
                        "from": "users/test-user-1/a/f2/d1",
                        "to": "users/test-user-1/b/f2/d1",
                    },
                ],
            },
            preview,
        )
        preview = self.json_post(
            f"/copy/{a.id}/preview",
            {"destination": self.get_personal_item_path("b"), "exclude": "d1"},
        )
        self.assertEqual(
            {
                "dest_exists": True,
                "preview": [
                    {"from": "users/test-user-1/a/d2", "to": "users/test-user-1/b/d2"},
                    {"from": "users/test-user-1/a/f1", "to": "users/test-user-1/b/f1"},
                    {
                        "from": "users/test-user-1/a/f1/d2",
                        "to": "users/test-user-1/b/f1/d2",
                    },
                    {
                        "from": "users/test-user-1/a/f1/d3",
                        "to": "users/test-user-1/b/f1/d3",
                    },
                    {
                        "from": "users/test-user-1/a/a-b",
                        "to": "users/test-user-1/b/a-b",
                    },
                    {
                        "from": "users/test-user-1/a/a-b/x_y",
                        "to": "users/test-user-1/b/a-b/x_y",
                    },
                    {
                        "from": "users/test-user-1/a/a-b/x-y",
                        "to": "users/test-user-1/b/a-b/x-y",
                    },
                    {"from": "users/test-user-1/a/f2", "to": "users/test-user-1/b/f2"},
                ],
            },
            preview,
        )
        b = Folder.find_by_path(self.get_personal_item_path("b"))
        assert b is not None
        self.assertEqual("b", b.title)
        d1c = DocEntry.try_find_by_path(self.get_personal_item_path("b/d1"))
        d2c = DocEntry.try_find_by_path(self.get_personal_item_path("b/d2"))
        d2 = DocEntry.try_find_by_path(self.get_personal_item_path("a/d2"))
        f1d1c = DocEntry.try_find_by_path(self.get_personal_item_path("b/f1/d1"))
        f2d1c = DocEntry.try_find_by_path(self.get_personal_item_path("b/f2/d1"))
        f1c = Folder.find_by_path(self.get_personal_item_path("b/f1"))
        f2c = Folder.find_by_path(self.get_personal_item_path("b/f2"))
        t1g = self.test_user_1.get_personal_group()
        assert f1c is not None and f2c is not None and t1g is not None
        f1c_block = f1c.block
        assert f1c_block is not None
        f2c_block = f2c.block
        assert f2c_block is not None

        # noinspection DuplicatedCode
        self.assertEqual(
            {
                (f1c.id, t1g.id, AccessType.owner.value),
                (f1c.id, t2g.id, AccessType.view.value),
            },
            {
                (access.block_id, access.usergroup_id, access.type)
                for access in f1c_block.accesses.values()
            },
        )
        self.assertEqual(
            {
                (f2c.id, t1g.id, AccessType.owner.value),
                (f2c.id, t2g.id, AccessType.edit.value),
            },
            {
                (access.block_id, access.usergroup_id, access.type)
                for access in f2c_block.accesses.values()
            },
        )
        self.assertEqual(
            {
                (d2c.id, t1g.id, AccessType.owner.value),
                (d2c.id, t2g.id, AccessType.teacher.value),
            },
            {
                (access.block_id, access.usergroup_id, access.type)
                for access in d2c.block.accesses.values()
            },
        )
        self.assertEqual(
            {
                (d2.id, t1g.id, AccessType.owner.value),
                (d2.id, t2g.id, AccessType.teacher.value),
            },
            {
                (access.block_id, access.usergroup_id, access.type)
                for access in d2.block.accesses.values()
            },
        )
        trs = sorted(f1d1c.translations, key=lambda tr: tr.lang_id)
        self.assertEqual(["", "en", "sv"], [tr.lang_id for tr in trs])
        self.assertEqual(
            ["document 1", "title_en", "title_sv"], [tr.title for tr in trs]
        )
        self.assertEqual(
            ["hello"], [p.get_markdown() for p in d1c.document.get_paragraphs()]
        )
        self.assertEqual(
            ["hi"], [p.get_markdown() for p in f2d1c.document.get_paragraphs()]
        )
        self.assertEqual(
            ["hello_en"], [p.get_markdown() for p in trs[1].document.get_paragraphs()]
        )
        self.assertEqual(
            ["hello_sv"], [p.get_markdown() for p in trs[2].document.get_paragraphs()]
        )
        f1d1 = DocEntry.find_by_id(f1d1.id)
        assert f1d1 is not None

        self.assertFalse(
            {tr.id for tr in f1d1.translations} & {tr.id for tr in f1d1c.translations}
        )

        self.json_post(
            f"/copy/{a.id}",
            {"destination": self.get_personal_item_path("b"), "exclude": None},
            expect_status=403,
        )

    def test_copy_to_existing(self):
        self.login_test2()
        _d1 = self.try_create_doc(self.get_personal_item_path("a/d1"))
        _d2 = self.try_create_doc(self.get_personal_item_path("a/d2"))
        _f1d1 = self.try_create_doc(self.get_personal_item_path("a/f1/d1"))
        a = Folder.find_by_path(self.get_personal_item_path("a"))
        assert a is not None
        preview = self.json_post(
            f"/copy/{a.id}/preview",
            {"destination": self.get_personal_item_path("b"), "exclude": ""},
        )
        self.assertEqual(
            {
                "dest_exists": False,
                "preview": [
                    {"from": "users/test-user-2/a/d1", "to": "users/test-user-2/b/d1"},
                    {"from": "users/test-user-2/a/d2", "to": "users/test-user-2/b/d2"},
                    {"from": "users/test-user-2/a/f1", "to": "users/test-user-2/b/f1"},
                    {
                        "from": "users/test-user-2/a/f1/d1",
                        "to": "users/test-user-2/b/f1/d1",
                    },
                ],
            },
            preview,
        )

        _d1 = self.try_create_doc(self.get_personal_item_path("b/x1"))
        _d2 = self.try_create_doc(self.get_personal_item_path("b/x2"))
        _f1d1 = self.try_create_doc(self.get_personal_item_path("b/f1/x1"))

        preview = self.json_post(
            f"/copy/{a.id}/preview",
            {"destination": self.get_personal_item_path("b"), "exclude": ""},
        )
        self.assertEqual(
            {
                "dest_exists": True,
                "preview": [
                    {"from": "users/test-user-2/a/d1", "to": "users/test-user-2/b/d1"},
                    {"from": "users/test-user-2/a/d2", "to": "users/test-user-2/b/d2"},
                    {"from": "users/test-user-2/a/f1", "to": "users/test-user-2/b/f1"},
                    {
                        "from": "users/test-user-2/a/f1/d1",
                        "to": "users/test-user-2/b/f1/d1",
                    },
                ],
            },
            preview,
        )
        _preview = self.json_post(
            f"/copy/{a.id}",
            {"destination": self.get_personal_item_path("b"), "exclude": ""},
        )
        _preview = self.json_post(
            f"/copy/{a.id}",
            {"destination": self.get_personal_item_path("b"), "exclude": ""},
            expect_content="Document already exists at path users/test-user-2/b/d1",
            expect_status=403,
        )

    def test_copy_permission(self):
        self.login_test1()
        _d = self.try_create_doc(self.get_personal_item_path("perm/a"))
        d = self.try_create_doc(self.get_personal_item_path("perm/b"))
        f = d.parent
        # self.test_user_2.grant_access(f, AccessType.view)
        db.session.commit()
        self.login_test2()
        self.json_post(
            f"/copy/{f.id}",
            {"destination": self.get_personal_item_path("perm"), "exclude": ""},
            expect_content="Missing view access to folder users/test-user-1/perm",
            expect_status=403,
        )
        self.test_user_2.grant_access(f, AccessType.view)
        db.session.commit()
        # The folder can be copied, but none of its documents allow copying, so
        # no documents are copied; only the folder is created.
        self.json_post(
            f"/copy/{f.id}",
            {"destination": self.get_personal_item_path("perm"), "exclude": ""},
            expect_status=200,
        )
        self.login_test1()
        d = DocEntry.try_find_by_path(self.get_personal_item_path("perm/a"))
        self.test_user_2.grant_access(d, AccessType.copy)
        db.session.commit()
        d = DocEntry.try_find_by_path(self.get_personal_item_path("perm/b"))
        self.test_user_2.grant_access(d, AccessType.copy)
        db.session.commit()
        self.login_test2()
        self.json_post(
            f"/copy/{f.id}",
            {"destination": self.get_personal_item_path("perm"), "exclude": ""},
        )

        # Make sure the copier is now the owner, and that the copy right has not been copied.
        d = DocEntry.try_find_by_path(self.get_personal_item_path("perm/b"))
        self.assertEqual(
            {(AccessType.owner, self.test_user_2.get_personal_group())},
            {(a.access_type, a.usergroup) for a in d.block.accesses.values()},
        )

        # Make sure the original rights did not change.
        self.login_test1()
        d = DocEntry.try_find_by_path(self.get_personal_item_path("perm/b"))
        self.assertEqual(
            {
                (AccessType.copy, self.test_user_2.get_personal_group()),
                (AccessType.owner, self.test_user_1.get_personal_group()),
            },
            {(a.access_type, a.usergroup) for a in d.block.accesses.values()},
        )

    def test_copy_permission_options(self):
        self.login_test1()
        d = self.try_create_doc(self.get_personal_item_path("perm_opt/a"))
        f = d.parent
        self.test_user_2.grant_access(d, AccessType.view)
        self.test_user_3.grant_access(
            d, AccessType.view, accessible_to=get_current_time() - timedelta(seconds=1)
        )
        db.session.commit()

        self.json_post(
            f"/copy/{f.id}",
            {
                "destination": self.get_personal_item_path("perm_opt_dest1"),
                "exclude": "",
                "copy_options": {
                    "copy_active_rights": True,
                    "copy_expired_rights": False,
                },
            },
        )
        d = DocEntry.try_find_by_path(self.get_personal_item_path("perm_opt_dest1/a"))
        self.assertEqual(
            {
                (AccessType.view, self.test_user_2.get_personal_group()),
                (AccessType.owner, self.test_user_1.get_personal_group()),
            },
            {(a.access_type, a.usergroup) for a in d.block.accesses.values()},
            "Only active rights should be copied",
        )

        self.json_post(
            f"/copy/{f.id}",
            {
                "destination": self.get_personal_item_path("perm_opt_dest2"),
                "exclude": "",
                "copy_options": {
                    "copy_active_rights": False,
                    "copy_expired_rights": True,
                },
            },
        )
        d = DocEntry.try_find_by_path(self.get_personal_item_path("perm_opt_dest2/a"))
        self.assertEqual(
            {
                (AccessType.view, self.test_user_3.get_personal_group()),
                (AccessType.owner, self.test_user_1.get_personal_group()),
            },
            {(a.access_type, a.usergroup) for a in d.block.accesses.values()},
            "Only owner and expired right should be copied",
        )

        self.json_post(
            f"/copy/{f.id}",
            {
                "destination": self.get_personal_item_path("perm_opt_dest3"),
                "exclude": "",
                "copy_options": {
                    "copy_active_rights": False,
                    "copy_expired_rights": False,
                },
            },
        )
        d = DocEntry.try_find_by_path(self.get_personal_item_path("perm_opt_dest3/a"))
        self.assertEqual(
            {
                (AccessType.owner, self.test_user_1.get_personal_group()),
            },
            {(a.access_type, a.usergroup) for a in d.block.accesses.values()},
            "Only owner should have the right to the copied items",
        )

    def test_copy_regression(self):
        self.login_test1()
        _ = self.try_create_doc(self.get_personal_item_path("x/templates/b"))
        f = Folder.find_by_path(self.get_personal_item_path("x"))
        assert f is not None
        self.json_post(
            f"/copy/{f.id}",
            {"destination": self.get_personal_item_path("c"), "exclude": None},
        )

    def test_default_owner_right(self):
        """Exception when an intermediate folder gets a duplicate owner right because of its default rights."""
        self.login_test1()
        self.try_create_doc(self.get_personal_item_path("r/a"))
        f = Folder.find_by_path(self.get_personal_item_path("r"))
        assert f is not None
        dr = get_or_create_default_right_document(f, BlockType.Folder)
        grant_access(self.test_user_1.get_personal_group(), dr, AccessType.owner)
        db.session.commit()
        # Ensure this won't throw an exception.
        self.try_create_doc(self.get_personal_item_path("r/x/b"))

    def test_no_lose_owners_for_templates(self):
        self.login_test1()
        f_path = self.get_personal_item_path("test_no_lose_owners")
        f = self.create_folder(f_path)
        f = Folder.get_by_id(f["id"])
        assert f is not None
        self.test_user_2.grant_access(f, AccessType.owner)
        self.test_user_3.grant_access(f, AccessType.owner)
        db.session.commit()
        f_path = self.get_personal_item_path("test_no_lose_owners/templates")
        f = self.create_folder(f_path)
        f = Folder.get_by_id(f["id"])
        assert f is not None
        f_block = f.block
        assert f_block is not None
        db.session.refresh(f)
        self.assertEqual(3, len(f_block.accesses))


class FolderParentTest(TimRouteTest):
    def test_folder_parents(self):
        self.login_test1()
        fname = self.get_personal_item_path("x/y/z")
        self.create_folder(fname)
        f = Folder.find_by_path(fname)
        assert f is not None
        self.assertEqual(
            ["y", "x", "Test user 1", "users", "All documents"],
            [p.title for p in f.parents_to_root()],
        )
        f = Folder.find_by_path("users")
        assert f is not None
        self.assertEqual(["All documents"], [p.title for p in f.parents_to_root()])

    def test_root_parents(self):
        f = Folder.get_root()
        self.assertEqual([], [p.title for p in f.parents_to_root()])


class FolderContentTest(TimRouteTest):
    def test_folder_content(self):
        self.login_test1()
        d = self.try_create_doc()
        d_id = d.id
        docpath = d.path
        doctitle = d.title
        docname = d.short_name
        folder = self.test_user_1.get_personal_folder()
        folderpath = folder.path
        User.get_anon().grant_access(folder, AccessType.view)
        db.session.commit()
        self.login_test2()
        self.get("/getItems", query_string={"folder": folderpath}, expect_content=[])
        User.get_anon().grant_access(d, AccessType.view)
        db.session.commit()

        response_json = self.get("/getItems", query_string={"folder": folderpath})
        expected_date = response_json[0]["modifiedTimeFull"]
        self.assertEqual(
            response_json,
            [
                {
                    "id": d_id,
                    "isFolder": False,
                    "location": folderpath,
                    "modified": "just now",
                    "modifiedTimeFull": expected_date,
                    "name": docname,
                    "owners": [
                        {
                            "id": self.get_test_user_1_group_id(),
                            "name": self.test_user_1.name,
                        }
                    ],
                    "path": docpath,
                    "public": True,
                    "rights": {
                        "browse_own_answers": True,
                        "can_comment": True,
                        "can_mark_as_read": True,
                        "copy": False,
                        "editable": False,
                        "manage": False,
                        "owner": False,
                        "see_answers": False,
                        "teacher": False,
                    },
                    "title": doctitle,
                    "unpublished": False,
                }
            ],
        )
