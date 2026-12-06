import json
import struct
import zipfile
from datetime import datetime, timedelta, timezone
from io import BytesIO

from sqlalchemy import event

from timApp.auth.accesstype import AccessType
from timApp.document.docentry import DocEntry
from timApp.folder.folder import Folder
from timApp.item.block import BlockType
from timApp.item.manage import ZIP_METADATA_NAME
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

        self.assertEqual(stmts, 13)


class FolderCopyTest(TimRouteTest):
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
            self.assertEqual(
                {"", "sub", "sub/doc", "hidden", "hidden/doc"}, set(items)
            )
            self.assertEqual("folder", items[""]["type"])
            self.assertEqual("document", items["sub/doc"]["type"])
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
            self.assertTrue(
                any(r["type"] == "owner" for r in items[""]["rights"])
            )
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
