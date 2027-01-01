"""ZIP transfer with global ids: the ids that the export gives, and items
created with a given id."""

import hashlib
import json
import zipfile
from datetime import datetime
from io import BytesIO
from pathlib import Path
from unittest.mock import patch

from sqlalchemy import delete, func, select

from timApp.auth.accesstype import AccessType
from timApp.auth.auth_models import BlockAccess
from timApp.document.docentry import DocEntry
from timApp.document.document import Document
from timApp.folder.folder import Folder
from timApp.item.block import Block, BlockType, insert_block
from timApp.item.zip_attachments import FILES_MANIFEST_NAME
from timApp.item.zip_export import ZIP_METADATA_NAME
from timApp.item.zip_import import import_zip_result
from timApp.tests.server.test_zip_attachments import PNG, make_zip, uploads
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.dbaccess import get_files_path
from timApp.timdb.sqa import db
from timApp.upload.uploadedfile import UploadedFile
from timApp.util.flask.requesthelper import RouteException

OTHER_MACHINE_ID = 7 * 10**11 + 5
"""An id of machine 7, which the test database does not give."""


class ZipExportIdsTest(TimRouteTest):
    """The ids and creation times that an export writes in its metadata."""

    def try_export_metadata(self, folder_id: int) -> dict:
        """Export a folder and read the metadata of the ZIP.

        :param folder_id: The id of the folder.
        :return: The metadata.
        """
        exported = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            return json.loads(zf.read(ZIP_METADATA_NAME))

    def test_export_writes_ids_and_creation_times(self):
        """Folders, documents and files get their ids and creation times,
        a file the documents it belongs to, and the source its machine."""
        self.login_test1()
        path = self.get_personal_item_path("zip-global-ids")
        root = self.create_folder(path)
        self.post(
            f"/unzip/{root['id']}",
            data={
                "file": (
                    make_zip(
                        {
                            "x/orig": "![k](/images/%%docpath%%/kuva.png)\n",
                            "x/kuva.png": PNG,
                            "y/kopio": "text\n",
                        }
                    ),
                    "t.zip",
                )
            },
        )
        image = uploads(f"{path}/x/orig")[0]
        # A copy of a document shares its files.
        kopio = DocEntry.find_by_path(f"{path}/y/kopio")
        assert kopio is not None
        kopio.block.children.append(image.block)
        db.session.commit()
        x = Folder.find_by_path(f"{path}/x")
        orig = DocEntry.find_by_path(f"{path}/x/orig")
        assert x is not None and orig is not None
        x_block = x.block
        assert x_block is not None
        x_id, x_created, orig_id = x.id, x_block.created, orig.id
        image_block = image.block
        image_id, image_created = image.id, image_block.created

        metadata = self.try_export_metadata(root["id"])
        items = {i["path"]: i for i in metadata["items"]}
        self.assertEqual(root["id"], items[""]["folder_id"])
        self.assertEqual(x_id, items["x"]["folder_id"])
        self.assertEqual(x_created.isoformat(), items["x"]["created"])
        self.assertEqual(orig_id, items["x/orig"]["doc_id"])
        self.assertNotIn("folder_id", items["x/orig"])
        self.assertIn("created", items["x/orig"])
        self.assertEqual(
            [
                {
                    "path": "x/kuva.png",
                    "id": image_id,
                    "created": image_created.isoformat(),
                    "documents": ["x/orig", "y/kopio"],
                }
            ],
            metadata["attachments"],
        )
        # Without a machine id, the ids are not global.
        with self.temp_config({"TIM_MACHINE_ID": -1}):
            self.assertNotIn(
                "machine_id", self.try_export_metadata(root["id"])["source"]
            )
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            metadata = self.try_export_metadata(root["id"])
        self.assertEqual(100, metadata["source"]["machine_id"])


class CreateWithIdTest(TimRouteTest):
    """Items created with a given id, as an import with global ids does."""

    def test_create_with_given_id(self):
        """Blocks, documents, folders and files can be created with a given id."""
        self.login_test1()
        owner = self.test_user_1.get_personal_group()
        path = self.get_personal_item_path("zip-given-ids")
        block = insert_block(BlockType.Folder, "b", None, OTHER_MACHINE_ID)
        self.assertEqual(OTHER_MACHINE_ID, block.id)
        folder = Folder.create(f"{path}/f", owner, block_id=OTHER_MACHINE_ID + 1)
        db.session.flush()
        self.assertEqual(OTHER_MACHINE_ID + 1, folder.id)
        doc = DocEntry.create(f"{path}/d", owner, block_id=OTHER_MACHINE_ID + 2)
        self.assertEqual(OTHER_MACHINE_ID + 2, doc.id)
        self.assertEqual(OTHER_MACHINE_ID + 2, doc.document.doc_id)
        upload = UploadedFile.save_new(
            "a.png", BlockType.Image, file_data=PNG, block_id=OTHER_MACHINE_ID + 3
        )
        self.assertEqual(OTHER_MACHINE_ID + 3, upload.id)
        self.assertTrue(upload.filesystem_path.is_file())
        db.session.commit()
        self.assertEqual(
            "d", db.session.get(Block, OTHER_MACHINE_ID + 2).description.rsplit("/")[-1]
        )
        # A new block still gets an id of its own machine.
        new_block = insert_block(BlockType.Folder, "n")
        db.session.flush()
        self.assertLess(new_block.id, OTHER_MACHINE_ID)

    def test_given_id_must_be_free_and_positive(self):
        """An id that a block has, or that is not positive, is refused."""
        self.login_test1()
        existing = insert_block(BlockType.Folder, "e")
        db.session.flush()
        for block_id in (existing.id, 0, -5):
            with self.assertRaises(ValueError):
                insert_block(BlockType.Folder, "x", None, block_id)


def other_machine_zip(
    files: dict[str, str],
    ids: dict[str, int],
    folder_ids: dict[str, int] | None = None,
    created: str | None = None,
    langs: dict[str, str] | None = None,
) -> BytesIO:
    """Make a ZIP as an export of machine 7 makes it.

    :param files: Text of each document by path.
    :param ids: The doc_id of each document by path.
    :param folder_ids: The folder_id of each folder by path.
    :param created: The creation time of every item, or None for none.
    :param langs: The language of each document by path, if any.
    :return: The ZIP.
    """
    items: list[dict] = [{"path": "", "type": "folder", "title": "root"}]
    for path, folder_id in (folder_ids or {}).items():
        items.append(
            {"path": path, "type": "folder", "title": path, "folder_id": folder_id}
        )
    for path in files:
        items.append(
            {"path": path, "type": "document", "title": path, "doc_id": ids[path]}
        )
        if langs and path in langs:
            items[-1]["lang"] = langs[path]
    metadata = {
        "version": 1,
        "source": {
            "url": "https://other.example",
            "folder": "elsewhere",
            "user": "someone",
            "machine_id": 7,
        },
        "items": items,
    }
    if created is not None:
        for item in items[1:]:
            item["created"] = created
    return make_zip({**files, ZIP_METADATA_NAME: json.dumps(metadata)})


class ZipImportKeepsIdsTest(TimRouteTest):
    """An import from another machine keeps the ids of documents and folders."""

    def try_import(
        self,
        folder_id: int,
        zip_file: BytesIO,
        data_extra: dict[str, str] | None = None,
        **kwargs,
    ) -> dict:
        """Import a ZIP as machine 100.

        :param folder_id: The folder to import into.
        :param zip_file: The ZIP.
        :param data_extra: Other fields of the form, such as copy.
        :param kwargs: Passed to post, such as expect_status.
        :return: The result of the import.
        """
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            return self.post(
                f"/unzip/{folder_id}",
                data={"file": (zip_file, "t.zip"), **(data_extra or {})},
                **kwargs,
            )

    def test_new_items_get_the_ids_of_the_zip(self):
        """New documents and folders get the ids that they have on machine 7."""
        self.login_test1()
        path = self.get_personal_item_path("zip-keep-new")
        root = self.create_folder(path)
        result = self.try_import(
            root["id"],
            other_machine_zip(
                {"a": "A\n", "sub/b": "B\n"},
                {"a": OTHER_MACHINE_ID + 11, "sub/b": OTHER_MACHINE_ID + 13},
                {"sub": OTHER_MACHINE_ID + 12},
            ),
        )
        self.assertEqual(["a", "sub/b"], sorted(result["created_documents"]))
        a = DocEntry.find_by_path(f"{path}/a")
        b = DocEntry.find_by_path(f"{path}/sub/b")
        sub = Folder.find_by_path(f"{path}/sub")
        assert a is not None and b is not None and sub is not None
        self.assertEqual(
            (OTHER_MACHINE_ID + 11, OTHER_MACHINE_ID + 12, OTHER_MACHINE_ID + 13),
            (a.id, sub.id, b.id),
        )
        # A second import of the same ZIP updates the same documents.
        result = self.try_import(
            root["id"],
            other_machine_zip(
                {"a": "A2\n", "sub/b": "B\n"},
                {"a": OTHER_MACHINE_ID + 11, "sub/b": OTHER_MACHINE_ID + 13},
                {"sub": OTHER_MACHINE_ID + 12},
            ),
        )
        self.assertEqual([], result["created_documents"])
        a = DocEntry.find_by_path(f"{path}/a")
        assert a is not None
        self.assertEqual(OTHER_MACHINE_ID + 11, a.id)
        self.assertIn("A2", a.document.export_markdown())

    def test_ids_are_not_kept_from_this_machine_or_without_machine_ids(self):
        """A ZIP of this machine, or an import without a machine id, gives new ids."""
        self.login_test1()
        path = self.get_personal_item_path("zip-keep-not")
        root = self.create_folder(path)
        zip_file = other_machine_zip({"a": "A\n"}, {"a": OTHER_MACHINE_ID + 21})
        with self.temp_config({"TIM_MACHINE_ID": -1}):
            self.post(f"/unzip/{root['id']}", data={"file": (zip_file, "t.zip")})
        a = DocEntry.find_by_path(f"{path}/a")
        assert a is not None
        self.assertNotEqual(OTHER_MACHINE_ID + 21, a.id)
        # A ZIP of this machine, as a copy of a folder of this TIM.
        with self.temp_config({"TIM_MACHINE_ID": 7}):
            self.post(
                f"/unzip/{root['id']}",
                data={
                    "file": (
                        other_machine_zip({"b": "B\n"}, {"b": OTHER_MACHINE_ID + 22}),
                        "t.zip",
                    )
                },
            )
        b = DocEntry.find_by_path(f"{path}/b")
        assert b is not None
        self.assertNotEqual(OTHER_MACHINE_ID + 22, b.id)

    def test_collisions_stop_the_import(self):
        """Another id at the path, or the id elsewhere, stops the import
        before anything is changed."""
        self.login_test1()
        path = self.get_personal_item_path("zip-keep-collide")
        root = self.create_folder(path)
        here = self.try_create_doc(f"{path}/a", initial_par="here")
        outside = self.try_create_doc(self.get_personal_item_path("zip-keep-outside"))
        for ids in (
            {"a": OTHER_MACHINE_ID + 31, "new": OTHER_MACHINE_ID + 32},
            {"a": here.id, "new": outside.id},
        ):
            result = self.try_import(
                root["id"],
                other_machine_zip({"a": "A\n", "new": "N\n"}, ids),
                expect_status=400,
            )
            self.assertIn("Nothing was imported.", result["error"])
            self.assertIsNone(DocEntry.find_by_path(f"{path}/new"))
        a = DocEntry.find_by_path(f"{path}/a")
        assert a is not None
        self.assertIn("here", a.document.export_markdown())

    def test_many_collisions_are_listed_shortly(self):
        """Only the first collisions are listed, so that the advice shows."""
        self.login_test1()
        path = self.get_personal_item_path("zip-keep-many")
        root = self.create_folder(path)
        names = [f"d{i:02}" for i in range(13)]
        for name in names:
            self.try_create_doc(f"{path}/{name}")
        result = self.try_import(
            root["id"],
            other_machine_zip(
                {name: "X\n" for name in names},
                {name: OTHER_MACHINE_ID + 100 + i for i, name in enumerate(names)},
            ),
            expect_status=400,
        )
        error = result["error"]
        self.assertIn("13 documents are on both machines", error)
        self.assertIn("d09, …and 3 more.", error)
        self.assertNotIn("d10", error)
        # The same paths have other ids: a copy would not help.
        self.assertIn("each machine made its own", error)
        self.assertNotIn("Import as a copy", error)
        # Joining different documents would be wrong, so it is advised last.
        self.assertLess(
            error.index("transfer to another folder"),
            error.index("Match the same paths by id"),
        )

    def test_advice_tells_the_copy_option_where_it_is(self):
        """An id elsewhere is advised to be copied: in the upload form with its
        option, elsewhere through the upload form."""
        self.login_test1()
        path = self.get_personal_item_path("zip-keep-advice")
        root = self.create_folder(path)
        outside = self.try_create_doc(self.get_personal_item_path("zip-advice-out"))
        error = self.try_import(
            root["id"],
            other_machine_zip({"a": "A\n"}, {"a": outside.id}),
            expect_status=400,
        )["error"]
        self.assertTrue(error.endswith("choose Import as a copy."))
        self.assertNotIn("each machine made its own", error)
        with (
            self.temp_config({"TIM_MACHINE_ID": 100}),
            self.assertRaises(RouteException) as caught,
        ):
            import_zip_result(
                root["id"], other_machine_zip({"a": "A\n"}, {"a": outside.id})
            )
        self.assertIn("download the ZIP and import it", caught.exception.description)

    def test_same_id_at_another_path_is_a_move(self):
        """A document of the folder at another path in the ZIP is moved there."""
        self.login_test1()
        path = self.get_personal_item_path("zip-keep-move")
        root = self.create_folder(path)
        doc = self.try_create_doc(f"{path}/old", initial_par="moving")
        doc_id = doc.id
        result = self.try_import(
            root["id"], other_machine_zip({"sub/new": "moving\n"}, {"sub/new": doc_id})
        )
        self.assertEqual(["sub/new"], result["moved_documents"])
        self.assertIsNone(DocEntry.find_by_path(f"{path}/old"))
        moved = DocEntry.find_by_path(f"{path}/sub/new")
        assert moved is not None
        self.assertEqual(doc_id, moved.id)

    def try_move(self, root: dict, doc_id: int) -> str:
        """Import a ZIP that has a document of the folder at another path, as
        test user 2, who may not move it.

        :param root: The folder.
        :param doc_id: The id of the document.
        :return: The error of the import.
        """
        self.login_test2()
        error = self.try_import(
            root["id"],
            other_machine_zip({"new": "N\n"}, {"new": doc_id}),
            expect_status=400,
        )["error"]
        self.login_test1()
        return error

    def test_move_needs_the_rights_of_the_manage_page(self):
        """The id of a document gives no right to move it: that needs manage
        access to it and edit access to the folder."""
        self.login_test1()
        path = self.get_personal_item_path("zip-move-rights")
        root = self.create_folder(path)
        doc_id = self.create_doc(f"{path}/old", initial_par="mine").id

        def grant(item_path: str, access: AccessType) -> None:
            """Give test user 2 a right.

            :param item_path: Path of the folder or the document.
            :param access: The right.
            """
            item = Folder.find_by_path(item_path) or DocEntry.find_by_path(item_path)
            assert item is not None
            self.test_user_2.grant_access(item, access)
            db.session.commit()

        grant(path, AccessType.view)
        # The path of a document that the user cannot see is not told.
        error = self.try_move(root, doc_id)
        self.assertIn("do not have the right to move it", error)
        self.assertNotIn(f"{path}/old", error)
        grant(f"{path}/old", AccessType.view)
        self.assertIn(f"{path}/old", self.try_move(root, doc_id))
        # The folder alone is not enough, nor the document alone.
        grant(path, AccessType.edit)
        self.try_move(root, doc_id)
        folder = Folder.find_by_path(path)
        assert folder is not None
        db.session.execute(
            delete(BlockAccess).filter(
                BlockAccess.block_id == folder.id,
                BlockAccess.type == AccessType.edit.value,
            )
        )
        db.session.commit()
        grant(f"{path}/old", AccessType.manage)
        self.try_move(root, doc_id)
        self.assertIsNotNone(DocEntry.find_by_path(f"{path}/old"))
        self.assertIsNone(DocEntry.find_by_path(f"{path}/new"))
        grant(path, AccessType.edit)
        self.login_test2()
        result = self.try_import(
            root["id"], other_machine_zip({"new": "N\n"}, {"new": doc_id})
        )
        self.assertEqual(["new"], result["moved_documents"])

    def test_collision_tells_no_hidden_path(self):
        """The path of a document elsewhere is told only to those who see it."""
        self.login_test1()
        hidden = self.create_doc(self.get_personal_item_path("zip-hidden-name"))
        hidden_id, hidden_path = hidden.id, hidden.path
        self.login_test2()
        root = self.create_folder(self.get_personal_item_path("zip-hidden-asks"))
        self.create_doc(self.get_personal_item_path("zip-hidden-asks/b"))
        for name, extra in (("a", {}), ("b", {"adopt": "true"})):
            with self.subTest(name=name):
                error = self.try_import(
                    root["id"],
                    other_machine_zip({name: "A\n"}, {name: hidden_id}),
                    extra,
                    expect_status=400,
                )["error"]
                self.assertIn(str(hidden_id), error)
                self.assertNotIn(hidden_path, error)

    def test_zip_cannot_take_new_ids_of_this_machine(self):
        """New items never get an id of the range of this machine, nor one that
        no machine gives; the ids of any other machine are kept."""
        self.login_test1()
        path = self.get_personal_item_path("zip-own-range")
        root = self.create_folder(path)
        self.create_doc(f"{path}/tr")
        own, third = 100 * 10**11 + 700, 8 * 10**11 + 700
        names = ("own", "last", "huge", "third", "tr/en")
        ids = (own, 101 * 10**11 - 1, 10**30, third, own + 1)
        source = other_machine_zip(
            {**{name: "text\n" for name in names}, "own": "![](/images/k.png)\n"},
            dict(zip(names, ids)),
            {"sub": own + 2},
            langs={"tr/en": "en"},
        )
        with zipfile.ZipFile(source) as zf:
            files = {name: zf.read(name) for name in zf.namelist()}
        metadata = json.loads(files[ZIP_METADATA_NAME])
        metadata["attachments"] = [
            {"path": "k.png", "id": own + 3, "documents": ["own"]}
        ]
        files[ZIP_METADATA_NAME] = json.dumps(metadata).encode()
        result = self.try_import(
            root["id"], make_zip({**files, "k.png": PNG, "sub/d": "text\n"})
        )
        self.assertLessEqual(
            {"own", "last", "huge", "third", "sub/d"}, set(result["created_documents"])
        )
        self.assertIsNotNone(Folder.find_by_path(f"{path}/sub"))
        in_range = select(Block.id).filter(
            Block.id >= 100 * 10**11, Block.id < 101 * 10**11
        )
        self.assertEqual([], db.session.execute(in_range).scalars().all())
        doc = DocEntry.find_by_path(f"{path}/third")
        assert doc is not None
        self.assertEqual(third, doc.id)

    def test_adoption_cannot_take_new_ids_of_this_machine(self):
        """A document here does not get an unused id of this machine either."""
        self.login_test1()
        path = self.get_personal_item_path("zip-own-adopt")
        root = self.create_folder(path)
        doc_id = self.create_doc(f"{path}/a").id
        error = self.try_import(
            root["id"],
            other_machine_zip({"a": "A\n"}, {"a": 100 * 10**11 + 800}),
            {"adopt": "true"},
            expect_status=400,
        )["error"]
        self.assertIn("belongs to this machine", error)
        doc = DocEntry.find_by_path(f"{path}/a")
        assert doc is not None
        self.assertEqual(doc_id, doc.id)

    def test_failed_import_leaves_no_files(self):
        """A new document whose import fails can be imported when the reason is
        gone; files of a deleted document at the id skip only that document."""
        self.login_test1()
        hidden = self.create_doc(self.get_personal_item_path("zip-fail-hidden"))
        hidden_id = hidden.id
        self.login_test2()
        path = self.get_personal_item_path("zip-fail")
        root = self.create_folder(path)
        ids = {"a": OTHER_MACHINE_ID + 801, "b": OTHER_MACHINE_ID + 802}

        def folder_of(name: str) -> Path:
            """Give the folder of a document on the disk.

            :param name: Name of the document.
            :return: The folder.
            """
            return get_files_path() / "docs" / str(ids[name])

        def skipped(text: str) -> list[str]:
            """Import both documents.

            :param text: Text of the document a.
            :return: Paths of the skipped documents.
            """
            result = self.try_import(
                root["id"], other_machine_zip({"a": text, "b": "B\n"}, ids)
            )
            return [item["path"] for item in result["skipped"]]

        reference = f'#- {{r="p" rd="{hidden_id}" rp="x"}}\n'
        self.assertEqual(["a"], skipped(reference))
        self.assertFalse(folder_of("a").exists())
        # As left by an import that was interrupted.
        folder_of("a").mkdir()
        self.assertEqual([], skipped("A\n"))
        a = DocEntry.find_by_path(f"{path}/a")
        assert a is not None
        self.assertEqual(ids["a"], a.id)

        # Files that are not of this import are never removed.
        ids["a"] += 10
        ids["b"] += 10
        root = self.create_folder(f"{path}-2")
        folder_of("a").mkdir()
        (folder_of("a") / "old").write_text("old", encoding="utf-8")
        self.assertEqual(["a"], skipped("A\n"))
        self.assertTrue((folder_of("a") / "old").is_file())
        self.assertIsNotNone(DocEntry.find_by_path(f"{path}-2/b"))

    def test_error_in_saving_leaves_no_files(self):
        """An unexpected error stops the import but leaves no files either."""
        self.login_test1()
        root = self.create_folder(self.get_personal_item_path("zip-save-fail"))
        doc_id = OTHER_MACHINE_ID + 821
        with (
            patch.object(Document, "update", side_effect=OSError("disk full")),
            self.assertRaises(OSError),
        ):
            self.try_import(root["id"], other_machine_zip({"a": "A\n"}, {"a": doc_id}))
        self.assertFalse((get_files_path() / "docs" / str(doc_id)).exists())

    def test_kept_items_keep_their_creation_time(self):
        """Items that keep their ids are created when they were in the other
        TIM; a copy is created now."""
        self.login_test1()
        path = self.get_personal_item_path("zip-keep-created")
        root = self.create_folder(path)
        copy_path = self.get_personal_item_path("zip-keep-created-copy")
        copy_root = self.create_folder(copy_path)
        created = "2020-01-02T03:04:05+00:00"
        args = (
            {"sub/b": "B\n"},
            {"sub/b": OTHER_MACHINE_ID + 61},
            {"sub": OTHER_MACHINE_ID + 62},
            created,
        )
        self.try_import(root["id"], other_machine_zip(*args))
        self.try_import(
            copy_root["id"], other_machine_zip(*args), data_extra={"copy": "true"}
        )
        expected = datetime.fromisoformat(created)
        for base, kept in ((path, True), (copy_path, False)):
            b = DocEntry.find_by_path(f"{base}/sub/b")
            sub = Folder.find_by_path(f"{base}/sub")
            assert b is not None and sub is not None
            sub_block = sub.block
            assert sub_block is not None
            if kept:
                self.assertEqual(expected, b.block.created)
                self.assertEqual(expected, sub_block.created)
            else:
                self.assertGreater(b.block.created, expected)
                self.assertGreater(sub_block.created, expected)

    def test_existing_folder_is_used_whatever_its_id(self):
        """A folder at the path is used, though it has another id than in the ZIP."""
        self.login_test1()
        path = self.get_personal_item_path("zip-keep-folder")
        root = self.create_folder(path)
        sub = self.create_folder(f"{path}/sub")
        self.try_import(
            root["id"],
            other_machine_zip(
                {"sub/b": "B\n"},
                {"sub/b": OTHER_MACHINE_ID + 41},
                {"sub": OTHER_MACHINE_ID + 42},
            ),
        )
        folder = Folder.find_by_path(f"{path}/sub")
        b = DocEntry.find_by_path(f"{path}/sub/b")
        assert folder is not None and b is not None
        self.assertEqual(sub["id"], folder.id)
        self.assertEqual(OTHER_MACHINE_ID + 41, b.id)


class ZipCopyTest(TimRouteTest):
    """A copy gets new ids, and its documents refer to each other."""

    @staticmethod
    def text_of(path: str) -> str:
        """Return the text of a document.

        :param path: TIM path of the document.
        :return: The text.
        """
        doc = DocEntry.find_by_path(path)
        assert doc is not None
        return doc.document.export_markdown()

    def test_copy_in_this_tim_refers_to_the_copy(self):
        """A ZIP of this machine imported elsewhere refers to the copies of
        the documents and files, not to the originals."""
        self.login_test1()
        source = self.get_personal_item_path("zip-copy-source")
        target = self.get_personal_item_path("zip-copy-target")
        root = self.create_folder(source)
        dest = self.create_folder(target)
        self.post(
            f"/unzip/{root['id']}",
            data={
                "file": (
                    make_zip(
                        {"b": "![k](/images/%%docpath%%/kuva.png)\n", "kuva.png": PNG}
                    ),
                    "t.zip",
                )
            },
        )
        b = DocEntry.find_by_path(f"{source}/b")
        assert b is not None
        b_id = b.id
        image_id = uploads(f"{source}/b")[0].id
        a_text = (
            f"[b](/view/{b_id}) ![k](/images/{image_id}/kuva.png)\n\n"
            "``` {plugin=csPlugin}\nfields:\n"
            f" - {b_id}.t1\n```\n"
        )
        self.post(
            f"/unzip/{root['id']}",
            data={"file": (make_zip({"a": a_text}), "t.zip")},
        )
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
            result = self.post(
                f"/unzip/{dest['id']}", data={"file": (BytesIO(exported), "t.zip")}
            )
        self.assertIn("a", result["remapped_documents"])
        copy_b = DocEntry.find_by_path(f"{target}/b")
        assert copy_b is not None
        copy_image = uploads(f"{target}/b")[0].id
        self.assertNotEqual(b_id, copy_b.id)
        self.assertNotEqual(image_id, copy_image)
        text = self.text_of(f"{target}/a")
        self.assertIn(f"/view/{copy_b.id})", text)
        self.assertIn(f"/images/{copy_image}/kuva.png", text)
        self.assertIn(f"- {copy_b.id}.t1", text)
        self.assertNotIn(f"/view/{b_id})", text)
        self.assertNotIn(f"- {b_id}.t1", text)
        # The originals are not changed.
        self.assertIn(f"/view/{b_id})", self.text_of(f"{source}/a"))

    def test_copy_of_a_zip_of_another_machine(self):
        """A ZIP whose ids are here already stops, and as a copy gets new ids."""
        self.login_test1()
        first = self.create_folder(self.get_personal_item_path("zip-copy-first"))
        path = self.get_personal_item_path("zip-copy-second")
        second = self.create_folder(path)
        b_id = OTHER_MACHINE_ID + 51
        files = {"a": f"[b](/view/{b_id})\n", "b": "B\n"}
        ids = {"a": OTHER_MACHINE_ID + 50, "b": b_id}
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            self.post(
                f"/unzip/{first['id']}",
                data={"file": (other_machine_zip(files, ids), "t.zip")},
            )
            result = self.post(
                f"/unzip/{second['id']}",
                data={"file": (other_machine_zip(files, ids), "t.zip")},
                expect_status=400,
            )
            self.assertIn("Import as a copy", result["error"])
            result = self.post(
                f"/unzip/{second['id']}",
                data={"file": (other_machine_zip(files, ids), "t.zip"), "copy": "true"},
            )
        self.assertEqual(["a"], result["remapped_documents"])
        b = DocEntry.find_by_path(f"{path}/b")
        assert b is not None
        self.assertNotEqual(b_id, b.id)
        self.assertIn(f"/view/{b.id})", self.text_of(f"{path}/a"))

    def test_sync_back_changes_no_references(self):
        """A ZIP imported back to where it came from keeps the references."""
        self.login_test1()
        path = self.get_personal_item_path("zip-copy-back")
        root = self.create_folder(path)
        self.post(
            f"/unzip/{root['id']}",
            data={"file": (make_zip({"b": "B\n"}), "t.zip")},
        )
        b = DocEntry.find_by_path(f"{path}/b")
        assert b is not None
        self.post(
            f"/unzip/{root['id']}",
            data={"file": (make_zip({"a": f"[b](/view/{b.id})\n"}), "t.zip")},
        )
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
            result = self.post(
                f"/unzip/{root['id']}", data={"file": (BytesIO(exported), "t.zip")}
            )
        self.assertEqual([], result["remapped_documents"])
        self.assertIn(f"/view/{b.id})", self.text_of(f"{path}/a"))


class FileHereUnderOldNameTest(TimRouteTest):
    """A file that a transfer before machine ids saved as <id>_<name>."""

    def test_left_out_file_gets_the_id_of_the_zip(self):
        """The ZIP leaves the file out, because the same content is here
        under the old name; the import saves it with the id of the ZIP from
        that copy, and the old upload stays."""
        self.login_test1()
        path = self.get_personal_item_path("zip-old-name")
        root = self.create_folder(path)
        file_id = OTHER_MACHINE_ID + 90
        old_name = f"{file_id}_kuva.png"
        files_doc = self.create_doc(f"{path}/files")
        old = UploadedFile.save_new(old_name, BlockType.Image, file_data=PNG)
        old.block.set_owner(self.test_user_1.get_personal_group())
        files_doc.block.children.append(old.block)
        db.session.commit()
        old_id = old.id
        metadata = {
            "version": 1,
            "source": {
                "url": "https://other.example",
                "folder": "elsewhere",
                "user": "someone",
                "machine_id": 7,
            },
            "items": [
                {"path": "", "type": "folder", "title": "root"},
                {
                    "path": "a",
                    "type": "document",
                    "title": "a",
                    "doc_id": OTHER_MACHINE_ID + 91,
                },
            ],
            "attachments": [{"path": old_name, "id": file_id, "documents": ["a"]}],
        }
        manifest = [
            {"path": old_name, "sha1": hashlib.sha1(PNG).hexdigest(), "size": len(PNG)}
        ]
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            self.post(
                f"/unzip/{root['id']}",
                data={
                    "file": (
                        make_zip(
                            {
                                "a": f"![k](/images/{file_id}/kuva.png)\n",
                                FILES_MANIFEST_NAME: json.dumps(manifest),
                                ZIP_METADATA_NAME: json.dumps(metadata),
                            }
                        ),
                        "t.zip",
                    )
                },
            )
        image = UploadedFile.find_by_id(file_id)
        assert image is not None
        self.assertEqual(PNG, image.data)
        self.assertEqual([OTHER_MACHINE_ID + 91], [p.id for p in image.block.parents])
        self.assertIsNotNone(UploadedFile.find_by_id(old_id))
        # The reference finds it by its own name; the small test image goes
        # to the file route, which sends it.
        self.assertEqual("kuva.png", image.filename)
        self.get(f"/files/{file_id}/kuva.png")


class PrivateMachineTest(TimRouteTest):
    """Machine ids that anyone may use: 90000 and up."""

    def try_transfer(
        self,
        own: int,
        source: int,
        doc_id: int,
        file_id: int | None = None,
        **fields: str,
    ) -> tuple[str | None, int | None]:
        """Import a ZIP with one document.

        :param own: The machine id of this TIM.
        :param source: The machine that the ZIP is from.
        :param doc_id: The id of the document in the ZIP.
        :param file_id: The id of a file of the document, or None for no file.
        :param fields: Other fields of the form, such as copy.
        :return: The error, or None, and the id that the document got, or None.
        """
        path = self.get_personal_item_path(f"zip-private-{own}-{source}-{doc_id}")
        folder = Folder.find_by_path(path)
        folder_id = folder.id if folder else self.create_folder(path)["id"]
        metadata: dict = {
            "version": 1,
            "source": {"folder": "elsewhere", "machine_id": source},
            "items": [
                {"path": "a", "type": "document", "title": "a", "doc_id": doc_id}
            ],
        }
        files: dict[str, bytes | str] = {"a": "A\n"}
        if file_id is not None:
            files["kuva.png"] = PNG
            metadata["attachments"] = [
                {"path": "kuva.png", "id": file_id, "documents": ["a"]}
            ]
        files[ZIP_METADATA_NAME] = json.dumps(metadata)
        with self.temp_config({"TIM_MACHINE_ID": own}):
            response = self.post(
                f"/unzip/{folder_id}",
                data={"file": (make_zip(files), "t.zip"), **fields},
                expect_status=None,
                as_response=True,
            )
        db.session.expire_all()
        doc = DocEntry.find_by_path(f"{path}/a")
        return response.get_json().get("error"), doc.id if doc else None

    def test_transfers(self):
        """Private machines keep the ids of all machines, and the others only those
        of each other."""
        self.login_test1()
        private, public = 90001 * 10**11 + 900, OTHER_MACHINE_ID + 900
        for own, source, doc_id, allowed in (
            (100, 7, public, True),
            (90000, 90001, private, True),
            (90000, 7, public + 1, True),
            (100, 90001, private + 1, False),
            (0, 90070, private + 2, False),
            (100, 89999, 89999 * 10**11 + 900, True),
            # The document has gone to the private machine and comes back.
            (100, 90001, public + 2, False),
            # The ZIP tells a false machine.
            (100, 7, private + 3, False),
        ):
            with self.subTest(own=own, source=source, doc_id=doc_id):
                error, found = self.try_transfer(own, source, doc_id)
                if allowed:
                    self.assertEqual((None, doc_id), (error, found))
                else:
                    self.assertIn("90000 or more", error)
                    self.assertIsNone(found)

    def test_id_of_a_file(self):
        """The ids of the files are checked too."""
        self.login_test1()
        error, found = self.try_transfer(
            100, 7, OTHER_MACHINE_ID + 910, 90001 * 10**11 + 910
        )
        self.assertIn("90000 or more", error or "")
        self.assertIsNone(found)

    def test_import_as_a_copy(self):
        """A copy gets new ids, so it is allowed."""
        self.login_test1()
        doc_id = 90001 * 10**11 + 920
        error, found = self.try_transfer(100, 90001, doc_id, copy="true")
        self.assertIsNone(error)
        self.assertIsNotNone(found)
        self.assertNotEqual(doc_id, found)


class NoMachineIdTest(TimRouteTest):
    """A ZIP that has ids but not the machine that gave them."""

    def test_zip_with_ids_but_no_machine_is_refused(self):
        """It is refused before anything changes, also in the TIM that made it."""
        self.login_test1()
        path = self.get_personal_item_path("zip-no-machine")
        root = self.create_folder(path)
        self.create_doc(f"{path}/a", initial_par="A")
        with self.temp_config({"TIM_MACHINE_ID": -1}):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            files = {n: zf.read(n) for n in zf.namelist() if not n.endswith("/")}
        self.assertNotIn("machine_id", json.loads(files[ZIP_METADATA_NAME])["source"])
        files["new"] = b"New\n"
        for machine in (-1, 0, 100):
            with self.subTest(machine=machine), self.temp_config(
                {"TIM_MACHINE_ID": machine}
            ):
                self.post(
                    f"/unzip/{root['id']}",
                    data={"file": (make_zip(files), "t.zip")},
                    expect_status=400,
                    expect_contains="without a machine id",
                    json_key="error",
                )
                self.assertIsNone(DocEntry.find_by_path(f"{path}/new"))

    def test_zip_without_ids_is_imported(self):
        """Files alone, and the metadata of a new folder of tim_sync, are fine."""
        self.login_test1()
        path = self.get_personal_item_path("zip-no-ids")
        root = self.create_folder(path)
        new_folder = {
            "version": 1,
            "source": {"url": "http://localhost", "folder": path, "user": "testuser1"},
            "items": [{"path": "b", "type": "document", "title": "B"}],
        }
        for files in (
            {"a": "A\n"},
            {"b": "B\n", ZIP_METADATA_NAME: json.dumps(new_folder)},
        ):
            self.post(f"/unzip/{root['id']}", data={"file": (make_zip(files), "t.zip")})
        for name in ("a", "b"):
            self.assertIsNotNone(DocEntry.find_by_path(f"{path}/{name}"), name)


class OwnFileNamesTest(TimRouteTest):
    """With machine ids, a file referred to by its id has its own name."""

    def make_folder(
        self, name: str, image_name: str = "kuva.png"
    ) -> tuple[dict, int, int]:
        """Make a folder where a refers to the image of b by id, and the
        folder has another kuva.png of c, referred to by path.

        :param name: Name of the folder.
        :param image_name: Name of the image of b.
        :return: The folder, and the ids of the images of b and c.
        """
        self.login_test1()
        path = self.get_personal_item_path(name)
        root = self.create_folder(path)
        self.post(
            f"/unzip/{root['id']}",
            data={
                "file": (
                    make_zip(
                        {
                            "c": "![k](/images/%%docpath%%/kuva.png)\n",
                            "kuva.png": PNG + b"c",
                            "b": "text\n",
                        }
                    ),
                    "t.zip",
                )
            },
        )
        b = DocEntry.find_by_path(f"{path}/b")
        assert b is not None
        image = UploadedFile.save_new(image_name, BlockType.Image, file_data=PNG)
        image.block.set_owner(self.test_user_1.get_personal_group())
        b.block.children.append(image.block)
        db.session.commit()
        image_id = image.id
        self.post(
            f"/unzip/{root['id']}",
            data={
                "file": (
                    make_zip({"a": f"![k](/images/{image_id}/{image_name})\n"}),
                    "t.zip",
                )
            },
        )
        return root, image_id, uploads(f"{path}/c")[0].id

    def test_names_that_differ_only_in_case(self):
        """KUVA.png and kuva.png are one file in Windows, so the one referred
        to by its id gets another name in the ZIP. A ZIP that comes back
        changes nothing."""
        root, image_id, c_id = self.make_folder("zip-own-names-case", "KUVA.png")
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
            with zipfile.ZipFile(BytesIO(exported)) as zf:
                attachments = json.loads(zf.read(ZIP_METADATA_NAME))["attachments"]
            self.assertEqual(
                {"kuva.png": c_id, f"{image_id}_KUVA.png": image_id},
                {i["path"]: i["id"] for i in attachments},
            )
            blocks = db.session.scalar(select(func.count()).select_from(Block))
            result = self.post(
                f"/unzip/{root['id']}", data={"file": (BytesIO(exported), "t.zip")}
            )
        self.assertEqual([], [s for s in result["skipped"] if "png" in s["path"]])
        self.assertEqual(
            blocks, db.session.scalar(select(func.count()).select_from(Block))
        )

    def test_export_names_and_sync_back(self):
        """The name is <id>_<name> only when another file has it. A ZIP
        that comes back to its folder, as from tim_sync, finds the files
        by their ids, so no copies are made; a changed one is a new version
        by its name."""
        root, image_id, c_id = self.make_folder("zip-own-names")
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            names = set(zf.namelist())
            files = {
                i["path"]: i["id"]
                for i in json.loads(zf.read(ZIP_METADATA_NAME))["attachments"]
            }
        self.assertIn(f"{image_id}_kuva.png", names)
        self.assertEqual({"kuva.png": c_id, f"{image_id}_kuva.png": image_id}, files)
        # The same name is free in another folder.
        self.assertNotIn(f"{image_id}_kuva.png", self.names_without_c(root))

        blocks = db.session.scalar(select(func.count()).select_from(Block))
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            result = self.post(
                f"/unzip/{root['id']}", data={"file": (BytesIO(exported), "t.zip")}
            )
        self.assertEqual([], [s for s in result["skipped"] if "kuva" in s["path"]])
        self.assertEqual(
            blocks, db.session.scalar(select(func.count()).select_from(Block))
        )

        changed = BytesIO()
        with zipfile.ZipFile(BytesIO(exported)) as source, zipfile.ZipFile(
            changed, "w"
        ) as target:
            for info in source.infolist():
                data = source.read(info)
                target.writestr(
                    info, PNG + b"new" if info.filename == "kuva.png" else data
                )
        changed.seek(0)
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            result = self.post(
                f"/unzip/{root['id']}", data={"file": (changed, "t.zip")}
            )
        # c refers to kuva.png by path, so it gets the changed one as new.
        self.assertEqual([], [s for s in result["skipped"] if "kuva" in s["path"]])
        c_images = uploads(self.get_personal_item_path("zip-own-names/c"))
        self.assertEqual(PNG + b"new", c_images[0].data)
        self.assertNotEqual(c_id, c_images[0].id)

    def test_copy_of_renamed_file(self):
        """In a copy, the file named <id>_<name> gets its own name back and
        goes to its document, and the references by id are to the copy."""
        root, image_id, c_id = self.make_folder("zip-own-names-source")
        target = self.get_personal_item_path("zip-own-names-copy")
        dest = self.create_folder(target)
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
            result = self.post(
                f"/unzip/{dest['id']}", data={"file": (BytesIO(exported), "t.zip")}
            )
        self.assertEqual([], result["skipped"])
        (b_image,) = uploads(f"{target}/b")
        (c_image,) = uploads(f"{target}/c")
        self.assertEqual(("kuva.png", PNG), (b_image.filename, b_image.data))
        self.assertEqual(("kuva.png", PNG + b"c"), (c_image.filename, c_image.data))
        self.assertFalse({image_id, c_id} & {b_image.id, c_image.id})
        a = DocEntry.find_by_path(f"{target}/a")
        assert a is not None
        self.assertIn(f"/images/{b_image.id}/kuva.png", a.document.export_markdown())
        # No document of files is made for the file.
        self.assertIsNone(DocEntry.find_by_path(f"{target}/files"))

    def test_changed_renamed_file_is_told(self):
        """A changed file named <id>_<name> is skipped with the reason, as
        nothing refers to that name."""
        root, image_id, _c_id = self.make_folder("zip-own-names-changed")
        name = f"{image_id}_kuva.png"
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
            with zipfile.ZipFile(BytesIO(exported)) as zf:
                files = {n: zf.read(n) for n in zf.namelist() if not n.endswith("/")}
            files[name] = PNG + b"new"
            result = self.post(
                f"/unzip/{root['id']}", data={"file": (make_zip(files), "t.zip")}
            )
        self.assertEqual([name], [s["path"] for s in result["skipped"]])
        self.assertIsNone(
            DocEntry.find_by_path(
                self.get_personal_item_path("zip-own-names-changed/files")
            )
        )

    def names_without_c(self, root: dict) -> set[str]:
        """Export the folder without c, whose kuva.png takes the name.

        :param root: The folder.
        :return: The names in the ZIP.
        """
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": "/c$"})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            names = set(zf.namelist())
        self.assertIn("kuva.png", names)
        return names
