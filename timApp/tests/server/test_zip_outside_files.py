"""Tests for the files of a transfer that belong to documents outside the folder,
and for telling which files did not come."""

import json
import zipfile
from io import BytesIO

from timApp.auth.accesstype import AccessType
from timApp.item.block import Block, BlockType
from timApp.item.zip_attachments import skipped_document_files
from timApp.tests.server.test_zip_attachments import PNG, make_zip, uploads
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.upload.uploadedfile import UploadedFile
from timApp.user.special_group_names import ANONYMOUS_GROUPNAME, LOGGED_IN_GROUPNAME
from timApp.user.usergroup import UserGroup
from timApp.user.userutils import grant_access

METADATA = ".tim-metadata.json"
# The first id of machine 201.
FOREIGN = 20_100_000_000_000


class ZipOutsideFilesTest(TimRouteTest):
    """A course refers by id to a file of a document that is not in it."""

    def make_course(self, name: str, group: str | None) -> tuple[dict, UploadedFile]:
        """Make a folder whose documents a and sub/b use a file of a document
        outside it.

        :param name: Name of the folder.
        :param group: Name of the group that can view the document outside, besides its owner.
        :return: The folder and the file.
        """
        self.login_test1()
        path = self.get_personal_item_path(name)
        root = self.create_folder(path)
        doc = self.create_doc(f"{path}-outside", initial_par="logo")
        image = UploadedFile.save_new(
            "logo.png", BlockType.Image, file_data=PNG + name.encode()
        )
        doc.block.children.append(image.block)
        if group is not None:
            grant_access(UserGroup.get_by_name(group), doc.block, AccessType.view)
        db.session.commit()
        text = f"![k](/images/{image.id}/logo.png)\n"
        archive = {"a": text, "sub/b": text}
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        return root, image

    def export(self, folder_id: int) -> tuple[bytes, dict, set[str]]:
        """Export a folder as machine 100.

        :param folder_id: The folder.
        :return: The ZIP, its metadata and its names.
        """
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            data = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(data)) as zf:
            return data, json.loads(zf.read(METADATA)), set(zf.namelist())

    def test_file_shown_to_all_goes_once_with_the_documents_that_use_it(self):
        for name, group in (
            ("outside-anonymous", ANONYMOUS_GROUPNAME),
            ("outside-logged-in", LOGGED_IN_GROUPNAME),
        ):
            with self.subTest(name=name):
                root, image = self.make_course(name, group)
                _data, metadata, names = self.export(root["id"])
                self.assertEqual(
                    [(f"local.files/a/{image.id}_logo.png", image.id, ["a", "sub/b"])],
                    [
                        (i["path"], i["id"], i["documents"])
                        for i in metadata["attachments"]
                    ],
                )
                self.assertEqual(
                    [f"local.files/a/{image.id}_logo.png"],
                    [n for n in names if n.endswith("logo.png")],
                )
                self.assertNotIn("not_shown_files", metadata)

    def test_file_not_shown_to_all_stays_and_is_told(self):
        """The user may see the file, but maybe not the one who wrote its id
        in the document."""
        root, image = self.make_course("outside-hidden", None)
        data, metadata, names = self.export(root["id"])
        path = f"{image.id}/logo.png"
        self.assertEqual(
            [
                {"path": path, "id": image.id, "document": "a"},
                {"path": path, "id": image.id, "document": "sub/b"},
            ],
            metadata["not_shown_files"],
        )
        self.assertFalse([n for n in names if n.endswith(".png")])

        result = self.import_as_other_machine("outside-hidden-to", data)
        self.assertEqual(
            {("a", path), ("sub/b", path)},
            {(s["document"], s["path"]) for s in result["skipped"]},
        )
        self.assertIn("outside the folder", result["skipped"][0]["reason"])
        self.assertEqual(
            f"https://other.example/files/{FOREIGN + image.id}/logo.png",
            result["skipped"][0]["source_url"],
        )
        # It is told once.
        self.assertEqual([], result["missing_files"])

    def import_as_other_machine(self, name: str, data: bytes) -> dict:
        """Import a ZIP as if its items were made in another TIM.

        :param name: Name of a new folder to import to.
        :param data: The ZIP.
        :return: The result.
        """
        target = self.create_folder(self.get_personal_item_path(name))
        moved = BytesIO()
        with zipfile.ZipFile(BytesIO(data)) as source, zipfile.ZipFile(
            moved, "w"
        ) as out:
            metadata = json.loads(source.read(METADATA))
            metadata["source"].update(
                {"machine_id": 201, "url": "https://other.example"}
            )
            ids: dict[int, int] = {}
            for item in [
                *metadata["items"],
                *metadata.get("attachments", []),
                *metadata.get("not_shown_files", []),
            ]:
                for key in ("id", "doc_id", "folder_id", "block_id"):
                    old = item.get(key)
                    if type(old) is int and old < FOREIGN:
                        item[key] = ids.setdefault(old, FOREIGN + old)
            # An export names a file by its id if its path is taken.
            renamed: dict[str, str] = {}
            for item in metadata.get("attachments", []):
                folder, _, name = item["path"].rpartition("/")
                old = item["id"] - FOREIGN
                if name.startswith(f"{old}_"):
                    new_name = f"{item['id']}_{name.removeprefix(f'{old}_')}"
                    new_path = f"{folder}/{new_name}" if folder else new_name
                    renamed[item["path"]] = item["path"] = new_path
            for info in source.infolist():
                text = source.read(info)
                if info.filename == METADATA:
                    text = json.dumps(metadata).encode()
                elif not info.filename.endswith(".png"):
                    for old, new in ids.items():
                        text = text.replace(
                            f"/images/{old}/".encode(), f"/images/{new}/".encode()
                        )
                out.writestr(renamed.get(info.filename, info.filename), text)
        moved.seek(0)
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            return self.post(f"/unzip/{target['id']}", data={"file": (moved, "t.zip")})

    def test_file_keeps_its_id_in_the_other_tim(self):
        """There it belongs to the documents that use it, so it can be seen."""
        root, image = self.make_course("outside-import", ANONYMOUS_GROUPNAME)
        data, _metadata, _names = self.export(root["id"])
        result = self.import_as_other_machine("outside-import-to", data)
        self.assertEqual([], result["skipped"])
        self.assertEqual([], result["missing_files"])
        for name in ("a", "sub/b"):
            path = self.get_personal_item_path(f"outside-import-to/{name}")
            self.assertEqual(
                [(FOREIGN + image.id, "logo.png", image.data)],
                [(f.id, f.filename, f.data) for f in uploads(path)],
            )
        self.get(f"/files/{FOREIGN + image.id}/logo.png", expect_status=200)

    def test_zip_that_comes_back_makes_no_copy(self):
        root, image = self.make_course("outside-back", ANONYMOUS_GROUPNAME)
        data, _metadata, _names = self.export(root["id"])
        blocks = db.session.query(Block).count()
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            result = self.post(
                f"/unzip/{root['id']}", data={"file": (BytesIO(data), "t.zip")}
            )
        self.assertEqual([], result["skipped"])
        self.assertEqual(blocks, db.session.query(Block).count())
        path = self.get_personal_item_path("outside-back/a")
        self.assertEqual([image.id], [f.id for f in uploads(path)])

    def test_only_a_file_shown_to_all_is_sent_alone(self):
        """A key of the folder gives no other files of its user."""
        for name, group, status in (
            ("outside-alone", ANONYMOUS_GROUPNAME, 200),
            ("outside-alone-hidden", None, 403),
        ):
            with self.subTest(name=name):
                _root, image = self.make_course(name, group)
                folder = self.get_personal_item_path(name)
                key = self.json_post(
                    "/settings/personalApiKeys",
                    {"name": name, "pin": "test", "target": folder},
                )["key"]
                self.post(
                    "/api/zip-transfer/file",
                    data={
                        "username": "testuser1",
                        "key": key,
                        "pin": "test",
                        "folder": folder,
                        "id": str(image.id),
                    },
                    expect_status=status,
                )

    def test_files_of_a_skipped_document(self):
        """A file that another document got is not told; the others are told
        once for each document that was skipped."""
        left: list[tuple[int | str, str, str]] = [
            (1, "x/broken", "1_img.png"),
            (1, "x/broken", "x/1_img.png"),
            (2, "x/broken", "2_img.png"),
            (2, "x/broken", "x/2_img.png"),
            ("n.png", "other", "n.png"),
        ]
        self.assertEqual(
            [("2_img.png", "x/broken"), ("n.png", "other")],
            [
                (item["path"], item["document"])
                for item in skipped_document_files(left, {1})
            ],
        )

    def test_large_file_is_not_told_twice(self):
        """A file left out for its size is not listed as missing too, and the
        list tells why a file is missing."""
        self.login_test1()
        path = self.get_personal_item_path("outside-large")
        root = self.create_folder(path)
        archive = {
            "a": "![k](/images/%%docpath%%/iso.png) ![p](/images/%%docpath%%/pois.png)"
            f" ![e](/images/{path}/none/x.png)\n",
            "iso.png": PNG * 40,
        }
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        with self.temp_config({"ZIP_TRANSFER_MAX_FILE_SIZE": 100}):
            data, _metadata, _names = self.export(root["id"])
        result = self.import_as_other_machine("outside-large-to", data)
        # The reason is the same for all such files, and the size is beside it.
        self.assertEqual(
            [("local.files/a/iso.png", len(PNG * 40))],
            [(s["path"], s["size"]) for s in result["skipped"]],
        )
        self.assertNotIn("MB", result["skipped"][0]["reason"])
        # The file can be seen where it came from.
        (large,) = uploads(f"{path}/a")
        self.assertEqual(
            f"https://other.example/files/{large.id}/iso.png",
            result["skipped"][0]["source_url"],
        )
        self.assertEqual(["pois.png"], [m["path"] for m in result["missing_files"]])
        self.assertIn("a has no file", result["missing_files"][0]["reason"])

    def test_file_of_the_same_path_as_a_document(self):
        """The file is not in the way of the document, and has its own name in
        the other TIM. A ZIP that comes back makes no copy of it."""
        self.login_test1()
        path = self.get_personal_item_path("same-path")
        root = self.create_folder(path)
        archive = {
            "a": "![k](/images/%%docpath%%/k.svg)\n",
            "b": f"![k](/images/{path}/a/k.svg)\n",
            "k.svg": b"<svg></svg>",
        }
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        (image,) = uploads(f"{path}/a")
        self.create_doc(f"{path}/k.svg", initial_par="document")
        data, _metadata, names = self.export(root["id"])
        self.assertTrue({"local.files/a/k.svg", "k.svg"} <= names)

        result = self.import_as_other_machine("same-path-to", data)
        self.assertEqual([], result["skipped"])
        self.assertEqual([], result["missing_files"])
        target = self.get_personal_item_path("same-path-to")
        self.assertEqual(
            [(FOREIGN + image.id, "k.svg", image.data)],
            [(f.id, f.filename, f.data) for f in uploads(f"{target}/a")],
        )

        blocks = db.session.query(Block).count()
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            result = self.post(
                f"/unzip/{root['id']}", data={"file": (BytesIO(data), "t.zip")}
            )
        self.assertEqual([], result["skipped"])
        self.assertEqual(blocks, db.session.query(Block).count())
