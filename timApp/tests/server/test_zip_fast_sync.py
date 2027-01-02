"""Transfers do not repeat the work or send the files of the last transfer."""

import hashlib
import json
import zipfile
from io import BytesIO
from unittest.mock import patch

from timApp.auth.accesstype import AccessType
from timApp.document.docentry import DocEntry
from timApp.document.docparagraph import DocParagraph
from timApp.item.block import Block, BlockType
from timApp.item.zip_attachments import (
    FileInfo,
    UploadIndex,
    file_references,
    files_manifest_json,
    find_known_upload,
    folder_files,
    may_refer_to_file,
    read_files_manifest,
)
from timApp.item.zip_export import FILES_MANIFEST_NAME, ZIP_METADATA_NAME
from timApp.tests.server.test_zip_attachments import PNG
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.tim_app import app
from timApp.timdb.sqa import db
from timApp.upload.uploadedfile import UploadedFile
from timApp.user.usergroup import UserGroup
from timApp.user.userutils import grant_access


class FastSyncTest(TimRouteTest):
    """What a transfer remembers and what it leaves out."""

    def upload(self, name: str, content: bytes, doc_id: int) -> int:
        """Save an image to a document.

        :param name: Name of the image.
        :param content: Content of the image.
        :param doc_id: The document.
        :return: The id of the image.
        """
        image = UploadedFile.save_new(name, BlockType.Image, file_data=content)
        block = db.session.get(Block, doc_id)
        assert block is not None
        block.children.append(image.block)
        db.session.commit()
        return image.id

    def exported_files(self, folder_id: int) -> tuple[set[str], int]:
        """Export a folder.

        :param folder_id: The folder.
        :return: Names of the images in the ZIP, and how many blocks were expanded.
        """
        original = DocParagraph.get_expanded_markdown
        with patch.object(
            DocParagraph, "get_expanded_markdown", autospec=True, side_effect=original
        ) as expand:
            data = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(data)) as zf:
            names = {n.rsplit("/", 1)[-1] for n in zf.namelist() if n.endswith(".png")}
        return names, expand.call_count

    def test_pull_of_named_documents(self):
        """A pull limited to documents brings only them, their translations and
        files, and the folders that were asked, also if the local folder does
        not know what else there is in TIM."""
        self.login_test1()
        path = self.get_personal_item_path("named-pull")
        self.create_folder(path)
        docs = {
            name: self.create_doc(
                f"{path}/{name}", initial_par=f"![](/images/{path}/{name}/k.png)"
            )
            for name in ("a", "ab", "sub/c", "sub/d", "muut/e")
        }
        self.create_translation(docs["a"])
        for name, doc in docs.items():
            self.upload("k.png", PNG + name.encode(), doc.id)
        key = self.json_post(
            "/settings/personalApiKeys", {"name": "n", "pin": "test", "target": path}
        )["key"]
        fields = {"username": "testuser1", "key": key, "pin": "test", "folder": path}
        client = app.test_client()

        def pull(only: str | None, expect_status: int = 200) -> dict[str, str]:
            """Pull the folder.

            :param only: The field only, or None to pull all.
            :param expect_status: The expected status.
            :return: The types of the items by path, and "file" for the images.
            """
            data = fields if only is None else {**fields, "only": only}
            answer = client.post("/api/zip-transfer/pull", data=data)
            self.assertEqual(expect_status, answer.status_code)
            if expect_status != 200:
                return {}
            with zipfile.ZipFile(BytesIO(answer.get_data())) as zf:
                items = json.loads(zf.read(ZIP_METADATA_NAME))["items"]
                images = {n: "file" for n in zf.namelist() if n.endswith(".png")}
            return {i["path"]: i["type"] for i in items if i["path"]} | images

        everything = pull(None)
        self.assertLessEqual({*docs, "sub", "muut", "a[en]"}, everything.keys())
        asked = json.dumps({"documents": ["a"], "folders": ["sub"]})
        result = pull(asked)
        self.assertEqual({"a", "a[en]", "sub", "local.files/a/k.png"}, result.keys())
        # The folder of a named document comes, although it was not asked.
        asked = json.dumps({"documents": ["sub/c"], "folders": []})
        self.assertEqual(
            {"sub", "sub/c", "sub/local.files/c/k.png"}, pull(asked).keys()
        )
        for invalid in ("[", "[]", '{"documents": ["a"]}', '{"documents": 1}'):
            with self.subTest(only=invalid):
                pull(invalid, 400)

    def test_references_are_remembered(self):
        """An unchanged document is not expanded again, but a change in it or
        in its preamble is noticed."""
        self.login_test1()
        path = self.get_personal_item_path("fast-refs")
        folder = self.create_folder(path)
        preamble = self.create_preamble_for(f"{path}/doc")
        doc = self.create_doc(f"{path}/doc", initial_par="![](%%kuva%%)")
        for name in ("a.png", "b.png", "c.png"):
            self.upload(name, PNG + name.encode(), doc.id)
        self.set_kuva(preamble, doc.path, "a.png")

        names, first = self.exported_files(folder["id"])
        self.assertEqual({"a.png"}, names)
        self.assertGreater(first, 0)
        self.assertEqual(({"a.png"}, 0), self.exported_files(folder["id"]))

        self.set_kuva(preamble, doc.path, "b.png")
        names, again = self.exported_files(folder["id"])
        self.assertEqual({"b.png"}, names)
        self.assertGreater(again, 0)
        self.assertEqual(({"b.png"}, 0), self.exported_files(folder["id"]))

        doc = DocEntry.find_by_path(doc.path)
        assert doc is not None
        doc.document.add_paragraph("![](/images/%%docpath%%/c.png)")
        self.assertEqual({"b.png", "c.png"}, self.exported_files(folder["id"])[0])
        self.assertEqual(({"b.png", "c.png"}, 0), self.exported_files(folder["id"]))

    def create_preamble_for(self, path: str) -> int:
        """Make an empty preamble for the folder of a document.

        :param path: TIM path of the document.
        :return: Id of the preamble document.
        """
        folder = path.rsplit("/", 1)[0]
        return self.create_doc(f"{folder}/templates/preambles/preamble").id

    @staticmethod
    def set_kuva(preamble_id: int, doc_path: str, name: str) -> None:
        """Set the macro kuva of the preamble to the address of an image.

        :param preamble_id: The preamble document.
        :param doc_path: TIM path of the document of the image.
        :param name: Name of the image.
        """
        preamble = DocEntry.find_by_id(preamble_id)
        assert preamble is not None
        preamble.document.set_settings(
            {"macros": {"kuva": f"/images/{doc_path}/{name}"}}
        )

    def test_changing_blocks_are_always_expanded(self):
        """Random numbers and the paths of other documents are not remembered."""
        self.login_test1()
        path = self.get_personal_item_path("fast-changing")
        folder = self.create_folder(path)
        other = self.create_doc(f"{path}/other")
        doc = self.create_doc(
            f"{path}/doc",
            initial_par=[
                "![](/images/%%docpath%%/a.png)",
                f"![](/images/%%{other.id}|docpath%%/o.png)",
                f"![](/images/%%{other.id}|docpath%%/o.png)",
                "/images/x/%%noppa[0]%%.png",
            ],
        )
        doc.document.set_settings({"rndmacros": {"noppa": "s3"}})
        self.upload("a.png", PNG + b"a", doc.id)
        self.upload("o.png", PNG + b"o", other.id)
        names, _first = self.exported_files(folder["id"])
        self.assertEqual({"a.png", "o.png"}, names)
        self.assertEqual(({"a.png", "o.png"}, 3), self.exported_files(folder["id"]))

        # Blocks that use a changing value through another macro.
        doc = DocEntry.find_by_id(doc.id)
        assert doc is not None
        doc.document.set_settings(
            {"rndmacros": {"noppa": "s3"}, "macros": {"m": "%%noppa[0]%%"}}
        )
        _names, first = self.exported_files(folder["id"])
        _names, again = self.exported_files(folder["id"])
        self.assertEqual(first, again)

    def test_images_drawn_at_random(self):
        """The images of a random reference are found from a hidden block, which
        the readers do not see. Without it, only the image drawn is found."""
        self.login_test1()
        path = self.get_personal_item_path("fast-drawn")
        folder = self.create_folder(path)
        names = {f"kuva{i}.png" for i in (1, 2, 3)}
        drawn = """#- {rnd="[1,3]"}
![Guess](/images/%%docpath%%/kuva%%rnd[0]%%.png)
"""
        hidden = '#- {visible="false"}\n' + "\n".join(
            f"![](/images/%%docpath%%/{name})" for name in sorted(names)
        )
        doc = self.create_doc(f"{path}/doc")
        for name in names:
            self.upload(name, PNG + name.encode(), doc.id)
        doc.document.add_text(drawn)
        self.assertEqual(1, len(self.exported_files(folder["id"])[0]))
        doc.document.add_text(hidden)
        self.assertEqual(names, self.exported_files(folder["id"])[0])
        self.assertEqual((names, 1), self.exported_files(folder["id"]))

        grant_access(UserGroup.get_logged_in_group(), doc, AccessType.view)
        db.session.commit()
        self.login_test2()
        shown = self.get(doc.url, as_tree=True).cssselect(".par img")
        self.assertEqual(1, len(shown))
        self.assertRegex(shown[0].get("src"), r"/kuva[123]\.png$")

    def test_empty_random_macros(self):
        """An empty rndmacros setting does not prevent an export."""
        self.login_test1()
        doc = self.create_doc(initial_par="![](/images/%%docpath%%/a.png)")
        doc.document.set_settings({"rndmacros": None})
        with self.app_ctx():
            found = file_references(doc, may_refer_to_file)
        self.assertEqual([("", doc.path, "a.png")], found.by_path)

    def test_broken_cache_file(self):
        """The references are found again if the file of them is broken."""
        self.login_test1()
        doc = self.create_doc(initial_par="![](/images/%%docpath%%/a.png)")
        with self.app_ctx():
            first = file_references(doc, may_refer_to_file)
            self.assertEqual([("", doc.path, "a.png")], first.by_path)
            for data in ("", "[]", '{"key": 1}', '{"blocks": 3}'):
                with patch(
                    "timApp.item.reference_cache.Path.read_text", return_value=data
                ):
                    self.assertEqual(first, file_references(doc, may_refer_to_file))

    def app_ctx(self):
        """Return a request context, as macros need the session.

        :return: The context manager.
        """
        return self.client.application.test_request_context("/")

    def test_files_are_known_by_id(self):
        """Images with the same name are not sent again."""
        self.login_test1()
        path = self.get_personal_item_path("fast-ids")
        folder = self.create_folder(path)
        doc = self.create_doc(f"{path}/doc")
        ids = [self.upload("image.png", PNG + bytes([i]), doc.id) for i in range(3)]
        entry = DocEntry.find_by_id(doc.id)
        assert entry is not None
        for i in ids:
            entry.document.add_paragraph(f"![](/images/{i}/image.png)")
        manifest = folder_files(path, [entry])
        self.assertEqual(set(ids), {info.id for info in manifest.values()})
        text = files_manifest_json(manifest)
        self.assertEqual(manifest, read_files_manifest(json.loads(text)))

        user, other = self.test_user_1, self.test_user_2
        digest = hashlib.sha1(PNG + bytes([0])).hexdigest()
        info = FileInfo(digest, len(PNG) + 1, ids[0])
        elsewhere = "x/anything.png"

        def known(file: FileInfo, who=user) -> int | None:
            """Find a file of another path in TIM.

            :param file: The file of the other side.
            :param who: The user who transfers.
            :return: Id of the file here, or None.
            """
            block = find_known_upload(path, elsewhere, file, who, UploadIndex(path))
            return block.id if block is not None else None

        self.assertEqual(ids[0], known(info))
        self.assertIsNone(known(info, other), "the user cannot see the document")
        self.assertIsNone(known(info._replace(id=ids[1])), "another content")
        self.assertIsNone(known(info._replace(id=doc.id)), "not a file")
        self.assertIsNone(known(info._replace(id=None)))
        outside = self.create_doc()
        outside_id = self.upload("image.png", PNG + bytes([0]), outside.id)
        self.assertIsNone(known(info._replace(id=outside_id)), "outside the folder")
        translation = self.create_translation(entry)
        of_translation = self.upload("image.png", PNG + bytes([0]), translation.id)
        self.assertEqual(of_translation, known(info._replace(id=of_translation)))

        created = self.json_post(
            "/settings/personalApiKeys",
            {"name": "fast", "pin": "test", "target": path},
        )

        def pull(files: str) -> tuple[int, int, int]:
            """Pull the folder as another TIM that has files.

            :param files: Manifest of the files of the other TIM.
            :return: How many images are in the ZIP, are told to be known and
                are in the metadata.
            """
            data = self.post(
                "/api/zip-transfer/pull",
                data={
                    "username": user.name,
                    "key": created["key"],
                    "pin": "test",
                    "folder": path,
                    "files": files,
                    "list_known": "true",
                },
            )
            with zipfile.ZipFile(BytesIO(data)) as zf:
                names = zf.namelist()
                listed = (
                    json.loads(zf.read(FILES_MANIFEST_NAME))
                    if FILES_MANIFEST_NAME in names
                    else []
                )
                told = json.loads(zf.read(ZIP_METADATA_NAME))["attachments"]
            return sum(n.endswith(".png") for n in names), len(listed), len(told)

        # One TIM has the files; that does not keep them from the next TIM.
        self.assertEqual((0, 3, 3), pull(text))
        self.assertEqual((3, 0, 3), pull("[]"))
        self.assertEqual((0, 3, 3), pull(text))
        self.assertEqual(folder["id"], entry.parent.id)

    def test_invalid_ids_in_a_manifest(self):
        item = {"path": "a.png", "sha1": "0" * 40, "size": 1}
        for file_id in (0, -1, "1", True, 10**30):
            with self.assertRaises(ValueError):
                read_files_manifest([{**item, "id": file_id}])
