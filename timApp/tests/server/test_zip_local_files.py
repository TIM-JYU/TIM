"""Files of a ZIP in the folders of their documents, local.files/<document>."""

import json
import zipfile
from io import BytesIO

from timApp.document.docentry import DocEntry
from timApp.folder.folder import Folder
from timApp.item.zip_attachments import folder_files
from timApp.item.zip_export import ZIP_METADATA_NAME
from timApp.tests.server.test_zip_attachments import PNG, make_zip, uploads
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db

IMAGE = "![k](/images/%%docpath%%/k.png)\n"
OWN_FILE_REASON = "The documents that refer to the file have their own file"
OTHER_FILE_REASON = "The document has another file of this name in TIM"


def pairs(items: list[dict[str, str]]) -> list[tuple[str, str]]:
    """Return the files and documents of a part of an import result.

    :param items: Such as the attached_files of the result.
    :return: Path and document of each, sorted.
    """
    return sorted((item["path"], item["document"]) for item in items)


class ZipLocalFilesTest(TimRouteTest):
    """A file in local.files belongs to the document of its folder."""

    def make_root(self, name: str) -> tuple[int, str]:
        """Make a folder to import to.

        :param name: Name of the folder.
        :return: Its id and TIM path.
        """
        self.login_test1()
        path = self.get_personal_item_path(name)
        return self.create_folder(path)["id"], path

    def send(self, folder_id: int, files: dict[str, bytes | str], **fields) -> dict:
        """Import a ZIP as machine 7.

        :param folder_id: The folder.
        :param files: Content by path.
        :param fields: More fields of the request.
        :return: The result of the import.
        """
        with self.temp_config({"TIM_MACHINE_ID": 7}):
            return self.post(
                f"/unzip/{folder_id}",
                data={"file": (make_zip(files), "t.zip"), **fields},
            )

    def newest(self, path: str, name: str = "k.png") -> bytes:
        """Read the newest file of a name in a document.

        :param path: TIM path of the document.
        :param name: Name of the file.
        :return: Its content.
        """
        return next(f for f in uploads(path) if f.filename == name).data

    def metadata(self, path: str, attachments: list[dict], documents: list[str]) -> str:
        """Make the metadata of a ZIP that comes back to its folder.

        :param path: TIM path of the folder.
        :param attachments: The files: path, id and documents.
        :param documents: Paths of the documents in the ZIP.
        :return: The JSON text.
        """
        return json.dumps(
            {
                "version": 1,
                "source": {"folder": path, "machine_id": 7},
                "items": [{"path": d, "type": "document"} for d in documents],
                "attachments": attachments,
            }
        )

    def test_documents_have_own_files_of_the_same_name(self):
        """Each gets its own, and the file beside them goes to the others."""
        folder_id, path = self.make_root("local-files-own")
        files: dict[str, bytes | str] = {
            "a": IMAGE,
            "b": IMAGE,
            "c": IMAGE,
            "k.png": PNG,
            "local.files/a/k.png": PNG + b"a",
            "local.files/b/k.png": PNG + b"b",
            "sub/d": IMAGE,
            "sub/local.files/d/k.png": PNG + b"d",
        }
        result = self.send(folder_id, files)
        self.assertEqual([], result["skipped"])
        self.assertEqual([], result["missing_files"])
        self.assertEqual([], result["unreferenced_files"])
        self.assertEqual(
            [
                ("k.png", "c"),
                ("local.files/a/k.png", "a"),
                ("local.files/b/k.png", "b"),
                ("sub/local.files/d/k.png", "sub/d"),
            ],
            pairs(result["attached_files"]),
        )
        for name, end in (("a", b"a"), ("b", b"b"), ("c", b""), ("sub/d", b"d")):
            self.assertEqual(PNG + end, self.newest(f"{path}/{name}"))
        # Its folders are not made in TIM.
        self.assertEqual(["sub"], result["created_folders"])
        root = Folder.find_by_path(path)
        assert root is not None
        self.assertEqual(["sub"], [f.short_name for f in root.get_all_folders()])

        result = self.send(folder_id, files)
        self.assertEqual([], result["attached_files"])
        self.assertEqual(4, len(result["unchanged_files"]))

    def test_file_beside_that_nobody_uses(self):
        """If all who refer to it have their own, it is told and not used."""
        folder_id, path = self.make_root("local-files-unused")
        result = self.send(
            folder_id, {"a": IMAGE, "k.png": PNG, "local.files/a/k.png": PNG + b"a"}
        )
        self.assertEqual(["k.png"], [s["path"] for s in result["skipped"]])
        self.assertIn(OWN_FILE_REASON, result["skipped"][0]["reason"])
        self.assertEqual(PNG + b"a", self.newest(f"{path}/a"))
        self.assertIsNone(DocEntry.find_by_path(f"{path}/files"))

    def test_unreferenced_files(self):
        """A file that nothing refers to goes to its document, which is told. In the
        folder of the files document, it goes there, as one beside it."""
        folder_id, path = self.make_root("local-files-unreferenced")
        files: dict[str, bytes | str] = {
            "a": "teksti\n",
            "local.files/a/k.png": PNG,
            # Text is a file too, also without a dot in the name.
            "local.files/a/data.csv": "a;b\n",
            "local.files/a/teksti": "teksti\n",
            # Also what would be a document elsewhere.
            "local.files/a/ohje.md": '#- {id="abcdefghijkl"}\nteksti\n',
            "local.files/files/f.png": PNG + b"f",
        }
        result = self.send(folder_id, files)
        self.assertEqual([], result["skipped"])
        self.assertEqual(["a"], result["created_documents"])
        self.assertEqual(
            [
                ("local.files/a/data.csv", "a"),
                ("local.files/a/k.png", "a"),
                ("local.files/a/ohje.md", "a"),
                ("local.files/a/teksti", "a"),
            ],
            pairs(result["unreferenced_files"]),
        )
        self.assertEqual(PNG + b"f", self.newest(f"{path}/files", "f.png"))
        doc = DocEntry.find_by_path(f"{path}/files")
        assert doc is not None
        self.assertIn("/images/%%docpath%%/f.png", doc.document.export_markdown())
        result = self.send(folder_id, files)
        self.assertEqual([], result["unreferenced_files"])

    def test_bad_places(self):
        """Files with a bad place are told, and the others are imported."""
        folder_id, path = self.make_root("local-files-places")
        self.create_doc(f"{path}/only-in-tim")
        result = self.send(
            folder_id,
            {
                "a": IMAGE,
                "local.files/a/k.png": PNG,
                "local.files/a/": b"",
                "local.files/k.png": PNG,
                "local.files/a/sub/k.png": PNG,
                "local.files/a/kuva 1.png": PNG,
                "local.files/typo/k.png": PNG,
                "local.files/a b/k.png": PNG,
                # Maybe deleted on the other side.
                "local.files/only-in-tim/k.png": PNG,
            },
        )
        reasons = {s["path"]: s["reason"] for s in result["skipped"]}
        place = (
            "A file in local.files must be right in the folder of a document, "
            "as local.files/document/image.png."
        )
        self.assertIn("kuva-1.png", reasons.pop("local.files/a/kuva 1.png"))
        self.assertEqual(
            {
                "local.files/k.png": place,
                "local.files/a/sub/k.png": place,
                "local.files/typo/k.png": "There is no document typo.",
                "local.files/a b/k.png": "There is no document a b.",
                "local.files/only-in-tim/k.png": "There is no document only-in-tim.",
            },
            reasons,
        )
        self.assertEqual(
            [("local.files/a/k.png", "a")], pairs(result["attached_files"])
        )
        self.assertIsNone(DocEntry.find_by_path(f"{path}/typo"))

    def test_missing_file(self):
        """A file of another document is not that of a document."""
        folder_id, _path = self.make_root("local-files-missing")
        result = self.send(
            folder_id, {"a": IMAGE, "b": IMAGE, "local.files/b/k.png": PNG}
        )
        self.assertEqual(
            [("k.png", "a")],
            pairs(result["missing_files"]),
        )

    def test_translation(self):
        """A translation can have files of its own."""
        folder_id, path = self.make_root("local-files-translation")
        doc = self.try_create_doc(f"{path}/a", initial_par="teksti")
        tr = self.try_create_translation(doc, lang="en-US")
        par = tr.document.get_paragraphs()[0]
        tr.document.modify_paragraph(par.get_id(), IMAGE)
        db.session.commit()
        with self.temp_config({"TIM_MACHINE_ID": 7}):
            exported = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            files: dict[str, bytes | str] = {n: zf.read(n) for n in zf.namelist()}
        files["local.files/a[en-US]/k.png"] = PNG
        result = self.send(folder_id, files)
        self.assertEqual([], result["skipped"])
        self.assertEqual([], result["unreferenced_files"])
        self.assertEqual([], result["missing_files"])
        # The file is not missing when only TIM has it.
        del files["local.files/a[en-US]/k.png"]
        files["a[en-US]"] = files["a[en-US]"].replace(b"![k]", b"![uusi]")
        again = self.send(folder_id, files)
        self.assertEqual(["a[en-US]"], again["updated_documents"])
        self.assertEqual([], again["missing_files"])
        self.assertEqual(
            [("local.files/a[en-US]/k.png", "a[en-US]")],
            pairs(result["attached_files"]),
        )

    def test_changed_file_beside_keeps_the_files_of_others(self):
        """A changed file replaces only the file that it was."""
        folder_id, path = self.make_root("local-files-protect")
        self.send(
            folder_id,
            {
                "a": IMAGE,
                "b": IMAGE,
                "c": IMAGE,
                "local.files/a/k.png": PNG,
                "local.files/b/k.png": PNG + b"b",
            },
        )
        # The own file of b is not here, as if it were too large.
        old = uploads(f"{path}/a")[0].id
        listed = [{"path": "k.png", "id": old, "documents": ["a"]}]
        result = self.send(
            folder_id,
            {
                "a": IMAGE,
                "b": IMAGE,
                "c": IMAGE,
                "k.png": PNG + b"new",
                ZIP_METADATA_NAME: self.metadata(path, listed, ["a", "b", "c"]),
            },
        )
        # c had none.
        self.assertEqual(
            [("k.png", "a"), ("k.png", "c")], pairs(result["attached_files"])
        )
        self.assertEqual([("k.png", "b")], pairs(result["skipped"]))
        self.assertIn(OTHER_FILE_REASON, result["skipped"][0]["reason"])
        self.assertEqual(PNG + b"new", self.newest(f"{path}/a"))
        self.assertEqual(PNG + b"b", self.newest(f"{path}/b"))

    def test_changed_shared_file(self):
        """The documents that share a file share also its new version."""
        folder_id, path = self.make_root("local-files-shared")
        docs: dict[str, bytes | str] = {"a": IMAGE, "b": IMAGE}
        self.send(folder_id, {**docs, "k.png": PNG})
        old = uploads(f"{path}/a")[0].id
        self.assertEqual(old, uploads(f"{path}/b")[0].id)
        file = "local.files/a/k.png"
        listed = [{"path": file, "id": old, "documents": ["a", "b"]}]
        docs[ZIP_METADATA_NAME] = self.metadata(path, listed, ["a", "b"])
        result = self.send(folder_id, {**docs, file: PNG})
        self.assertEqual([], result["attached_files"])
        self.assertEqual([], result["skipped"])
        result = self.send(folder_id, {**docs, file: PNG + b"new"})
        self.assertEqual([(file, "a"), (file, "b")], pairs(result["attached_files"]))
        self.assertEqual(PNG + b"new", self.newest(f"{path}/b"))

    def export(self, folder_id: int, exclude: str = "") -> dict[str, bytes]:
        """Export a folder as machine 7.

        :param folder_id: The folder.
        :param exclude: The exclusion pattern.
        :return: Content of the files by path, without the metadata.
        """
        with self.temp_config({"TIM_MACHINE_ID": 7}):
            exported = self.json_post(f"/zip/{folder_id}", {"exclude": exclude})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            return {n: zf.read(n) for n in zf.namelist() if n != ZIP_METADATA_NAME}

    def test_export_of_a_library(self):
        """The files of a files document that is alone are in its folder."""
        folder_id, path = self.make_root("local-files-library")
        self.send(
            folder_id,
            {
                "a": IMAGE,
                "k.png": PNG,
                "irti.png": PNG + b"i",
                "kuvat/1.png": PNG + b"1",
                "kuvat/tim_sync.py": PNG + b"s",
                "kuvat/sub/2.png": PNG + b"2",
            },
        )
        files = {
            "local.files/a/k.png",
            "local.files/files/irti.png",
            "kuvat/1.png",
            # A name that the transfer uses itself.
            "kuvat/local.files/files/tim_sync.py",
            "kuvat/sub/2.png",
        }
        exported = self.export(folder_id)
        documents = {"a", "files", "kuvat/files", "kuvat/sub/files"}
        folders = {"kuvat/", "kuvat/sub/"}
        self.assertEqual(files | documents, exported.keys() - folders)
        # Leaving a document out does not move the files of the others.
        self.assertEqual(
            files - {"local.files/a/k.png"} | documents - {"a"},
            self.export(folder_id, "/a$").keys() - folders,
        )
        self.create_doc(f"{path}/kuvat/teksti")
        self.assertIn("kuvat/local.files/files/1.png", self.export(folder_id))

    def test_manifest_has_the_places_of_an_export(self):
        """The other TIM finds the files of the folder by the same paths."""
        folder_id, path = self.make_root("local-files-manifest")
        self.send(
            folder_id,
            {
                "a": IMAGE,
                "b": IMAGE,
                "k.png": PNG,
                "local.files/b/k.png": PNG + b"b",
                "kuvat/1.png": PNG + b"1",
            },
        )
        folder = Folder.find_by_path(path)
        assert folder is not None
        manifest = folder_files(path, folder.get_all_documents(include_subdirs=True))
        files = {n for n in self.export(folder_id) if n.endswith(".png")}
        self.assertEqual(files, manifest.keys())

    def test_copy_of_a_shared_file(self):
        """A copy of documents that share a file shares its copy, and the file
        is not told to be missing."""
        folder_id, _path = self.make_root("local-files-copy-from")
        self.send(folder_id, {"a": IMAGE, "b": IMAGE, "k.png": PNG})
        with self.temp_config({"TIM_MACHINE_ID": 7}):
            exported = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
            target_id, target = self.make_root("local-files-copy-to")
            result = self.post(
                f"/unzip/{target_id}", data={"file": (BytesIO(exported), "t.zip")}
            )
        self.assertEqual([], result["missing_files"])
        self.assertEqual([], result["skipped"])
        (of_a,), (of_b,) = uploads(f"{target}/a"), uploads(f"{target}/b")
        self.assertEqual((of_a.id, PNG), (of_b.id, of_b.data))

    def test_changed_file_referred_to_by_id(self):
        """The id always gives the old file, so the change is not taken silently."""
        folder_id, path = self.make_root("local-files-id")
        self.send(folder_id, {"a": "teksti\n", "local.files/a/k.png": PNG})
        old = uploads(f"{path}/a")[0].id
        doc = DocEntry.find_by_path(f"{path}/a")
        assert doc is not None
        doc.document.add_text(f"![k](/images/{old}/k.png)")
        db.session.commit()
        file = "local.files/a/k.png"
        listed = [{"path": file, "id": old, "documents": ["a"]}]
        result = self.send(
            folder_id,
            {
                "a": doc.document.export_markdown(),
                file: PNG + b"new",
                ZIP_METADATA_NAME: self.metadata(path, listed, ["a"]),
            },
        )
        self.assertEqual([file], [s["path"] for s in result["skipped"]])
        self.assertIn("refer to it by its id", result["skipped"][0]["reason"])
        self.assertEqual([old], [f.id for f in uploads(f"{path}/a")])
