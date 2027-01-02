"""The places of files in a local folder that tim_sync synchronizes."""

import io
import json
import os
import re
import tempfile
from contextlib import redirect_stdout
from pathlib import Path

from timApp.document.docentry import DocEntry
from timApp.item import tim_sync
from timApp.item.block import BlockType
from timApp.tests.server import test_zip_push
from timApp.tests.server.test_zip_attachments import PNG, uploads
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.upload.uploadedfile import UploadedFile

IMAGE = "![k](/images/%%docpath%%/k.png)\n"


class SyncFilesTest(TimRouteTest):
    """A file stays where it is in the local folder, whatever its place in TIM."""

    def setUp(self) -> None:
        """Makes a folder in TIM and a local one, and serves this TIM over HTTP."""
        super().setUp()
        self.login_test1()
        name = self._testMethodName
        self.path = self.get_personal_item_path(f"{name}")
        self.create_folder(self.path)
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": name,
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]
        server, thread, remote = test_zip_push.ZipPushTest.start_remote(self.path, key)
        self.addCleanup(server.server_close)
        self.addCleanup(thread.join)
        self.addCleanup(server.shutdown)
        self.config = {
            k: remote[k] for k in ("url", "folder", "username", "key", "pin")
        }
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)
        self.printed = ""

    def write(self, files: dict[str, bytes | str]) -> None:
        """Write local files.

        :param files: Content by relative path.
        """
        for name, content in files.items():
            path = self.root / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(content.encode() if isinstance(content, str) else content)

    def add_to_tim(self, name: str, data: bytes, file_name: str = "k.png") -> int:
        """Attach a file to a document in TIM, making the document if needed.

        :param name: Name of the document.
        :param data: Content of the file.
        :param file_name: Name of the file.
        :return: Id of the file.
        """
        doc = DocEntry.find_by_path(f"{self.path}/{name}")
        if doc is None:
            doc = self.create_doc(f"{self.path}/{name}", initial_par=IMAGE)
        file = UploadedFile.save_new(file_name, BlockType.Image, file_data=data)
        file.block.set_owner(self.test_user_1.get_personal_group())
        doc.block.children.append(file.block)
        db.session.commit()
        return file.id

    def sync(self, pull: bool = False, **options) -> None:
        """Synchronize, and check that the next sync moves nothing.

        :param pull: Whether to only pull.
        :param options: Options of do_sync or do_pull.
        """
        with redirect_stdout(io.StringIO()) as out:
            run = tim_sync.do_pull if pull else tim_sync.do_sync
            run(self.root, self.config, **options)
        self.printed = out.getvalue()
        db.session.expire_all()

    def sync_twice(self, **options) -> None:
        """Synchronize, and check that the next sync moves nothing.

        :param options: As in sync.
        """
        self.sync(**options)
        first, files = self.printed, self.files()
        self.sync()
        self.assertIn("Pull completed: 0 files", self.printed)
        self.assertNotIn(" -> ", self.printed)
        self.assertNotIn("kipped:", self.printed)
        self.assertEqual(files, self.files())
        self.printed = first

    def files(self) -> dict[str, bytes]:
        """Read the local images.

        :return: Content by relative path, without the hidden folders.
        """
        return {
            path.relative_to(self.root).as_posix(): path.read_bytes()
            for path in self.root.rglob("*.png")
            if not path.relative_to(self.root).as_posix().startswith(".")
        }

    def newest(self, name: str) -> bytes:
        """Read the newest file of a document in TIM.

        :param name: Name of the document.
        :return: The content.
        """
        return uploads(f"{self.path}/{name}")[0].data

    def test_folders(self) -> None:
        """A new local folder is as in the ZIP, and a change stays in its place."""
        self.add_to_tim("a", PNG + b"a")
        self.add_to_tim("b", PNG + b"b")
        self.sync_twice(pull=True)
        places = {"local.files/a/k.png": PNG + b"a", "local.files/b/k.png": PNG + b"b"}
        self.assertEqual(places, self.files())

        # Both sides change a file.
        self.write({"local.files/a/k.png": PNG + b"a2"})
        self.add_to_tim("b", PNG + b"b2")
        self.sync_twice()
        self.assertEqual(
            {"local.files/a/k.png": PNG + b"a2", "local.files/b/k.png": PNG + b"b2"},
            self.files(),
        )
        self.assertEqual(PNG + b"a2", self.newest("a"))
        # New ones on both sides.
        self.write({"c": IMAGE, "local.files/c/k.png": PNG + b"c", "d": IMAGE})
        self.write({"k.png": PNG + b"d"})
        self.add_to_tim("e", PNG + b"e")
        self.sync_twice()
        files = self.files()
        self.assertEqual(PNG + b"d", files["k.png"])
        self.assertEqual(PNG + b"e", files["local.files/e/k.png"])
        self.assertEqual((PNG + b"c", PNG + b"d"), (self.newest("c"), self.newest("d")))

    def test_flat(self) -> None:
        """Files beside the documents stay there; only one that has no room goes
        to the folder of its document."""
        self.write({"a": IMAGE, "b": IMAGE, "k.png": PNG})
        self.sync_twice()
        self.assertEqual({"k.png": PNG}, self.files())

        self.add_to_tim("c", PNG + b"c")
        self.add_to_tim("a", PNG + b"n", "uusi.png")
        doc = DocEntry.find_by_path(f"{self.path}/a")
        assert doc is not None
        doc.document.add_text("![u](/images/%%docpath%%/uusi.png)")
        db.session.commit()
        self.sync_twice()
        expected = {
            "k.png": PNG,
            "uusi.png": PNG + b"n",
            "local.files/c/k.png": PNG + b"c",
        }
        self.assertEqual(expected, self.files())

        # The file beside goes to those that had it, and not to c.
        self.write({"k.png": PNG + b"2"})
        self.sync_twice()
        self.assertEqual({**expected, "k.png": PNG + b"2"}, self.files())
        self.assertEqual(
            [PNG + b"2", PNG + b"2", PNG + b"c"], [self.newest(n) for n in "abc"]
        )

        # A new version in TIM comes in the place of the old one.
        self.add_to_tim("a", PNG + b"n2", "uusi.png")
        self.sync_twice()
        self.assertEqual(PNG + b"n2", self.files()["uusi.png"])
        self.assertNotIn("local.files/a/uusi.png", self.files())

        # When only a gets a new one, b keeps the file beside.
        self.add_to_tim("a", PNG + b"a")
        self.sync_twice()
        self.assertEqual(PNG + b"a", self.files()["local.files/a/k.png"])
        self.assertEqual(PNG + b"2", self.files()["k.png"])

    def test_same_content_beside(self) -> None:
        """One file beside the documents can be several files in TIM."""
        ids = {self.add_to_tim(name, PNG) for name in ("a", "b")}
        self.write({"a": IMAGE, "b": IMAGE, "k.png": PNG})
        self.sync_twice()
        self.assertEqual({"k.png": PNG}, self.files())
        self.write({"k.png": PNG + b"2"})
        self.sync_twice()
        self.assertEqual({"k.png": PNG + b"2"}, self.files())
        self.assertEqual((PNG + b"2", PNG + b"2"), (self.newest("a"), self.newest("b")))
        self.assertEqual(2, len(ids))

    def test_old_file_of_the_document(self) -> None:
        """When a document that refers to a file by its id gets a newer one of the
        name, the newer one takes the name here too."""
        old = self.add_to_tim("a", PNG + b"old")
        doc = DocEntry.find_by_path(f"{self.path}/a")
        assert doc is not None
        doc.document.add_text(f"![v](/images/{old}/k.png)")
        db.session.commit()
        self.sync_twice(pull=True)
        self.assertEqual({"local.files/a/k.png": PNG + b"old"}, self.files())
        self.add_to_tim("a", PNG + b"new")
        self.sync_twice()
        self.assertEqual(
            {
                "local.files/a/k.png": PNG + b"new",
                f"local.files/a/{old}_k.png": PNG + b"old",
            },
            self.files(),
        )

    def test_file_with_id_in_its_name(self) -> None:
        """A file that got an id to its name, as another one had the name, goes
        to the folder of its document, and not beside that."""
        file_id = self.add_to_tim("b", PNG + b"b")
        self.add_to_tim("a", PNG + b"a")
        self.sync(pull=True)
        # As a pull put them before local.files.
        names = {
            "local.files/a/k.png": "k.png",
            "local.files/b/k.png": f"{file_id}_k.png",
        }
        metadata = tim_sync.read_metadata(self.root)
        del metadata[tim_sync.LAYOUT_KEY]
        for item in metadata["attachments"]:
            os.rename(self.root / item["path"], self.root / names[item["path"]])
            item["path"] = names[item["path"]]
        tim_sync.save_metadata(self.root, metadata)
        self.sync_twice()
        self.assertEqual(
            {"k.png": PNG + b"a", "local.files/b/k.png": PNG + b"b"}, self.files()
        )
        self.assertEqual(
            tim_sync.FLAT, tim_sync.read_metadata(self.root)[tim_sync.LAYOUT_KEY]
        )

    def test_files_of_a_deleted_document(self) -> None:
        """They go to the backup folder with the document, but not those that
        another document uses."""
        self.write({name: IMAGE for name in "abc"})
        self.write({"k.png": PNG, "local.files/c/k.png": PNG + b"c"})
        self.sync()
        # Move the shared file by hand to the folder of a.
        (self.root / "local.files/a").mkdir()
        (self.root / "k.png").rename(self.root / "local.files/a/k.png")
        self.sync_twice()
        self.assertEqual(
            {"local.files/a/k.png": PNG, "local.files/c/k.png": PNG + b"c"},
            self.files(),
        )
        for name in ("a", "c"):
            doc = DocEntry.find_by_path(f"{self.path}/{name}")
            assert doc is not None
            self.delete(f"/documents/{doc.id}")
        db.session.commit()
        self.sync_twice()
        self.assertEqual({"local.files/b/k.png": PNG}, self.files())
        self.assertFalse((self.root / "local.files/c").exists())
        backups = self.root / tim_sync.LOCAL_BACKUP_DIR
        self.assertEqual(
            [PNG + b"c"],
            [p.read_bytes() for p in backups.rglob("local.files/c/k.png")],
        )

    def test_new_translation(self) -> None:
        """A translation started here is like one started in TIM."""
        original = (
            '``` {settings=""}\nmacros:\n  a: b\n```\n'
            "# Heading {#h}\n\ntext\n"
            '#- {area="z"}\n#-\ninside\n#- {area_end="z"}\n'
            '``` {#t plugin="csPlugin"}\ntype: cs\n```\n'
            '``` {atom="true"}\n## One\n\n## Two\n```\n'
        )
        self.write({"a": original, "b.md": original})
        self.sync()
        a = DocEntry.find_by_path(f"{self.path}/a")
        assert a is not None
        self.create_translation(a, lang="en-US")
        self.sync()

        def without_ids(name: str) -> str:
            """Read a local translation without the ids of its own blocks.

            :param name: Path of the file.
            :return: Its lines, attributes in order.
            """
            text = (self.root / name).read_text(encoding="utf-8")
            text = re.sub(r' id="[^"]+"', "", text)
            return re.sub(
                r"\{(.*)}", lambda m: " ".join(sorted(m[1].split())), text
            ).strip()

        with redirect_stdout(io.StringIO()):
            tim_sync.new_translations(self.root, "sv", ["a"])
            tim_sync.new_translations(self.root, "en-US", ["b.md"])
        tim_sync._outside_work.clear()
        tim_sync._work.clear()
        self.assertEqual(without_ids("a[en-US]"), without_ids("a[sv]"))
        # The first block after the settings is translated before sending.
        path = self.root / "b[en-US].md"
        lines = path.read_text(encoding="utf-8").split("\n")
        self.assertTrue(lines[2].startswith("#- {"))
        lines[2] = lines[2].replace("#- ", "# Title ")
        path.write_bytes("\n".join(lines).encode())
        self.sync_twice()
        self.assertEqual(without_ids("a[en-US]"), without_ids("a[sv]"))
        for name, lang in (("a", "sv"), ("b.md", "en-US")):
            doc = DocEntry.find_by_path(f"{self.path}/{name}")
            assert doc is not None
            self.assertIn(lang, [tr.lang_id for tr in doc.translations])
        html = self.get(f"/view/{self.path}/b.md/en-US")
        self.assertIn("Title", html)
        self.assertIn("inside", html)
        self.assertNotIn("Heading", html)

    def test_named_documents(self) -> None:
        """A sync of one document leaves the files of the others alone."""
        self.write({"a": IMAGE, "b": IMAGE, "k.png": PNG})
        self.write({"c": IMAGE, "local.files/c/k.png": PNG + b"c"})
        self.sync_twice()
        before = json.dumps(tim_sync.read_metadata(self.root)["attachments"])
        files = self.files()
        self.addCleanup(tim_sync._outside_work.clear)
        self.addCleanup(tim_sync._work.clear)
        tim_sync.set_work_documents(self.root, ["b"])
        self.sync()
        self.assertEqual(files, self.files())
        tim_sync._outside_work.clear()
        tim_sync._work.clear()
        self.sync_twice()
        self.assertEqual(files, self.files())
        after = json.dumps(tim_sync.read_metadata(self.root)["attachments"])
        self.assertEqual(json.loads(before), json.loads(after))

    def test_ignored_documents(self) -> None:
        """The files of an ignored document are ignored with it on both sides."""
        self.write({".timignore": "/*\n!/moniste*\n"})
        self.write({"moniste": IMAGE, "local.files/moniste/k.png": PNG})
        self.write({"muu": IMAGE, "local.files/muu/k.png": PNG + b"m"})
        self.add_to_tim("moniste2", PNG + b"2")
        self.add_to_tim("tim", PNG + b"t")
        self.sync_twice()
        self.assertEqual(
            {
                "local.files/moniste/k.png": PNG,
                "local.files/moniste2/k.png": PNG + b"2",
                "local.files/muu/k.png": PNG + b"m",
            },
            self.files(),
        )
        self.assertIsNone(DocEntry.find_by_path(f"{self.path}/muu"))

    def test_large_files(self) -> None:
        """Files sent alone go to the same documents as the others would."""
        with self.temp_config({"ZIP_TRANSFER_MAX_FILE_SIZE": 20}):
            self.write({name: IMAGE for name in "abc"})
            self.write({"k.png": PNG * 9, "local.files/c/k.png": PNG * 8})
            self.sync(large_files=True)
            self.sync(large_files=True)
            self.assertEqual(
                [PNG * 9, PNG * 9, PNG * 8], [self.newest(n) for n in "abc"]
            )
            self.assertEqual(
                {"k.png": PNG * 9, "local.files/c/k.png": PNG * 8}, self.files()
            )
            self.write({"local.files/c/k.png": PNG * 7, "k.png": PNG * 6})
            self.sync(large_files=True)
            self.sync(large_files=True)
            self.assertEqual(
                [PNG * 6, PNG * 6, PNG * 7], [self.newest(n) for n in "abc"]
            )
            self.add_to_tim("d", PNG * 5)
            self.sync(large_files=True)
            self.assertEqual(
                {
                    "k.png": PNG * 6,
                    "local.files/c/k.png": PNG * 7,
                    "local.files/d/k.png": PNG * 5,
                },
                self.files(),
            )

    def add_shot(self, number: int) -> int:
        """Add a screenshot to the beginning of document a, referred to by its id.

        :param number: Makes the content of the file differ from the others.
        :return: The id of the file, whose name is always image.png.
        """
        file_id = self.add_to_tim("a", PNG + str(number).encode(), "image.png")
        doc = DocEntry.find_by_path(f"{self.path}/a")
        assert doc is not None
        doc.document.insert_paragraph(
            f"![k](/images/{file_id}/image.png)",
            insert_before_id=doc.document.get_paragraphs()[0].get_id(),
        )
        db.session.commit()
        return file_id

    def test_screenshots(self):
        """Files referred to by id have it in the name, so new ones rename nothing."""
        self.create_doc(f"{self.path}/a", initial_par="No references by name.")
        expected: dict[str, bytes] = {}
        for number in (1, 2, 3):
            file_id = self.add_shot(number)
            expected[f"local.files/a/{file_id}_image.png"] = PNG + str(number).encode()
            self.sync(pull=number == 1)
            self.assertEqual(expected, self.files())
        self.sync_twice()
        self.assertEqual(expected, self.files())

    def test_edited_screenshot(self):
        """A change of a file referred to by its id is not sent, but told."""
        self.create_doc(f"{self.path}/a", initial_par="No references by name.")
        file_id = self.add_shot(1)
        self.sync(pull=True)
        place = f"local.files/a/{file_id}_image.png"
        self.write({place: PNG + b"edited"})
        self.sync()
        self.assertIn(f"Skipped: {place}: The file has changed", self.printed)
        self.assertEqual({place: PNG + b"edited"}, self.files())
        self.assertEqual(PNG + b"1", self.newest("a"))

    def test_old_name_stays(self):
        """A file that is here without its id keeps its name, also when there are new."""
        self.create_doc(f"{self.path}/a", initial_par="No references by name.")
        first = self.add_shot(1)
        self.sync(pull=True)
        old, new = f"local.files/a/{first}_image.png", "image.png"
        (self.root / old).rename(self.root / new)
        metadata_file = self.root / tim_sync.METADATA_FILE
        metadata = json.loads(metadata_file.read_text(encoding="utf-8"))
        metadata["attachments"][0]["path"] = new
        metadata_file.write_text(json.dumps(metadata), encoding="utf-8")
        self.sync_twice()
        self.assertEqual({new: PNG + b"1"}, self.files())

        second = self.add_shot(2)
        self.sync_twice()
        files = self.files()
        self.assertEqual(PNG + b"1", files.pop(new))
        ((place, data),) = files.items()
        self.assertEqual(f"{second}_image.png", place.rsplit("/", 1)[-1])
        self.assertEqual(PNG + b"2", data)

        # The name means the newest file, so that one gets it in the folder of a.
        doc = DocEntry.find_by_path(f"{self.path}/a")
        assert doc is not None
        doc.document.add_paragraph("![k](/images/%%docpath%%/image.png)")
        db.session.commit()
        self.sync_twice()
        self.assertEqual(
            {new: PNG + b"1", "local.files/a/image.png": PNG + b"2"}, self.files()
        )

    def change_layout(self, layout: str) -> None:
        """Move the local files, and check that a sync then moves nothing.

        :param layout: tim_sync.FLAT or tim_sync.FOLDERS.
        """
        with redirect_stdout(io.StringIO()) as out:
            tim_sync.change_layout(self.root, layout)
        moved, files = out.getvalue(), self.files()
        self.sync()
        self.assertIn("Pull completed: 0 files", self.printed)
        self.assertEqual(files, self.files())
        self.printed = moved

    def test_change_layout(self):
        """The files can be moved back and forth, and TIM does not change."""
        first = self.add_to_tim("a", PNG + b"a")
        second = self.add_to_tim("b", PNG + b"b")
        shot = self.add_shot(1)
        self.sync(pull=True)
        folders = self.files()
        name = f"{shot}_image.png"
        self.assertEqual(
            {
                "local.files/a/k.png",
                "local.files/b/k.png",
                f"local.files/a/{name}",
            },
            set(folders),
        )
        self.change_layout(tim_sync.FLAT)
        self.assertEqual(
            {"k.png": PNG + b"a", "local.files/b/k.png": PNG + b"b", name: PNG + b"1"},
            self.files(),
        )
        self.assertIn("Not moved", self.printed)
        # A new file goes where the layout tells.
        third = self.add_to_tim("c", PNG + b"c", "c.png")
        doc = DocEntry.find_by_path(f"{self.path}/c")
        assert doc is not None
        doc.document.add_paragraph("![c](/images/%%docpath%%/c.png)")
        db.session.commit()
        self.sync_twice()
        self.assertEqual(PNG + b"c", self.files()["c.png"])
        # An edit that is not sent yet goes with the file.
        self.write({"k.png": PNG + b"edited"})
        with redirect_stdout(io.StringIO()):
            tim_sync.change_layout(self.root, tim_sync.FOLDERS)
        expected = {
            **folders,
            "local.files/a/k.png": PNG + b"edited",
            "local.files/c/c.png": PNG + b"c",
        }
        self.assertEqual(expected, self.files())
        self.assertEqual([third], [u.id for u in uploads(f"{self.path}/c")])
        self.assertEqual([second], [u.id for u in uploads(f"{self.path}/b")])
        self.sync_twice()
        self.assertEqual(expected, self.files())
        self.assertEqual(PNG + b"edited", self.newest("a"))
        self.assertIn(first, [u.id for u in uploads(f"{self.path}/a")])

    def test_extra_copies(self):
        """A file that was in two places stays in one, and is not attached again."""
        for layout in (tim_sync.FLAT, tim_sync.FOLDERS):
            with self.subTest(layout=layout):
                one, two = f"{layout}-1/a", f"{layout}-2/b"
                for name in (one, two):
                    self.create_doc(f"{self.path}/{name}", initial_par="No names.")
                file_id = self.add_to_tim(one, PNG + layout.encode(), "image.png")
                for name in (one, two):
                    doc = DocEntry.find_by_path(f"{self.path}/{name}")
                    assert doc is not None
                    block = UploadedFile.find_by_id(file_id).block
                    if block not in doc.block.children:
                        doc.block.children.append(block)
                    doc.document.add_paragraph(f"![k](/images/{file_id}/image.png)")
                db.session.commit()
                self.sync(pull=True)
                metadata = tim_sync.read_metadata(self.root)
                (item,) = [a for a in metadata["attachments"] if a["id"] == file_id]
                (self.root / item["path"]).unlink()
                # As an earlier TIM listed it.
                copies = []
                for name in (one, two):
                    path = tim_sync.own_file_path(name, f"{file_id}_image.png")
                    if layout == tim_sync.FLAT:
                        path = tim_sync.beside_document(path)
                    copies.append({**item, "path": path, "documents": [name]})
                    self.write({path: PNG + layout.encode()})
                metadata["attachments"].remove(item)
                metadata["attachments"] += copies
                metadata[tim_sync.LAYOUT_KEY] = layout
                tim_sync.save_metadata(self.root, metadata)
                self.sync_twice()
                here = [p for p in self.files() if p.startswith(layout)]
                self.assertEqual([copies[0]["path"]], here)
                for name in (one, two):
                    found = [u.id for u in uploads(f"{self.path}/{name}")]
                    self.assertEqual([file_id], found)
                folder = f"{self.path}/{layout}-2/files"
                self.assertIsNone(DocEntry.find_by_path(folder))
