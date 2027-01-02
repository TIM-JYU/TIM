"""Tests for the images and other files of a ZIP import."""

import hashlib
import json
import re
import zipfile
from collections.abc import Mapping
from io import BytesIO

from timApp.document.docentry import DocEntry
from timApp.item.block import BlockType
from timApp.item.zip_attachments import (
    attachment_documents,
    Attachment,
    REFERENCE,
    document_references,
    file_references,
    is_attachment,
    referred_file_names,
)
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.dbaccess import get_files_path
from timApp.upload.uploadedfile import UploadedFile, forget_sha1_digests

PNG = b"\x89PNG\r\n\x1a\n" + b"\0" * 16


def make_zip(files: Mapping[str, bytes | str]) -> BytesIO:
    buf = BytesIO()
    with zipfile.ZipFile(buf, "w") as zf:
        for name, data in files.items():
            zf.writestr(name, data)
    buf.seek(0)
    return buf


def uploads(path: str) -> list[UploadedFile]:
    doc = DocEntry.find_by_path(path)
    assert doc is not None
    return UploadedFile.find_all_children(doc.block)


class AttachmentTargetsTest(TimRouteTest):
    def test_references(self):
        texts = [
            "![x](/images/r/a/x.png) /files/r/sub/files/y.pdf",
            "![h](http://localhost/images/r/a/h.png)",
            "![o](https://other.example/images/r/a/o.png)",
            "![e](/images/elsewhere/a/e.png) /images/1891/image.png",
            "![m](/images/%%docpath%%/m.png)",
            "![i](/images/r/a/1901/kuva)",
            # An address that ends with / is not that of a file.
            "/files/r/a/b/ /files/r/a/b/%%macro%%",
        ]
        self.assertEqual(
            {("a", "x.png"), ("sub/files", "y.pdf"), ("a", "h.png")},
            document_references(REFERENCE.findall("\n".join(texts)), "r", "localhost"),
        )

    def test_document_or_attachment(self):
        texts = ["[d](/files/%%docpath%%/data.csv)", "![](%%kuvat%%/muu.csv)"]
        referred = referred_file_names(texts)
        self.assertEqual({"data.csv"}, referred)
        settings = '``` {settings=""}\nmacros: {}\n```\n<svg></svg>\n'
        cases = {
            "plain.md": (b"plain text", False),
            "lib.js": (b"function f() {}", False),
            "luento.tex": (b"\\section{A}", False),
            "rikki.log": (b"a\r\nb\n", True),
            "iso.log": (b"a" * 300_000, True),
            "muu.csv": (b"a;b", False),
            "kaavio.svg": (settings.encode(), False),
            "kuva.svg": (b"<svg></svg>", False),
            "vanha.svg": (b"<svg></svg>", True),
            "kuva.png": (PNG, True),
            "ohje.pdf": (b"%PDF-1.4\n\0\xff", True),
            "data.csv": (b"a;b", True),
            "noext": (b"text", False),
            "aaltoalvari": (PNG, True),
        }
        for name, (data, expected) in cases.items():
            with self.subTest(name=name):
                self.assertEqual(
                    expected, is_attachment(name, data, {}, referred, {"vanha.svg"})
                )
        # The metadata decides.
        self.assertFalse(
            is_attachment("kuva.png", PNG, {"kuva.png": {"type": "document"}}, set())
        )

    def test_targets(self):
        references = {
            ("a", "x.png"),
            ("b", "x.png"),
            ("files", "x.png"),
            ("sub/c", "x.png"),
            ("kuvat/files", "k.png"),
            ("missing", "z.png"),
        }
        targets = attachment_documents(
            [
                Attachment("x.png", b""),
                Attachment("y.pdf", b""),
                Attachment("sub/x.png", b""),
                Attachment("sub/z.png", b""),
                Attachment("kuvat/k.png", b""),
                Attachment("z.png", b""),
            ],
            references,
            {"a", "b", "sub/c"},
        )
        self.assertEqual(
            {
                "x.png": ["a", "b", "files"],
                "y.pdf": ["files"],
                "sub/x.png": ["sub/c"],
                "sub/z.png": ["sub/files"],
                "kuvat/k.png": ["kuvat/files"],
                # Only a ZIP document or a files document is a target.
                "z.png": ["files"],
            },
            targets,
        )


class ZipAttachmentTest(TimRouteTest):
    def test_files_go_to_the_documents_that_refer_to_them(self):
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach")
        root = self.create_folder(root_path)
        archive = {
            "a": "![kuva](/images/%%docpath%%/kuva.png)\n",
            "b": "Kuva: /images/%%docpath%%/kuva.png\n\n[pdf](/files/%%docpath%%/ohje.pdf)\n",
            "kuva.png": PNG,
            "ohje.pdf": b"%PDF-1.4",
            "muu.png": PNG + b"1",
            "sub/c": "![k](/images/%%docpath%%/k.png)\n",
            "sub/k.png": PNG + b"2",
        }
        result = self.post(
            f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")}
        )
        self.assertEqual([], result["skipped"])
        self.assertEqual(
            sorted(
                [
                    {"path": "kuva.png", "document": "a"},
                    {"path": "kuva.png", "document": "b"},
                    {"path": "ohje.pdf", "document": "b"},
                    {"path": "muu.png", "document": "files"},
                    {"path": "sub/k.png", "document": "sub/c"},
                ],
                key=str,
            ),
            sorted(result["attached_files"], key=str),
        )
        a = uploads(f"{root_path}/a")
        b = uploads(f"{root_path}/b")
        self.assertEqual(["kuva.png"], [f.filename for f in a])
        self.assertEqual(BlockType.Image, a[0].block_type)
        # One content is uploaded once and shared.
        self.assertIn(a[0].id, [f.id for f in b])
        pdf = [f for f in b if f.filename == "ohje.pdf"][0]
        self.assertEqual(BlockType.File, pdf.block_type)
        self.assertEqual(
            ["muu.png"], [f.filename for f in uploads(f"{root_path}/files")]
        )
        files_doc = DocEntry.find_by_path(f"{root_path}/files")
        assert files_doc is not None
        self.assertEqual(
            ["- ![muu](/images/%%docpath%%/muu.png)"],
            [p.get_markdown() for p in files_doc.document.get_paragraphs()],
        )
        self.assertEqual(PNG, self.get(f"/files/{root_path}/a/kuva.png"))

        # The same files again are not uploaded again.
        result = self.post(
            f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")}
        )
        self.assertEqual([], result["attached_files"])
        self.assertEqual(5, len(result["unchanged_files"]))
        self.assertEqual(1, len(uploads(f"{root_path}/a")))
        self.assertEqual(1, len(files_doc.document.get_paragraphs()))

        # A changed file is a new upload of the same name, which the
        # reference without an id gives.
        archive["kuva.png"] = PNG + b"new"
        result = self.post(
            f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")}
        )
        self.assertEqual(2, len(result["attached_files"]))
        self.assertEqual(PNG + b"new", self.get(f"/files/{root_path}/b/kuva.png"))

    def test_force_import_keeps_the_files_document(self):
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-force")
        root = self.create_folder(root_path)
        archive = {"a": "teksti\n", "muu.png": PNG}
        for _ in range(2):
            result = self.post(
                f"/unzip/{root['id']}",
                data={"file": (make_zip(archive), "t.zip"), "force": "true"},
            )
            self.assertEqual([], result["deleted"])
        self.assertIsNotNone(DocEntry.find_by_path(f"{root_path}/files"))

    def test_md_documents(self):
        """A new document x.md gets the title x, and a file x is not mixed with it."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-md")
        root = self.create_folder(root_path)
        items = [{"path": "b.md", "type": "document", "title": "Oma.md"}]
        metadata = {"version": 1, "items": items}
        archive = {
            "a.md": "eka\n",
            "b.md": "toka\n",
            "c.tex": "kolmas\n",
            ".tim-metadata.json": json.dumps(metadata),
        }
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        for name, title in {"a.md": "a", "b.md": "Oma.md", "c.tex": "c.tex"}.items():
            with self.subTest(name=name):
                doc = DocEntry.find_by_path(f"{root_path}/{name}")
                assert doc is not None
                self.assertEqual(title, doc.title)
        # The file a is a new document, although the URL a has meant a.md.
        self.post(
            f"/unzip/{root['id']}", data={"file": (make_zip({"a": "uusi\n"}), "t.zip")}
        )
        md = DocEntry.find_by_path(f"{root_path}/a.md")
        new = DocEntry.find_by_path(f"{root_path}/a")
        assert md is not None and new is not None
        self.assertNotEqual(md.id, new.id)
        self.assertIn("eka", md.document.export_markdown())
        self.assertIn("uusi", new.document.export_markdown())

    def test_documents_of_a_folder_with_other_preambles(self):
        """The preambles found for a document are shared only with the
        documents of the same folder and preamble setting."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-preambles")
        root = self.create_folder(root_path)
        archive = {
            "templates/preambles/preamble": '``` {settings=""}\n'
            f"macros:\n  kuvat: /images/{root_path}/kuvat/files\n```\n",
            "templates/preambles/muu": '``` {settings=""}\n'
            f"macros:\n  kuvat: /images/{root_path}/muut/files\n```\n",
            "a": "![u](%%kuvat%%/uimahalli.png)\n",
            "b": '``` {settings=""}\npreamble: muu\n```\n\n![u](%%kuvat%%/allas.png)\n',
            "c": "![u](%%kuvat%%/uimahalli.png)\n",
            "kuvat/uimahalli.png": PNG,
            "muut/allas.png": PNG + b"a",
        }
        result = self.post(
            f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")}
        )
        self.assertEqual([], result["skipped"])
        self.assertEqual(
            [
                {"path": "kuvat/uimahalli.png", "document": "kuvat/files"},
                {"path": "muut/allas.png", "document": "muut/files"},
            ],
            sorted(result["attached_files"], key=lambda f: f["path"]),
        )
        # With the preamble of a, b would refer to kuvat/allas.png.
        self.assertEqual(
            [],
            [m for m in result["missing_files"] if m["document"] in ("a", "b", "c")],
        )

    def test_preamble_setting_changes_after_the_preambles_are_found(self):
        """An import finds the preambles of a new document first when it is empty.
        The references are then still found with the preamble that its text sets."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-new-preamble")
        for name in ("preamble", "muu"):
            self.try_create_doc(
                f"{root_path}/templates/preambles/{name}",
                initial_par=f'``` {{settings=""}}\nmacros:\n  kuvat: {name}\n```',
            )
        doc = self.try_create_doc(f"{root_path}/b")
        for preambles in (None, {}):
            with self.subTest(shared=preambles is not None):
                doc.document.update(
                    "![u](/images/%%kuvat%%/x.png)", doc.document.export_markdown()
                )
                doc.forget_preamble_docs()
                self.assertEqual(
                    ["preamble"], [d.short_name for d in doc.get_preamble_docs()]
                )
                doc.document.update(
                    '``` {settings=""}\npreamble: muu\n```\n\n'
                    "![u](/images/%%kuvat%%/x.png)",
                    doc.document.export_markdown(),
                )
                found = file_references(doc, lambda md: "images" in md, preambles)
                self.assertEqual([("", "muu", "x.png")], found.by_path)

    def test_macros_name_the_library(self):
        """A macro of the settings or of a preamble gives the library document."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-macros")
        root = self.create_folder(root_path)
        archive = {
            "templates/preambles/preamble": '``` {settings=""}\n'
            "macros:\n"
            f"  kuvat: /images/{root_path}/kuvat/files\n"
            "```\n",
            "aikataulu": "![u](%%kuvat%%/uimahalli.png)\n",
            "harjoitukset/h1": '``` {settings=""}\n'
            "macros:\n"
            f"  kirjasto: http://localhost/files/{root_path}/kuvat/kirjasto\n"
            "```\n\n"
            "![u](%%kuvat%%/uimahalli.png) [v](%%kirjasto%%/video.mp4)\n",
            "kuvat/kirjasto": "Kirjasto\n",
            "kuvat/uimahalli.png": PNG,
            "kuvat/video.mp4": b"\0mp4",
        }
        result = self.post(
            f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")}
        )
        self.assertEqual([], result["skipped"])
        self.assertEqual(
            sorted(
                [
                    {"path": "kuvat/uimahalli.png", "document": "kuvat/files"},
                    {"path": "kuvat/video.mp4", "document": "kuvat/kirjasto"},
                ],
                key=str,
            ),
            sorted(result["attached_files"], key=str),
        )
        # Nothing is attached to the documents that refer to the files.
        self.assertEqual([], uploads(f"{root_path}/aikataulu"))
        self.assertEqual([], uploads(f"{root_path}/harjoitukset/h1"))
        files_doc = DocEntry.find_by_path(f"{root_path}/kuvat/files")
        assert files_doc is not None
        self.assertEqual(
            ["- ![uimahalli](/images/%%docpath%%/uimahalli.png)"],
            [p.get_markdown() for p in files_doc.document.get_paragraphs()],
        )
        self.assertEqual(PNG, self.get(f"/files/{root_path}/kuvat/files/uimahalli.png"))

    def test_missing_files(self):
        """Changed documents that refer to files that are nowhere are reported."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-missing")
        root = self.create_folder(root_path)
        archive = {
            "a": "![k](/images/%%docpath%%/kuva.png) ![p](/images/%%docpath%%/puuttuu.png)\n"
            '#- {nomacros="true"}\n![e](/images/%%docpath%%/esimerkki.png)\n'
            # Code is an example, not a reference, but an image in a list is.
            "#-\nEsim. `/files/%%docpath%%/rivi.txt`:\n\n"
            "    ![c](/images/%%docpath%%/koodi.png)\n\n"
            "```\n![d](/images/%%docpath%%/aita.png)\n```\n\n"
            "1. Kohta\n\n    ![l](/images/%%docpath%%/lista.png)\n"
            # A plugin is in a fence too, but its YAML is not code.
            '``` {plugin="csPlugin"}\nheader: "![p](/images/%%docpath%%/plugin.png)"\n```\n'
            # The starts of addresses, as in the macros of a course.
            f"#-\n/files/{root_path}/kohde and /files/{root_path}/sub\n",
            "kohde": "text\n",
            "sub/c": "text\n",
            "kuva.png": PNG,
        }
        result = self.post(
            f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")}
        )
        self.assertEqual(
            [
                {"document": "a", "path": "lista.png"},
                {"document": "a", "path": "plugin.png"},
                {"document": "a", "path": "puuttuu.png"},
            ],
            [
                {"document": m["document"], "path": m["path"]}
                for m in result["missing_files"]
            ],
        )
        # A file that is in TIM already is not missing, though the ZIP
        # does not have it.
        del archive["kuva.png"]
        archive["b"] = "![k](/images/%%docdir%%/a/kuva.png)\n"
        result = self.post(
            f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")}
        )
        self.assertIn("b", result["created_documents"])
        self.assertEqual(
            [], [m for m in result["missing_files"] if m["document"] == "b"]
        )

    def test_export_leaves_out_excluded_files(self):
        """A file that the exclusion pattern matches stays in TIM, as the
        documents it matches do; tim_sync ignores it locally, so it would
        be sent again in every sync."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-exclude")
        root = self.create_folder(root_path)
        archive = {
            "a": "![k](/images/%%docpath%%/kuva.png) "
            "[v](/files/%%docpath%%/video.mp4) [m](/files/%%docpath%%/missing.pdf)\n",
            "kuva.png": PNG,
            "video.mp4": b"\0mp4",
            "missing.pdf": b"%PDF",
        }
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        upload = next(
            f for f in uploads(f"{root_path}/a") if f.filename == "missing.pdf"
        )
        upload.filesystem_path.unlink()
        exclude = f"^{re.escape(root_path)}/a/(video\\.mp4|missing\\.pdf)$"
        exported = self.json_post(f"/zip/{root['id']}", {"exclude": exclude})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            names = set(zf.namelist())
            metadata = json.loads(zf.read(".tim-metadata.json"))
        self.assertIn("a", names)
        self.assertIn("local.files/a/kuva.png", names)
        # The pattern sees the file as if its document were a folder.
        self.assertNotIn("local.files/a/video.mp4", names)
        # An excluded file missing from the disk is no reason for a note.
        self.assertEqual([], metadata.get("unavailable_files", []))

    def test_file_of_an_excluded_document_stays_there(self):
        """A file that a document refers to by the path of a document that
        the ZIP leaves out on purpose, as tim_sync does for the documents
        not worked on, goes to that document, not to a files document."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-excluded-doc")
        root = self.create_folder(root_path)
        archive = {
            "kuvia": "![k](/images/%%docpath%%/k.png)\n",
            "a": f"![k](/images/{root_path}/kuvia/k.png)\n",
            "k.png": PNG,
        }
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        metadata = {
            "version": 1,
            "items": [],
            "exclude": f"^{re.escape(root_path)}/kuvia$",
        }
        partial = {
            "a": archive["a"],
            "k.png": PNG,
            ".tim-metadata.json": json.dumps(metadata),
        }
        result = self.post(
            f"/unzip/{root['id']}", data={"file": (make_zip(partial), "t.zip")}
        )
        self.assertEqual([], result["attached_files"])
        self.assertIn({"path": "k.png", "document": "kuvia"}, result["unchanged_files"])
        self.assertIsNone(DocEntry.find_by_path(f"{root_path}/files"))

    def test_export_and_import_again(self):
        """An export has the files the documents refer to; importing it again changes nothing."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-export")
        root = self.create_folder(root_path)
        archive = {
            "a": "![k](/images/%%docpath%%/kuva.png)\n",
            "muu.png": PNG + b"1",
            "kuvat/k.png": PNG + b"2",
            "b": f"![k](/images/{root_path}/kuvat/files/k.png)\n",
        }
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        self.post(
            f"/unzip/{root['id']}",
            data={
                "file": (make_zip({**archive, "kuva.png": PNG}), "t.zip"),
            },
        )
        image = uploads(f"{root_path}/a")[0]
        # A reference by id, as the editor makes them, to a file of another document.
        self.post(
            f"/unzip/{root['id']}",
            data={
                "file": (
                    make_zip(
                        {
                            "c": f"![e](/images/{image.id}/kuva.png)\n",
                            "d": f"![e](/images/{root_path}/a/{image.id}/kuva.png)\n",
                        }
                    ),
                    "t.zip",
                )
            },
        )
        exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            names = set(zf.namelist())
            self.assertEqual(PNG, zf.read("local.files/a/kuva.png"))
            # The folder has only the files document.
            self.assertEqual(PNG + b"2", zf.read("kuvat/k.png"))
        self.assertLessEqual(
            {"local.files/a/kuva.png", "local.files/files/muu.png", "kuvat/k.png"},
            names,
        )
        # The metadata tells the id, so the name does not.
        self.assertFalse([n for n in names if f"{image.id}_" in n])

        result = self.post(
            f"/unzip/{root['id']}", data={"file": (BytesIO(exported), "t.zip")}
        )
        self.assertEqual([], result["attached_files"])
        self.assertEqual([], result["skipped"])
        self.assertEqual([], result["missing_files"])
        self.assertIn(
            {"path": "local.files/a/kuva.png", "document": "a"},
            result["unchanged_files"],
        )
        self.assertEqual(["kuva.png"], [f.filename for f in uploads(f"{root_path}/a")])

        # A changed file is a new version by its name.
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            files = {n: zf.read(n) for n in zf.namelist() if not n.endswith("/")}
        files["local.files/a/kuva.png"] = PNG + b"changed"
        result = self.post(
            f"/unzip/{root['id']}", data={"file": (make_zip(files), "t.zip")}
        )
        self.assertEqual([], result["skipped"])
        newest = uploads(f"{root_path}/a")[0]
        self.assertNotEqual(image.id, newest.id)
        self.assertEqual(PNG + b"changed", newest.data)

    def test_files_of_the_same_name_in_one_folder(self):
        """Each goes in the folder of its document, and comes back to it."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-same-name")
        root = self.create_folder(root_path)
        reference = "![k](/images/%%docpath%%/kuva.png)\n"
        for name, content in (("x", PNG + b"x"), ("y", PNG + b"y")):
            self.post(
                f"/unzip/{root['id']}",
                data={
                    "file": (make_zip({name: reference, "kuva.png": content}), "t.zip")
                },
            )
        self.assertEqual(PNG + b"y", uploads(f"{root_path}/y")[0].data)
        exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            for name in ("x", "y"):
                self.assertEqual(
                    PNG + name.encode(), zf.read(f"local.files/{name}/kuva.png")
                )

        # Back to the same folder.
        result = self.post(
            f"/unzip/{root['id']}", data={"file": (BytesIO(exported), "t.zip")}
        )
        self.assertEqual([], result["skipped"])
        self.assertEqual([], result["attached_files"])
        self.assertEqual([PNG + b"y"], [u.data for u in uploads(f"{root_path}/y")])

        # To another folder.
        other_path = self.get_personal_item_path("zip-attach-same-name-2")
        other = self.create_folder(other_path)
        self.post(f"/unzip/{other['id']}", data={"file": (BytesIO(exported), "t.zip")})
        self.assertEqual([PNG + b"x"], [u.data for u in uploads(f"{other_path}/x")])
        self.assertEqual([PNG + b"y"], [u.data for u in uploads(f"{other_path}/y")])

    def test_large_file_is_received_alone(self):
        """A file too large for a push is streamed to TIM and attached."""
        import base64
        import hashlib
        from unittest import mock

        from timApp.tim_app import app

        self.login_test1()
        path = self.get_personal_item_path("zip-upload")
        root = self.create_folder(path)
        archive = {"luennot": "[v](/files/%%docpath%%/luento.mp4)\n"}
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "upload",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]
        video = b"\0video" * 1000
        sha1 = hashlib.sha1(video).hexdigest()

        def upload(
            data: bytes = video,
            pin: str = "test",
            file: str = "luento.mp4",
            digest: str = sha1,
            not_to: str | None = None,
            old_id: int | None = None,
            **kwargs,
        ):
            auth = json.dumps({"username": "testuser1", "key": key, "pin": pin})
            headers: list[tuple[str, str]] = [
                (
                    "Authorization",
                    "TimTransfer " + base64.b64encode(auth.encode()).decode(),
                ),
                ("Content-Type", "application/octet-stream"),
            ]
            query = {"folder": path, "path": file, "sha1": digest}
            if not_to is not None:
                query["not_to"] = not_to
            if old_id is not None:
                query["id"] = str(old_id)
            return self.post(
                "/api/zip-transfer/upload",
                query_string=query,
                data=data,
                headers=headers,
                **kwargs,
            )

        # The request size limit of TIM does not apply.
        with mock.patch.dict(app.config, {"MAX_CONTENT_LENGTH": 100}):
            result = upload()
        self.assertEqual(
            {
                "attached": [{"path": "luento.mp4", "document": "luennot"}],
                "unchanged": [],
                "skipped": [],
            },
            result,
        )
        files = uploads(f"{path}/luennot")
        self.assertEqual(["luento.mp4"], [f.filename for f in files])
        self.assertEqual(video, files[0].data)
        # Readable like other uploads, not only by the owner as from mkstemp.
        self.assertEqual(0o644, files[0].filesystem_path.stat().st_mode & 0o777)
        storage = files[0].filesystem_path.parent.parent
        self.assertEqual([], list(storage.glob(".transfer-*")))
        self.assertEqual(
            {
                "attached": [],
                "unchanged": [{"path": "luento.mp4", "document": "luennot"}],
                "skipped": [],
            },
            upload(),
        )
        upload(digest="0" * 40, file="muu.mp4", expect_status=400)
        upload(file="../muu.mp4", expect_status=400)
        with mock.patch.dict(app.config, {"ZIP_TRANSFER_MAX_UPLOAD_SIZE": 100}):
            upload(expect_status=400)
        # A document whose own file of the name a pull left out gets none.
        archive = {"toiset": "[v](/files/%%docpath%%/luento.mp4)\n"}
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        changed = video + b"2"
        result = upload(
            data=changed,
            digest=hashlib.sha1(changed).hexdigest(),
            not_to=json.dumps(["toiset"]),
        )
        self.assertEqual(
            [{"path": "luento.mp4", "document": "luennot"}], result["attached"]
        )
        self.assertEqual([], uploads(f"{path}/toiset"))
        upload(not_to="toiset", expect_status=400)
        upload(not_to="[1]", expect_status=400)

        # A file in local.files goes to its document, and a changed file does
        # not replace the own file of another document.
        own = video + b"own"
        result = upload(
            data=own,
            file="local.files/toiset/luento.mp4",
            digest=hashlib.sha1(own).hexdigest(),
        )
        self.assertEqual(
            [{"path": "local.files/toiset/luento.mp4", "document": "toiset"}],
            result["attached"],
        )
        for bad in ("local.files/luento.mp4", "local.files/a/b/luento.mp4"):
            upload(file=bad, expect_status=400)
        changed = video + b"3"
        result = upload(
            data=changed,
            digest=hashlib.sha1(changed).hexdigest(),
            old_id=uploads(f"{path}/luennot")[0].id,
        )
        self.assertEqual(
            [{"path": "luento.mp4", "document": "luennot"}], result["attached"]
        )
        self.assertEqual(["toiset"], [s["document"] for s in result["skipped"]])
        self.assertEqual([own], [f.data for f in uploads(f"{path}/toiset")])

        upload(pin="wrong", expect_status=403)
        self.assertEqual([], list(storage.glob(".transfer-*")))

    def test_large_files_are_left_out_of_an_export(self):
        """Files over the limits stay in TIM and are listed; media is stored."""
        from unittest import mock

        from timApp.tim_app import app

        self.login_test1()
        root = self.create_folder(self.get_personal_item_path("zip-attach-large"))
        archive = {
            "a": "![b](/images/%%docpath%%/big.png)\n"
            "![c](/images/%%docpath%%/c.png)\n"
            "![s](/images/%%docpath%%/small.png)\n",
            "big.png": PNG + b"x" * 100,
            "c.png": PNG + b"y",
            "small.png": PNG,
        }
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        limits = {"ZIP_TRANSFER_MAX_FILE_SIZE": 50, "ZIP_EXPORT_MAX_FILES_TOTAL": 30}
        with mock.patch.dict(app.config, limits):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            names = set(zf.namelist())
            # The smallest first, so c.png no longer fits.
            self.assertIn("local.files/a/small.png", names)
            self.assertNotIn("local.files/a/big.png", names)
            self.assertNotIn("local.files/a/c.png", names)
            small = "local.files/a/small.png"
            self.assertEqual(PNG, zf.read(small))
            self.assertEqual(zipfile.ZIP_STORED, zf.getinfo(small).compress_type)
            self.assertEqual(zipfile.ZIP_DEFLATED, zf.getinfo("a").compress_type)
            metadata = json.loads(zf.read(".tim-metadata.json"))
        big = uploads(f"{self.get_personal_item_path('zip-attach-large')}/a")
        ids = {u.filename: u.id for u in big}
        self.assertEqual(
            [
                {
                    "path": "local.files/a/big.png",
                    "size": len(PNG) + 100,
                    "limit": "file",
                    "id": ids["big.png"],
                },
                {
                    "path": "local.files/a/c.png",
                    "size": len(PNG) + 1,
                    "limit": "total",
                    "id": ids["c.png"],
                },
            ],
            metadata["left_out_files"],
        )

        # A client fetches a left-out file alone, by its id.
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "large",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]

        def fetch(file_id: int | str, folder: str = "zip-attach-large", **kwargs):
            return self.post(
                "/api/zip-transfer/file",
                data={
                    "username": "testuser1",
                    "key": key,
                    "pin": "test",
                    "folder": self.get_personal_item_path(folder),
                    "id": str(file_id),
                },
                **kwargs,
            )

        self.assertEqual(PNG + b"x" * 100, fetch(ids["big.png"]))
        # Not a file of the folder.
        self.create_folder(self.get_personal_item_path("zip-attach-large3"))
        fetch(ids["big.png"], "zip-attach-large3", expect_status=403)
        # A document is in every folder where it has a path.
        doc = DocEntry.find_by_path(
            f"{self.get_personal_item_path('zip-attach-large')}/a"
        )
        assert doc is not None
        self.json_put(
            f"/alias/{doc.id}/{self.get_personal_item_path('zip-attach-large3/a')}"
        )
        self.assertEqual(PNG + b"x" * 100, fetch(ids["big.png"], "zip-attach-large3"))
        fetch(root["id"], expect_status=404)
        fetch("x", expect_status=400)

        other = self.create_folder(self.get_personal_item_path("zip-attach-large2"))
        result = self.post(
            f"/unzip/{other['id']}", data={"file": (BytesIO(exported), "t.zip")}
        )
        self.assertEqual(
            ["local.files/a/big.png", "local.files/a/c.png"],
            [s["path"] for s in result["skipped"] if s["path"].endswith(".png")],
        )
        self.assertTrue(
            all(
                s["reason"].startswith("Left out by the source TIM")
                for s in result["skipped"]
                if s["path"].endswith(".png")
            )
        )

    def test_sha1_of_an_upload_is_kept_in_a_cache(self):
        """The digest is read from the cache while the file is the same."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-sha1")
        root = self.create_folder(root_path)
        archive = {"a": "![k](/images/%%docpath%%/k.png)\n", "k.png": PNG}
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        [upload] = uploads(f"{root_path}/a")
        self.assertEqual(hashlib.sha1(PNG).hexdigest(), upload.sha1_digest)
        cache = get_files_path() / "sha1-cache" / "images" / str(upload.id)
        size, mtime, _digest = cache.read_text().split()
        # A digest in the cache is used without reading the file.
        forget_sha1_digests()
        cache.write_text(f"{size} {mtime} {'0' * 40}\n")
        self.assertEqual("0" * 40, upload.sha1_digest)
        # A changed file is read again.
        upload.filesystem_path.write_bytes(PNG + b"x")
        forget_sha1_digests()
        self.assertEqual(hashlib.sha1(PNG + b"x").hexdigest(), upload.sha1_digest)
        # Without the cache file, the digest is computed and kept again.
        cache.unlink()
        forget_sha1_digests()
        self.assertEqual(hashlib.sha1(PNG + b"x").hexdigest(), upload.sha1_digest)
        self.assertTrue(cache.is_file())

    def test_files_missing_from_disk_are_left_out(self):
        """A file whose content is not on disk does not fail an export."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-gone")
        root = self.create_folder(root_path)
        archive = {
            "a": "![g](/images/%%docpath%%/gone.png)\n![k](/images/%%docpath%%/kept.png)\n",
            "gone.png": PNG + b"g",
            "kept.png": PNG,
        }
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        files = {u.filename: u for u in uploads(f"{root_path}/a")}
        gone = files["gone.png"]
        # Also a reference by id.
        self.post(
            f"/unzip/{root['id']}",
            data={
                "file": (
                    make_zip(
                        {
                            **archive,
                            "b": f"![i](/images/{gone.id}/gone.png)\n",
                        }
                    ),
                    "t.zip",
                )
            },
        )
        path = gone.filesystem_path
        moved = path.with_name("moved-away")
        path.rename(moved)
        try:
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
        finally:
            moved.rename(path)
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            names = set(zf.namelist())
            metadata = json.loads(zf.read(".tim-metadata.json"))
        self.assertIn("local.files/a/kept.png", names)
        self.assertNotIn("local.files/a/gone.png", names)
        # Once, though both a path and an id refer to it.
        self.assertEqual(
            [{"path": "local.files/a/gone.png", "id": gone.id, "document": "a"}],
            metadata["unavailable_files"],
        )

        other = self.create_folder(self.get_personal_item_path("zip-attach-gone2"))
        result = self.post(
            f"/unzip/{other['id']}", data={"file": (BytesIO(exported), "t.zip")}
        )
        notes = [s for s in result["skipped"] if "missing from its disk" in s["reason"]]
        self.assertEqual(["local.files/a/gone.png"], [s["path"] for s in notes])
        self.assertTrue(all(s["kind"] == "file" for s in notes))
        # So that the files can be listed by the document that uses them.
        self.assertEqual(["a"], [s["document"] for s in notes])

    def test_export_fits_the_given_size(self):
        """Files that do not fit are left out, and no temporary file stays."""
        from flask import g

        from timApp.item.zip_export import build_folder_zip
        from timApp.tim_app import app
        from timApp.upload.uploadedfile import get_storage_path

        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-fit")
        root = self.create_folder(root_path)
        names = [f"kuva{i}.png" for i in range(8)]
        archive: dict[str, bytes | str] = {
            "a": "".join(f"![k](/images/%%docpath%%/{n})\n" for n in names)
        }
        for i, name in enumerate(names):
            archive[name] = PNG + bytes([i]) * 5000
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        folder = self.folder_at(root_path)
        max_size = 30000
        with app.test_request_context():
            g.user = self.test_user_1
            with build_folder_zip(folder, max_size=max_size) as built:
                size = built.seek(0, 2)
                with zipfile.ZipFile(built) as zf:
                    sent = [n for n in zf.namelist() if n.endswith(".png")]
                    metadata = json.loads(zf.read(".tim-metadata.json"))
        self.assertLessEqual(size, max_size)
        left_out = [item["path"] for item in metadata["left_out_files"]]
        self.assertGreater(len(sent), 2)
        self.assertGreater(len(left_out), 0)
        self.assertEqual([f"local.files/a/{n}" for n in names], sorted(sent + left_out))
        storage = get_storage_path(BlockType.File)
        self.assertEqual([], list(storage.glob(".transfer-*")))

    def test_files_left_out_of_a_push(self):
        """A ZIP may leave out files that TIM has; its manifest lists them."""
        import hashlib
        import json

        self.login_test1()
        root_path = self.get_personal_item_path("zip-attach-manifest")
        root = self.create_folder(root_path)
        archive = {"a": "![k](/images/%%docpath%%/kuva.png)\n", "kuva.png": PNG}
        self.post(f"/unzip/{root['id']}", data={"file": (make_zip(archive), "t.zip")})
        image = uploads(f"{root_path}/a")[0]

        def manifest(files: dict[str, bytes]) -> str:
            return json.dumps(
                [
                    {"path": path, "sha1": hashlib.sha1(data).hexdigest()}
                    for path, data in files.items()
                ]
            )

        # b refers to the file now too; the file is left out of the ZIP.
        result = self.post(
            f"/unzip/{root['id']}",
            data={
                "file": (
                    make_zip(
                        {
                            "a": archive["a"],
                            "b": "![k](/images/%%docpath%%/kuva.png)\n",
                            ".tim-files.json": manifest(
                                {"kuva.png": PNG, "puuttuu.png": PNG + b"x"}
                            ),
                        }
                    ),
                    "t.zip",
                )
            },
        )
        self.assertEqual(
            [{"path": "kuva.png", "document": "b"}], result["attached_files"]
        )
        self.assertEqual(["puuttuu.png"], [s["path"] for s in result["skipped"]])
        self.assertEqual([], result["missing_files"])
        # The same upload, not a copy.
        self.assertEqual([image.id], [f.id for f in uploads(f"{root_path}/b")])
