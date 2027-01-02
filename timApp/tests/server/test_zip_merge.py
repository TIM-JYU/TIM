"""Tests for 3-way merging when a ZIP exported from TIM is imported back."""

import json
import re
import struct
import zipfile
from datetime import datetime, timedelta
from io import BytesIO
from pathlib import Path
from typing import Any
from unittest.mock import patch

from timApp.auth.accesstype import AccessType
from timApp.document.block_merge_warnings import CONFLICT_ATTR, CONFLICT_TYPE_ATTR
from timApp.document.conflict_notes import CONFLICT_CLASS, strip_conflict_notes
from timApp.document.docentry import DocEntry
from timApp.document.document import Document
from timApp.document.documentwriter import DocumentWriter
from timApp.document.randutils import random_id
from timApp.folder.folder import Folder
from timApp.item import zip_import
from timApp.item.zip_export import ZIP_METADATA_NAME
from timApp.document.viewcontext import default_view_ctx
from timApp.plugin.plugin import Plugin
from timApp.plugin.pluginexception import PluginException
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.util import disk_sync
from timApp.util.utils import get_current_time, local_timezone


def replace_zip_entry(archive: bytes, name: str, content: str) -> bytes:
    """Return a copy of archive where the entry name has the given content."""
    result = BytesIO()
    with (
        zipfile.ZipFile(BytesIO(archive)) as src,
        zipfile.ZipFile(result, "w", zipfile.ZIP_DEFLATED) as dst,
    ):
        for info in src.infolist():
            data = content.encode("utf-8") if info.filename == name else src.read(info)
            dst.writestr(info, data)
    return result.getvalue()


def remove_zip_entries(archive: bytes, prefixes: tuple[str, ...]) -> bytes:
    """Return a copy of archive without the entries whose name starts with a prefix."""
    result = BytesIO()
    with (
        zipfile.ZipFile(BytesIO(archive)) as src,
        zipfile.ZipFile(result, "w", zipfile.ZIP_DEFLATED) as dst,
    ):
        for info in src.infolist():
            if not info.filename.startswith(prefixes):
                dst.writestr(info, src.read(info))
    return result.getvalue()


def doc_zip_text(pars: list[tuple[str, str]]) -> str:
    """Return the ZIP text of a document with the given (id, markdown) blocks."""
    return DocumentWriter(
        [{"id": par_id, "md": md, "attrs": {}} for par_id, md in pars]
    ).get_text()


# noinspection DuplicatedCode
class ZipMergeTest(TimRouteTest):
    def test_import_uses_base_from_export(self):
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge")
        doc = self.try_create_doc(f"{root_path}/doc")
        document = doc.document
        p1 = document.add_paragraph("one")
        p2 = document.add_paragraph("two")
        p3 = document.add_paragraph("three")
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id

        archive = self.json_post(f"/zip/{root_id}", {"exclude": ""})
        assert isinstance(archive, bytes)
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            metadata = json.loads(zf.read(ZIP_METADATA_NAME))
        item = next(i for i in metadata["items"] if i["path"] == "doc")
        self.assertEqual(doc.id, item["doc_id"])
        self.assertIn("exported_at", item)
        self.assertIn("origin", item)

        # Changed in TIM after the export: (1,2,1) p2 modified only in TIM,
        # (0,2,0) a new block in TIM.
        document.modify_paragraph(p2.get_id(), "two TIM")
        document.add_paragraph("TIM addition")

        # Changed in the ZIP: (1,1,2) p1 modified, (1,1,0) p3 deleted,
        # p2 as in Base.
        zip_text = DocumentWriter(
            [
                {"id": p1.id, "md": "one ZIP", "attrs": {}},
                {"id": p2.id, "md": "two", "attrs": {}},
            ]
        ).get_text()
        result = self.post(
            f"/unzip/{root_id}",
            data={
                "file": (
                    BytesIO(replace_zip_entry(archive, "doc", zip_text)),
                    "test.zip",
                )
            },
        )
        self.assertEqual([], result["skipped"])
        self.assertEqual(["doc"], result["updated_documents"])
        self.assertEqual([], result["marked"])
        self.assertEqual([], result["partial"])

        doc = DocEntry.try_find_by_path(f"{root_path}/doc")
        pars = doc.document.get_paragraphs()
        self.assertEqual(
            ["one ZIP", "two TIM", "TIM addition"], [p.get_markdown() for p in pars]
        )
        self.assertEqual([p1.id, p2.id], [p.id for p in pars[:2]])
        self.assertNotIn(p3.get_id(), [p.id for p in pars])

    def test_new_document_is_flushed_at_once(self) -> None:
        """The blocks of a new document are flushed to the disk together before
        its commit, but those of an old document one by one."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-flush")
        self.try_create_doc(f"{root_path}/doc", initial_par="old")
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id
        archive = BytesIO()
        with zipfile.ZipFile(archive, "w") as zf:
            zf.writestr("new", doc_zip_text([(random_id(), f"n{i}") for i in range(9)]))
            zf.writestr("doc", doc_zip_text([(random_id(), f"d{i}") for i in range(2)]))
        flush_all = disk_sync._flush_file_system
        with (
            patch.object(disk_sync.os, "fsync") as fsync,
            patch.object(
                disk_sync, "_flush_file_system", side_effect=flush_all
            ) as together,
        ):
            result = self.post(
                f"/unzip/{root_id}",
                data={"file": (BytesIO(archive.getvalue()), "test.zip")},
            )
        self.assertEqual(["new"], result["created_documents"])
        self.assertEqual(["doc"], result["updated_documents"])
        together.assert_called_once()
        self.assertLess(fsync.call_count, 9)
        self.assertGreaterEqual(fsync.call_count, 2)
        new = DocEntry.find_by_path(f"{root_path}/new")
        assert new is not None
        self.assertEqual(
            [f"n{i}" for i in range(9)],
            [p.get_markdown() for p in new.document.get_paragraphs()],
        )

    def test_old_text_missing_from_disk(self) -> None:
        """If the exported text of a block is not on the disk, its difference is
        a conflict and it is not deleted. The other blocks are merged as usual,
        and the result tells about it."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-missing")
        doc = self.try_create_doc(f"{root_path}/doc")
        document = doc.document
        pars = [
            document.add_paragraph(text)
            for text in ("changed here", "changed there", "deleted here", "same")
        ]
        here, there, deleted, same = pars
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id, doc_id = root.id, doc.id
        par_ids = {p.get_id() for p in pars}
        archive = self.json_post(f"/zip/{root_id}", {"exclude": ""})
        assert isinstance(archive, bytes)
        text = doc_zip_text(
            [
                (here.get_id(), "changed here"),
                (there.get_id(), "changed there: ZIP"),
                (deleted.get_id(), "deleted here"),
                (same.get_id(), "same"),
            ]
        )
        document.modify_paragraph(here.get_id(), "changed here: TIM")
        document.delete_paragraph(deleted.get_id())
        for par in (here, deleted):
            Path(par.get_path()).unlink()

        result = self.post(
            f"/unzip/{root_id}",
            data={
                "file": (BytesIO(replace_zip_entry(archive, "doc", text)), "test.zip")
            },
        )
        self.assertEqual([], result["skipped"])
        self.assertEqual(["doc"], result["marked"])
        self.assertEqual(["doc"], [item["path"] for item in result["partial"]])
        self.assertIn("The text of 2 blocks", result["partial"][0]["reason"])

        merged = {
            p.get_id(): p.get_markdown() for p in Document(doc_id).get_paragraphs()
        }
        self.assertEqual("changed there: ZIP", merged[there.get_id()])
        self.assertEqual("deleted here", merged[deleted.get_id()])
        self.assertEqual("same", merged[same.get_id()])
        # Without the original text, the conflict is told in a block of its own.
        self.assertEqual("changed here: TIM", merged[here.get_id()])
        [note] = [md for par_id, md in merged.items() if par_id not in par_ids]
        self.assertIn(f'#- {{id="{here.get_id()}"}}\nchanged here\n', note)
        self.assertNotIn("Lost par", "".join(merged.values()))

    def test_base_is_the_exported_version_not_the_export_time(self):
        """A change saved right after the export is not taken as reverted by the ZIP.

        The metadata names the exported version. Even if the export time is
        after the change, as when both happen within the same moment, Base
        is the exported version.
        """
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-version")
        doc = self.try_create_doc(f"{root_path}/doc")
        p1 = doc.document.add_paragraph("one")
        p2 = doc.document.add_paragraph("two")
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id
        exported_version = list(doc.document.get_version())

        archive = self.json_post(f"/zip/{root_id}", {"exclude": ""})
        assert isinstance(archive, bytes)
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            metadata = json.loads(zf.read(ZIP_METADATA_NAME))
        item = next(i for i in metadata["items"] if i["path"] == "doc")
        self.assertEqual(exported_version, item["version"])

        doc.document.modify_paragraph(p1.get_id(), "one TIM")
        # An export time after the TIM change would make that change Base.
        item["exported_at"] = (get_current_time() + timedelta(minutes=1)).isoformat()
        archive = replace_zip_entry(
            archive, ZIP_METADATA_NAME, json.dumps(metadata, ensure_ascii=False)
        )
        zip_text = doc_zip_text([(p1.get_id(), "one"), (p2.get_id(), "two ZIP")])
        result = self.post(
            f"/unzip/{root_id}",
            data={
                "file": (
                    BytesIO(replace_zip_entry(archive, "doc", zip_text)),
                    "test.zip",
                )
            },
        )
        self.assertEqual([], result["marked"])
        doc = DocEntry.try_find_by_path(f"{root_path}/doc")
        self.assertEqual(
            ["one TIM", "two ZIP"],
            [p.get_markdown() for p in doc.document.get_paragraphs()],
        )

    def test_zip_without_base(self) -> None:
        """Files alone, or metadata without a version, go to an empty folder and
        over documents. The block is changed on both sides, so it is a conflict
        whether the file is newer or older (see test_zip_no_base)."""
        self.login_test1()
        for with_metadata in (False, True):
            with self.subTest(with_metadata=with_metadata):
                root_path = self.get_personal_item_path(f"zip-bare-{with_metadata}")
                root = self.create_folder(root_path)

                def send(texts: dict[str, str], days: int = 1) -> dict[str, Any]:
                    """Import files.

                    :param texts: Texts by path.
                    :param days: How much newer than now the files are.
                    :return: The result of the import.
                    """
                    buf = BytesIO()
                    with zipfile.ZipFile(buf, "w") as zf:
                        for path, text in texts.items():
                            modified = get_current_time() + timedelta(days=days)
                            info = zipfile.ZipInfo(path, modified.timetuple()[:6])
                            zf.writestr(info, text)
                        if with_metadata:
                            zf.writestr(ZIP_METADATA_NAME, json.dumps(metadata))
                    return self.post(
                        f"/unzip/{root['id']}",
                        data={"file": (BytesIO(buf.getvalue()), "x.zip")},
                    )

                metadata: dict[str, Any] = {"version": 1, "items": []}
                result = send({"a": "yksi\n", "sub/b": "kaksi\n"})
                self.assertEqual({"a", "sub/b"}, set(result["created_documents"]))

                archive = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
                with zipfile.ZipFile(BytesIO(archive)) as zf:
                    metadata = json.loads(zf.read(ZIP_METADATA_NAME))
                    text = zf.read("a").decode()
                for item in metadata["items"]:
                    item.pop("version", None)
                result = send({"a": text})
                self.assertEqual(["a"], result["unchanged_documents"])

                doc = DocEntry.find_by_path(f"{root_path}/a")
                assert doc is not None
                par = doc.document.get_paragraphs()[0]
                doc.document.modify_paragraph(par.get_id(), "yksi TIMissä")
                for days in (-1, 1):
                    send({"a": text.replace("yksi", "yksi muualla")}, days)
                    pars = Document(doc.id).get_paragraphs()
                    self.assertEqual([par.get_id()], [p.get_id() for p in pars])
                    self.assertIn("\nyksi TIMissä\n", pars[0].get_markdown())
                    self.assertIn("\nyksi muualla\n", pars[0].get_markdown())

    def test_invalid_version_in_metadata_is_refused(self):
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-bad-version")
        doc = self.try_create_doc(f"{root_path}/doc")
        doc.document.add_paragraph("one")
        root = Folder.find_by_path(root_path)
        assert root is not None
        archive = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        assert isinstance(archive, bytes)
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            metadata = json.loads(zf.read(ZIP_METADATA_NAME))
        next(i for i in metadata["items"] if i["path"] == "doc")["version"] = "1.0"
        archive = replace_zip_entry(archive, ZIP_METADATA_NAME, json.dumps(metadata))
        self.post(
            f"/unzip/{root.id}",
            data={"file": (BytesIO(archive), "test.zip")},
            expect_status=400,
            expect_contains="Invalid ZIP metadata version.",
        )

    def block_version(self, doc_id: int, par_id: str, marker, version: str) -> str:
        """Return the text of a version that a conflict marker names by hash."""
        par_hash = marker.get_attr(f"tim_conflict_{version}")
        self.assertTrue(par_hash)
        return self.version_text(doc_id, par_id, par_hash)

    def version_text(self, doc_id: int, par_id: str, par_hash: str) -> str:
        """Return the text of a block version from TIM's history."""
        return self.get(
            "/getBlock",
            query_string={
                "doc_id": doc_id,
                "par_id": par_id,
                "par_hash": par_hash,
                "use_exported": "false",
            },
            json_key="text",
        )

    def test_deleted_on_one_side_marker_names_base(self):
        """A block deleted in the ZIP but changed in TIM names its Base version."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-deleted-base")
        doc = self.try_create_doc(f"{root_path}/doc")
        p1 = doc.document.add_paragraph("one")
        p2 = doc.document.add_paragraph("two")
        root = Folder.find_by_path(root_path)
        assert root is not None
        archive = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        assert isinstance(archive, bytes)
        doc.document.modify_paragraph(p2.get_id(), "two TIM")
        zip_text = doc_zip_text([(p1.get_id(), "one")])
        result = self.post(
            f"/unzip/{root.id}",
            data={
                "file": (
                    BytesIO(replace_zip_entry(archive, "doc", zip_text)),
                    "test.zip",
                )
            },
        )
        self.assertEqual(["doc"], result["marked"])
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        marker = pars[2]
        self.assertEqual("deleted_in_zip", marker.get_attr(CONFLICT_TYPE_ATTR))
        self.assertEqual("two", self.block_version(doc.id, p2.id, marker, "base"))
        self.assertEqual("two TIM", self.block_version(doc.id, p2.id, marker, "kept"))

    def test_content_conflict_is_marked_once(self):
        """A block changed in TIM and in the ZIP keeps TIM's text and gets one marker."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-conflict")
        doc = self.try_create_doc(f"{root_path}/doc")
        p1 = doc.document.add_paragraph("one")
        p2 = doc.document.add_paragraph("two")
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id
        archive = self.json_post(f"/zip/{root_id}", {"exclude": ""})
        assert isinstance(archive, bytes)

        doc.document.modify_paragraph(p1.get_id(), "one TIM")
        zip_text = DocumentWriter(
            [
                {"id": p1.id, "md": "one ZIP", "attrs": {}},
                {"id": p2.id, "md": "two", "attrs": {}},
            ]
        ).get_text()
        changed = replace_zip_entry(archive, "doc", zip_text)

        def upload():
            return self.post(
                f"/unzip/{root_id}",
                data={"file": (BytesIO(changed), "test.zip")},
            )

        result = upload()
        self.assertEqual([], result["skipped"])
        self.assertEqual(["doc"], result["marked"])
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        self.assertEqual(2, len(pars))
        # The conflict is marked inside the block, which keeps its ID.
        self.assertEqual(p1.get_id(), pars[0].id)
        self.assertTrue(pars[0].has_class(CONFLICT_CLASS))
        # A ZIP of a person, such as from tim_sync, is named zip.
        self.assertTrue(pars[0].has_class("tim-conflict-from-zip"))
        md = pars[0].get_markdown()
        self.assertEqual("one TIM", strip_conflict_notes(md))
        self.assertIn("\none ZIP\n", md)
        self.assertEqual(p2.get_id(), pars[1].id)
        # Base can be fetched from TIM's history by the hash in the note.
        base_hash = re.search(r"^>>>>>>> \[conflict base=(\S+)]", md, re.MULTILINE)
        assert base_hash is not None
        self.assertEqual("one", self.version_text(doc.id, p1.id, base_hash[1]))
        # The notes are not shown in the document.
        html = self.get(f"/view/{root_path}/doc")
        self.assertIn("one TIM", html)
        self.assertNotIn("one ZIP", html)
        self.assertNotIn("[conflict", html)

        result = upload()
        self.assertEqual(["doc"], result["marked"])
        self.assertEqual(["doc"], result["unchanged_documents"])
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        self.assertEqual(2, len(pars))
        self.assertEqual(md, pars[0].get_markdown())

        # Deleting the notes resolves the conflict and drops the class.
        doc.document.clear_mem_cache()
        self.update_whole_doc(
            doc, doc.document.export_markdown().replace(md, "one resolved")
        )
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        self.assertEqual("one resolved", pars[0].get_markdown())
        self.assertFalse(pars[0].has_class(CONFLICT_CLASS))
        # Where the conflict came from goes with it.
        self.assertFalse(pars[0].has_class("tim-conflict-from-zip"))

    def test_broken_conflict_lines_skip_the_document(self):
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-broken")
        doc = self.try_create_doc(f"{root_path}/doc")
        p1 = doc.document.add_paragraph("one")
        root = Folder.find_by_path(root_path)
        assert root is not None
        archive = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        assert isinstance(archive, bytes)
        zip_text = DocumentWriter(
            [
                {
                    "id": p1.id,
                    "md": "<<<<<<< [conflict] C\none\n=======\ntwo",
                    # Only a block with the conflict class has conflicts.
                    "attrs": {"classes": [CONFLICT_CLASS]},
                }
            ]
        ).get_text()
        result = self.post(
            f"/unzip/{root.id}",
            data={
                "file": (
                    BytesIO(replace_zip_entry(archive, "doc", zip_text)),
                    "test.zip",
                )
            },
        )
        self.assertEqual(["doc"], [s["path"] for s in result["skipped"]])
        self.assertIn("incomplete", result["skipped"][0]["reason"])
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        self.assertEqual(
            [(p1.get_id(), "one")], [(p.get_id(), p.get_markdown()) for p in pars]
        )

    def test_plugin_and_settings_conflicts_keep_tim_version_in_force(self):
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-plugin")
        doc = self.try_create_doc(f"{root_path}/doc")
        settings = doc.document.add_paragraph(
            "macros:\n  word: base\nother: 1", attrs={"settings": ""}
        )
        plugin = doc.document.add_paragraph(
            "header: base\nstem: same", attrs={"plugin": "csPlugin", "taskId": "t1"}
        )
        doc.document.add_paragraph("word %%word%%")
        root = Folder.find_by_path(root_path)
        assert root is not None
        archive = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        assert isinstance(archive, bytes)

        doc.document.modify_paragraph(
            settings.id, "macros:\n  word: TIM\nother: 1", {"settings": ""}
        )
        doc.document.modify_paragraph(
            plugin.id,
            "header: TIM header\nstem: same",
            {"plugin": "csPlugin", "taskId": "t1"},
        )
        zip_text = DocumentWriter(
            [
                {
                    "id": settings.id,
                    "md": "macros:\n  word: ZIP\nother: 1",
                    "attrs": {"settings": ""},
                },
                {
                    "id": plugin.id,
                    "md": "header: ZIP header\nstem: same",
                    "attrs": {"plugin": "csPlugin", "taskId": "t1"},
                },
                {"id": doc.document.get_paragraphs()[2].id, "md": "word %%word%%"},
            ]
        ).get_text()
        result = self.post(
            f"/unzip/{root.id}",
            data={
                "file": (
                    BytesIO(replace_zip_entry(archive, "doc", zip_text)),
                    "test.zip",
                )
            },
        )
        self.assertEqual([], result["skipped"])
        d = DocEntry.try_find_by_path(f"{root_path}/doc")
        pars = d.document.get_paragraphs()
        self.assertEqual(3, len(pars))
        for par in pars[:2]:
            self.assertTrue(par.has_class(CONFLICT_CLASS))
            self.assertIn("<<<<<<< [conflict]", par.get_markdown())
        self.assertTrue(pars[0].is_setting())
        self.assertEqual("csPlugin", pars[1].get_attr("plugin"))

        # The version of TIM is in force until the conflict is resolved.
        html = self.get(f"/view/{root_path}/doc")
        self.assertIn("word TIM", html)
        self.assertNotIn("[conflict", html)
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        plugin_values = Plugin.from_paragraph(pars[1], default_view_ctx).values
        self.assertEqual("TIM header", plugin_values["header"])
        # Saving values from the plugin would lose the other version.
        with self.assertRaises(PluginException):
            Plugin.from_paragraph(pars[1], default_view_ctx).save()

    def test_changes_on_different_lines_are_merged(self):
        """A block changed in TIM and in the ZIP on different lines is merged."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-lines")
        doc = self.try_create_doc(f"{root_path}/doc")
        p1 = doc.document.add_paragraph("- 1\n- a\n- 2", attrs={"note": "x"})
        root = Folder.find_by_path(root_path)
        assert root is not None
        archive = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        assert isinstance(archive, bytes)

        doc.document.modify_paragraph(p1.get_id(), "- 1\n- a\n- b\n- 2", {"note": "x"})
        zip_text = DocumentWriter(
            [{"id": p1.id, "md": "- 1 ZIP\n- a\n- 2", "attrs": {"note": "y"}}]
        ).get_text()
        changed = replace_zip_entry(archive, "doc", zip_text)
        result = self.post(
            f"/unzip/{root.id}",
            data={"file": (BytesIO(changed), "test.zip")},
        )
        self.assertEqual([], result["marked"])
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        self.assertEqual(1, len(pars))
        self.assertEqual(p1.get_id(), pars[0].id)
        self.assertEqual("- 1 ZIP\n- a\n- b\n- 2", pars[0].get_markdown())
        self.assertEqual("y", pars[0].get_attr("note"))

    def test_block_order_merge(self):
        """Apply a move made only in the ZIP and mark a block moved on both sides."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-order")
        doc = self.try_create_doc(f"{root_path}/doc")
        a, b, c, d, e = (doc.document.add_paragraph(t) for t in "abcde")
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id
        archive = self.json_post(f"/zip/{root_id}", {"exclude": ""})
        assert isinstance(archive, bytes)

        # TIM moves b to the beginning. The ZIP moves b to the end and e to
        # the beginning.
        doc.document.delete_paragraph(b.id)
        doc.document.insert_paragraph("b", insert_before_id=a.id, par_id=b.id)
        zip_text = DocumentWriter(
            [{"id": p.id, "md": p.get_markdown(), "attrs": {}} for p in (e, a, c, d, b)]
        ).get_text()
        changed = replace_zip_entry(archive, "doc", zip_text)

        def upload():
            return self.post(
                f"/unzip/{root_id}",
                data={"file": (BytesIO(changed), "test.zip")},
            )

        result = upload()
        self.assertEqual([], result["skipped"])
        self.assertEqual(["doc"], result["marked"])
        self.assertEqual(
            {"changed": 0, "added": 0, "deleted": 0, "moved": 1, "conflicts": 1},
            result["summary"]["doc"],
        )
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        marker = pars[1]
        self.assertEqual(
            [b.id, marker.id, e.id, a.id, c.id, d.id], [p.id for p in pars]
        )
        self.assertEqual(b.id, marker.get_attr(CONFLICT_ATTR))
        self.assertEqual("order", marker.get_attr(CONFLICT_TYPE_ATTR))
        self.assertIn(f"(#{d.id})", marker.get_markdown())

        result = upload()
        self.assertEqual(["doc"], result["unchanged_documents"])
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        self.assertEqual(6, len(pars))

    def test_metadata_entry_uses_local_time(self):
        """The metadata entry's DOS time is TIM local time, like document entries."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-time")
        self.try_create_doc(f"{root_path}/doc")
        root = Folder.find_by_path(root_path)
        assert root is not None
        before = get_current_time()
        archive = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        after = get_current_time()
        assert isinstance(archive, bytes)
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            info = zf.getinfo(ZIP_METADATA_NAME)
        dos_time = local_timezone.localize(datetime(*info.date_time))
        # DOS times have a two-second resolution.
        self.assertLessEqual(before - timedelta(seconds=2), dos_time)
        self.assertLessEqual(dos_time, after)
        _, _, _, timestamp = struct.unpack("<HHBI", info.extra)
        self.assertLessEqual(int(before.timestamp()), timestamp)
        self.assertLessEqual(timestamp, int(after.timestamp()))

    def test_import_to_other_document_has_no_base(self):
        """A ZIP exported from another document falls back to marking missing blocks."""
        self.login_test1()
        source_path = self.get_personal_item_path("zip-merge-source")
        dest_path = self.get_personal_item_path("zip-merge-dest")
        source = self.try_create_doc(f"{source_path}/doc")
        p1 = source.document.add_paragraph("one")
        source.document.add_paragraph("two")
        source_root = Folder.find_by_path(source_path)
        assert source_root is not None
        dest_info = self.create_folder(dest_path)
        archive = self.json_post(f"/zip/{source_root.id}", {"exclude": ""})
        assert isinstance(archive, bytes)
        self.post(
            f"/unzip/{dest_info['id']}",
            data={"file": (BytesIO(archive), "test.zip")},
        )

        zip_text = DocumentWriter([{"id": p1.id, "md": "one", "attrs": {}}]).get_text()
        result = self.post(
            f"/unzip/{dest_info['id']}",
            data={
                "file": (
                    BytesIO(replace_zip_entry(archive, "doc", zip_text)),
                    "test.zip",
                )
            },
        )
        self.assertEqual(["doc"], result["marked"])
        dest = DocEntry.try_find_by_path(f"{dest_path}/doc")
        self.assertIn("two", dest.document.export_markdown())

    def test_force_import_makes_folder_like_zip(self):
        """Force replaces content without merging and trashes items not in the ZIP."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-force")
        doc = self.try_create_doc(f"{root_path}/doc")
        p1 = doc.document.add_paragraph("one")
        self.try_create_doc(f"{root_path}/gone")
        self.try_create_doc(f"{root_path}/sub/inner")
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id
        archive = self.json_post(f"/zip/{root_id}", {"exclude": ""})
        assert isinstance(archive, bytes)

        # Changed in TIM after the export; force must not keep the change.
        doc.document.add_paragraph("TIM addition")
        zip_text = DocumentWriter(
            [{"id": p1.id, "md": "one ZIP", "attrs": {}}]
        ).get_text()
        changed = remove_zip_entries(
            replace_zip_entry(archive, "doc", zip_text), ("gone", "sub/")
        )

        result = self.post(
            f"/unzip/{root_id}",
            data={"file": (BytesIO(changed), "test.zip"), "force": "true"},
        )

        self.assertEqual([], result["skipped"])
        self.assertEqual(["doc"], result["updated_documents"])
        self.assertEqual([], result["marked"])
        self.assertEqual(["sub/", "gone"], result["deleted"])
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        self.assertEqual(
            [(p1.get_id(), "one ZIP")], [(p.get_id(), p.get_markdown()) for p in pars]
        )
        self.assertIsNone(DocEntry.find_by_path(f"{root_path}/gone"))
        self.assertIsNone(Folder.find_by_path(f"{root_path}/sub"))
        self.assertIsNone(DocEntry.find_by_path(f"{root_path}/sub/inner"))

        result = self.post(
            f"/unzip/{root_id}",
            data={"file": (BytesIO(changed), "test.zip"), "force": "true"},
        )
        self.assertEqual(["doc"], result["unchanged_documents"])
        self.assertEqual([], result["deleted"])

    def test_force_import_keeps_items_not_owned(self):
        """Force does not delete items the importing user does not own."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-force-owner")
        self.try_create_doc(f"{root_path}/doc")
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id
        self.test_user_2.grant_access(root, AccessType.manage)
        db.session.commit()
        self.login_test2()
        archive = self.json_post(f"/zip/{root_id}", {"exclude": ""})
        assert isinstance(archive, bytes)

        result = self.post(
            f"/unzip/{root_id}",
            data={
                "file": (BytesIO(remove_zip_entries(archive, ("doc",))), "test.zip"),
                "force": "true",
            },
        )

        self.assertEqual([], result["deleted"])
        self.assertEqual(
            [
                {
                    "path": "doc",
                    "reason": "Missing owner access; not deleted.",
                    "kind": "not_deleted",
                    "url": f"/view/{root_path}/doc",
                }
            ],
            result["skipped"],
        )
        self.assertIsNotNone(DocEntry.find_by_path(f"{root_path}/doc"))

    def export_root(self, root_id: int) -> bytes:
        archive = self.json_post(f"/zip/{root_id}", {"exclude": ""})
        assert isinstance(archive, bytes)
        return archive

    def push_doc(self, root_id: int, archive: bytes, text: str) -> dict:
        return self.post(
            f"/unzip/{root_id}",
            data={"file": (BytesIO(replace_zip_entry(archive, "doc", text)), "z.zip")},
        )

    def test_three_users_push_one_after_another(self):
        """Each push merges against its own Base, so no user's changes are lost.

        A and B export first. A pushes, then C exports, so C's Base already has
        A's change. B and C change the same block, which is marked once.
        """
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-three")
        doc = self.try_create_doc(f"{root_path}/doc")
        p1, p2, p3, p4 = (
            doc.document.add_paragraph(t) for t in ("one", "two", "three", "four")
        )
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id
        for user in (self.test_user_2, self.test_user_3):
            user.grant_access(root, AccessType.manage)
            user.grant_access(doc, AccessType.manage)
        db.session.commit()
        original = [(p.get_id(), p.get_markdown()) for p in (p1, p2, p3, p4)]

        archive_a = self.export_root(root_id)
        self.login_test2()
        archive_b = self.export_root(root_id)

        self.login_test1()
        changed_a = list(original)
        changed_a[0] = (p1.get_id(), "one A")
        result = self.push_doc(root_id, archive_a, doc_zip_text(changed_a))
        self.assertEqual(["doc"], result["updated_documents"])

        self.login_test3()
        archive_c = self.export_root(root_id)

        self.login_test2()
        changed_b = list(original)
        changed_b[1] = (p2.get_id(), "two B")
        changed_b[3] = (p4.get_id(), "four B")
        result = self.push_doc(root_id, archive_b, doc_zip_text(changed_b))
        self.assertEqual(["doc"], result["updated_documents"])
        self.assertEqual([], result["marked"])

        self.login_test3()
        changed_c = list(changed_a)
        changed_c[2] = (p3.get_id(), "three C")
        changed_c[3] = (p4.get_id(), "four C")
        result = self.push_doc(root_id, archive_c, doc_zip_text(changed_c))
        self.assertEqual(["doc"], result["marked"])

        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        self.assertEqual(
            [
                (p1.get_id(), "one A"),
                (p2.get_id(), "two B"),
                (p3.get_id(), "three C"),
                (p4.get_id(), "four B"),
            ],
            [(p.get_id(), strip_conflict_notes(p.get_markdown())) for p in pars],
        )
        # The conflict is marked inside the block.
        self.assertEqual([p4.id], [p.id for p in pars if p.has_class(CONFLICT_CLASS)])
        self.assertIn("\nfour C\n", pars[3].get_markdown())

    def test_push_during_other_write_loses_nothing(self):
        """A change saved while a push is being merged must not be lost silently.

        Simulates two simultaneous pushes: the other write happens after this
        push has read the document and merged, but before it saves the result.
        """
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-race")
        doc = self.try_create_doc(f"{root_path}/doc")
        p1, p2, p3 = (doc.document.add_paragraph(t) for t in ("one", "two", "three"))
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id
        archive = self.export_root(root_id)
        doc_id = doc.id

        text = doc_zip_text(
            [(p1.get_id(), "one"), (p2.get_id(), "two ZIP"), (p3.get_id(), "three")]
        )
        with patch.object(
            zip_import,
            "_merge_incoming_paragraphs",
            self.merge_with_other_writes(
                doc_id, [(p1.get_id(), "one other"), (p2.get_id(), "two other")]
            ),
        ):
            result = self.push_doc(root_id, archive, text)

        self.assertEqual([], result["skipped"])
        self.assertEqual(["doc"], result["marked"])
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        # The other write changed p1 only: it stays.
        # Both changed p2: TIM's text stays and the ZIP text is in a note.
        self.assertEqual(
            [
                (p1.get_id(), "one other"),
                (p2.get_id(), "two other"),
                (p3.get_id(), "three"),
            ],
            [(p.get_id(), strip_conflict_notes(p.get_markdown())) for p in pars],
        )
        self.assertEqual([p2.id], [p.id for p in pars if p.has_class(CONFLICT_CLASS)])
        self.assertIn("\ntwo ZIP\n", pars[1].get_markdown())

    def test_push_skips_document_that_keeps_changing(self):
        """If the document changes during every merge attempt, it is skipped."""
        self.login_test1()
        root_path = self.get_personal_item_path("zip-merge-race-skip")
        doc = self.try_create_doc(f"{root_path}/doc")
        p1 = doc.document.add_paragraph("one")
        root = Folder.find_by_path(root_path)
        assert root is not None
        root_id = root.id
        archive = self.export_root(root_id)
        doc_id = doc.id

        writes = [
            (p1.get_id(), f"one other {i}")
            for i in range(zip_import.MAX_MERGE_ATTEMPTS)
        ]
        with patch.object(
            zip_import,
            "_merge_incoming_paragraphs",
            self.merge_with_other_writes(doc_id, writes, one_per_call=True),
        ):
            result = self.push_doc(
                root_id, archive, doc_zip_text([(p1.get_id(), "one ZIP")])
            )

        self.assertEqual(
            [
                {
                    "path": "doc",
                    "reason": "The document changed in TIM during the import; try again.",
                }
            ],
            result["skipped"],
        )
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        self.assertEqual([writes[-1][1]], [p.get_markdown() for p in pars])

    @staticmethod
    def merge_with_other_writes(
        doc_id: int, writes: list[tuple[str, str]], one_per_call: bool = False
    ):
        """Return a merge function that lets another writer change the document.

        The writes happen after the merge has read the document, as if another
        request saved them at the same time.

        :param doc_id: ID of the document that the other writer changes.
        :param writes: (paragraph id, new markdown) pairs, used in order.
        :param one_per_call: Do one write per merge call instead of all on the
            first call.
        :return: Replacement for zip_import._merge_incoming_paragraphs.
        """
        real_merge = zip_import._merge_incoming_paragraphs
        pending = list(writes)

        def merge(*args, **kwargs):
            merged = real_merge(*args, **kwargs)
            todo = pending[:1] if one_per_call else list(pending)
            del pending[: len(todo)]
            other = DocEntry.find_by_id(doc_id)
            assert other is not None
            for par_id, md in todo:
                other.document.modify_paragraph(par_id, md)
            return merged

        return merge
