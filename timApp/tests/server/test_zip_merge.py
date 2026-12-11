"""Tests for 3-way merging when a ZIP exported from TIM is imported back."""

import json
import struct
import zipfile
from datetime import datetime, timedelta
from io import BytesIO

from timApp.auth.accesstype import AccessType
from timApp.document.block_merge_warnings import CONFLICT_ATTR, CONFLICT_TYPE_ATTR
from timApp.document.docentry import DocEntry
from timApp.document.documentwriter import DocumentWriter
from timApp.folder.folder import Folder
from timApp.item.zip_export import ZIP_METADATA_NAME
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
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
        document.modify_paragraph(p2.id, "two TIM")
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
        self.assertNotIn(p3.id, [p.id for p in pars])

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

        doc.document.modify_paragraph(p1.id, "one TIM")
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
        self.assertEqual(p1.id, pars[0].id)
        self.assertEqual("one TIM", pars[0].get_markdown())
        self.assertEqual(p1.id, pars[1].get_attr(CONFLICT_ATTR))
        self.assertEqual("both_changed", pars[1].get_attr(CONFLICT_TYPE_ATTR))
        self.assertIn("one ZIP", pars[1].get_markdown())
        self.assertEqual(p2.id, pars[2].id)
        self.assertEqual(3, len(pars))

        result = upload()
        self.assertEqual(["doc"], result["marked"])
        self.assertEqual(["doc"], result["unchanged_documents"])
        pars = DocEntry.try_find_by_path(f"{root_path}/doc").document.get_paragraphs()
        self.assertEqual(3, len(pars))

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
        self.assertEqual([(p1.id, "one ZIP")], [(p.id, p.get_markdown()) for p in pars])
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
            [{"path": "doc", "reason": "Missing owner access; not deleted."}],
            result["skipped"],
        )
        self.assertIsNotNone(DocEntry.find_by_path(f"{root_path}/doc"))
