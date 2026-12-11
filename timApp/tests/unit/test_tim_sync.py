import contextlib
import io
import json
import os
import tempfile
import unittest
import zipfile
from pathlib import Path

from timApp.item import tim_sync


class TimSyncTest(unittest.TestCase):
    def test_build_push_zip_excludes_script_and_dotfiles(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / ".tim-metadata.json").write_text(
                json.dumps({"version": 1, "items": []}), encoding="utf-8"
            )
            (root / ".hidden").write_text("{}", encoding="utf-8")
            (root / "tim_sync.py").write_text("print('sync')", encoding="utf-8")
            (root / "doc.md").write_text("# Hello", encoding="utf-8")
            sub = root / "sub"
            sub.mkdir()
            (sub / "nested.md").write_text("Nested", encoding="utf-8")

            raw = tim_sync.build_push_zip(root)
            with zipfile.ZipFile(io.BytesIO(raw), "r") as zf:
                names = set(zf.namelist())
                self.assertIn(".tim-metadata.json", names)
                self.assertIn("doc.md", names)
                self.assertIn("sub/", names)
                self.assertIn("sub/nested.md", names)
                self.assertNotIn("tim_sync.py", names)
                self.assertNotIn(".hidden", names)

    def test_extract_pull_zip_preserves_script(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "tim_sync.py").write_text("local-script", encoding="utf-8")
            (root / "doc.md").write_text("old", encoding="utf-8")

            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w", zipfile.ZIP_DEFLATED) as zf:
                zf.writestr("doc.md", "new-with-id")
                zf.writestr("tim_sync.py", "overwrite-attempt")

            updated, backed_up = tim_sync.extract_pull_zip(root, buf.getvalue())
            self.assertEqual(["doc.md"], updated)
            self.assertEqual([], backed_up)
            self.assertEqual(
                (root / "doc.md").read_text(encoding="utf-8"), "new-with-id"
            )
            self.assertEqual(
                (root / "tim_sync.py").read_text(encoding="utf-8"), "local-script"
            )

    def test_extract_pull_zip_keeps_protected_files_and_metadata(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "sub").mkdir()
            (root / "sub" / "doc").write_text("local edit", encoding="utf-8")
            (root / "other").write_text("old", encoding="utf-8")
            old_item = {"path": "sub/doc", "doc_id": 5, "exported_at": "old"}
            (root / ".tim-metadata.json").write_text(
                json.dumps({"version": 1, "items": [old_item]}), encoding="utf-8"
            )

            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w", zipfile.ZIP_DEFLATED) as zf:
                zf.writestr("sub/", "")
                zf.writestr("sub/doc", "tim version")
                zf.writestr("other", "new")
                zf.writestr(
                    ".tim-metadata.json",
                    json.dumps(
                        {
                            "version": 1,
                            "source": {"url": "https://tim.example"},
                            "items": [
                                {"path": "sub/doc", "doc_id": 5, "exported_at": "new"},
                                {"path": "other", "doc_id": 6, "exported_at": "new"},
                            ],
                        }
                    ),
                )

            updated, backed_up = tim_sync.extract_pull_zip(
                root, buf.getvalue(), {"sub/doc"}
            )

            self.assertEqual(["other"], updated)
            self.assertEqual([], backed_up)
            self.assertEqual(
                "local edit", (root / "sub" / "doc").read_text(encoding="utf-8")
            )
            self.assertEqual(
                "tim version",
                (root / ".tim-remote" / "sub" / "doc").read_text(encoding="utf-8"),
            )
            self.assertEqual("new", (root / "other").read_text(encoding="utf-8"))
            metadata = json.loads(
                (root / ".tim-metadata.json").read_text(encoding="utf-8")
            )
            items = {i["path"]: i for i in metadata["items"]}
            self.assertEqual(old_item, items["sub/doc"])
            self.assertEqual("new", items["other"]["exported_at"])
            self.assertEqual("https://tim.example", metadata["source"]["url"])

            raw = tim_sync.build_push_zip(root)
            with zipfile.ZipFile(io.BytesIO(raw), "r") as zf:
                self.assertFalse(
                    any(n.startswith(".tim-remote") for n in zf.namelist())
                )

    def test_not_fully_pushed_paths(self):
        raw = json.dumps(
            {
                "skipped": [{"path": "a", "reason": "x"}, "bad"],
                "partial": [{"path": "b", "reason": "y"}],
                "marked": ["c"],
            }
        ).encode("utf-8")
        self.assertEqual(({"a"}, {"b"}), tim_sync.not_fully_pushed_paths(raw))
        self.assertEqual((set(), set()), tim_sync.not_fully_pushed_paths(b"[]"))
        self.assertEqual(
            (set(), set()), tim_sync.not_fully_pushed_paths(b"not json")
        )

    def test_extract_pull_zip_backs_up_partially_pushed_files(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "a").write_text("local edit", encoding="utf-8")
            (root / "same").write_text("unchanged", encoding="utf-8")
            (root / ".tim-metadata.json").write_text(
                json.dumps({"version": 1, "items": [{"path": "a"}]}),
                encoding="utf-8",
            )
            new_metadata = {
                "version": 1,
                "items": [{"path": "a", "doc_id": 1, "exported_at": "new"}],
            }
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w", zipfile.ZIP_DEFLATED) as zf:
                zf.writestr("a", "tim version")
                zf.writestr("same", "unchanged")
                zf.writestr(".tim-metadata.json", json.dumps(new_metadata))

            updated, backed_up = tim_sync.extract_pull_zip(
                root, buf.getvalue(), backup={"a", "same"}
            )

            self.assertEqual(["a"], updated)
            self.assertEqual(["a"], backed_up)
            self.assertEqual("tim version", (root / "a").read_text(encoding="utf-8"))
            self.assertEqual(
                "local edit",
                (root / ".tim-local" / "a").read_text(encoding="utf-8"),
            )
            self.assertFalse((root / ".tim-local" / "same").exists())
            metadata = json.loads(
                (root / ".tim-metadata.json").read_text(encoding="utf-8")
            )
            self.assertEqual(new_metadata, metadata)

    def test_extract_pull_zip_skips_unchanged_files(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            same = root / "same"
            same.write_text("unchanged", encoding="utf-8")
            os.utime(same, (1_000_000, 1_000_000))
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w", zipfile.ZIP_DEFLATED) as zf:
                zf.writestr("same", "unchanged")
                zf.writestr("new", "added in TIM")
                zf.writestr(".tim-metadata.json", '{"version": 1, "items": []}')

            updated, backed_up = tim_sync.extract_pull_zip(root, buf.getvalue())

            self.assertEqual(["new"], updated)
            self.assertEqual([], backed_up)
            self.assertEqual(1_000_000, same.stat().st_mtime)
            self.assertTrue((root / ".tim-metadata.json").is_file())

    def test_get_source_config_reads_metadata(self):
        cfg = tim_sync.get_source_config(
            {
                "version": 1,
                "source": {
                    "url": "https://tim.example/",
                    "folder": "/kurssi/sivu/",
                    "user": "vesal",
                },
                "items": [],
            }
        )
        self.assertEqual(
            cfg,
            {
                "url": "https://tim.example",
                "folder": "kurssi/sivu",
                "username": "vesal",
            },
        )
        self.assertIsNone(tim_sync.get_source_config({"version": 1, "items": []}))

    def test_encode_multipart_includes_fields_and_file(self):
        ctype, body = tim_sync.encode_multipart(
            {"username": "vesal", "folder": "kurssi"},
            {"file": ("transfer.zip", b"PK\x03\x04")},
        )
        self.assertTrue(ctype.startswith("multipart/form-data; boundary="))
        self.assertIn(b'name="username"\r\n\r\nvesal\r\n', body)
        self.assertIn(b'name="folder"\r\n\r\nkurssi\r\n', body)
        self.assertIn(b'filename="transfer.zip"', body)
        self.assertIn(b"PK\x03\x04", body)

    def _push_output(self, data, config=None) -> str:
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            tim_sync.print_push_result(json.dumps(data).encode("utf-8"), config)
        return out.getvalue()

    def test_print_push_result_counts_and_issues(self):
        output = self._push_output(
            {
                "imported": ["a", "b", "c", "sub/"],
                "created_documents": ["a"],
                "updated_documents": ["b", "c"],
                "unchanged_documents": ["d"],
                "created_folders": ["sub"],
                "skipped": [{"path": "x", "reason": "Missing edit access."}],
                "partial": [{"path": "c", "reason": "ZIP is older.", "url": "/view/c"}],
                "rights_issues": [{"path": "a", "reason": "Group not found: g"}],
                "marked": [],
            }
        )
        self.assertIn(
            "Push completed: 2 updated, 1 created, 1 unchanged, "
            "1 folders created, 1 skipped.",
            output,
        )
        self.assertIn("Skipped: x: Missing edit access.", output)
        self.assertIn("Partial: c: ZIP is older.", output)
        self.assertIn("Rights: a: Group not found: g", output)
        self.assertNotIn("TODO", output)

    def test_print_push_result_marked_documents_and_pull_hint(self):
        output = self._push_output(
            {"updated_documents": ["sub/doc"], "marked": ["sub/doc"]},
            {"url": "https://tim.example", "folder": "kurssi", "username": "u"},
        )
        self.assertIn("sub/doc: https://tim.example/view/kurssi/sub/doc", output)
        self.assertIn("run pull", output)

    def test_print_push_result_merge_summary(self):
        output = self._push_output(
            {
                "updated_documents": ["a", "b"],
                "summary": {
                    "b": {"changed": 0, "added": 0, "deleted": 0, "moved": 0, "conflicts": 0},
                    "a": {"changed": 1, "added": 2, "deleted": 0, "moved": 1, "conflicts": 1},
                },
            }
        )
        self.assertIn("  a: 1 changed, 2 added, 1 moved, 1 conflict\n", output)
        self.assertNotIn("  b:", output)

    def test_print_push_result_non_json(self):
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            tim_sync.print_push_result(b"not json")
        self.assertEqual("Push succeeded.\n", out.getvalue())
