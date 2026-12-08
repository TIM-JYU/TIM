import io
import json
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

            count = tim_sync.extract_pull_zip(root, buf.getvalue())
            self.assertEqual(count, 1)
            self.assertEqual(
                (root / "doc.md").read_text(encoding="utf-8"), "new-with-id"
            )
            self.assertEqual(
                (root / "tim_sync.py").read_text(encoding="utf-8"), "local-script"
            )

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
