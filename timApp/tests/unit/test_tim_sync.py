import ast
import contextlib
import hashlib
import io
import json
import os
import re
import shutil
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path
from typing import Any
from unittest import mock

from timApp.item import tim_sync
from timApp.util.safe_regex import compile_user_regex


def only_backup(root: Path) -> Path:
    """Give the only backup folder of a local folder.

    :param root: The local folder.
    :return: The folder of the run that replaced files.
    """
    (folder,) = (root / tim_sync.LOCAL_BACKUP_DIR).iterdir()
    return folder


def sent_metadata(root: Path, items: list[dict]) -> dict:
    """Write local metadata and return the metadata that a push sends.

    :param root: The local folder.
    :param items: Items of the local metadata.
    :return: The metadata in the push ZIP.
    """
    (root / ".tim-metadata.json").write_text(
        json.dumps({"version": 1, "items": items}), encoding="utf-8"
    )
    raw = tim_sync.build_push_zip(root)
    with zipfile.ZipFile(io.BytesIO(raw), "r") as zf:
        return json.loads(zf.read(".tim-metadata.json"))


# The key in the configuration of a transfer.
KEY = {"key": "k", "pin": "p"}


class TimSyncTest(unittest.TestCase):
    def test_build_push_zip_marks_documents_unchanged_since_pull(self):
        """A document whose file has the SHA-1 of the pull is marked."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "same").write_bytes(b"Koira")
            (root / "edited").write_bytes(b"Kissa")
            (root / "old").write_bytes(b"Kana")
            items = [
                {
                    "path": "same",
                    "type": "document",
                    "sha1": hashlib.sha1(b"Koira").hexdigest(),
                },
                {
                    "path": "edited",
                    "type": "document",
                    "sha1": hashlib.sha1(b"Hevonen").hexdigest(),
                    "unchanged_since_base": True,
                },
                {"path": "old", "type": "document", "unchanged_since_base": True},
            ]
            sent = sent_metadata(root, items)
            marked = {
                item["path"]: item.get("unchanged_since_base") for item in sent["items"]
            }
            self.assertEqual({"same": True, "edited": None, "old": None}, marked)

    def test_local_files_read_only_changed_files(self):
        """A file of the same size and time takes its SHA-1 from the cache."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "k.png").write_bytes(b"PNG")
            first = tim_sync.local_files(root)
            self.assertEqual(hashlib.sha1(b"PNG").hexdigest(), first["k.png"][0])
            cache = json.loads((root / tim_sync.HASH_CACHE_FILE).read_text())
            cache["k.png"][2] = "0" * 40
            (root / tim_sync.HASH_CACHE_FILE).write_text(json.dumps(cache))
            self.assertEqual("0" * 40, tim_sync.local_files(root)["k.png"][0])
            # Another size or time: read again.
            (root / "k.png").write_bytes(b"PNG2")
            self.assertEqual(
                hashlib.sha1(b"PNG2").hexdigest(),
                tim_sync.local_files(root)["k.png"][0],
            )
            # A pull that writes the file caches what it wrote.
            archive = io.BytesIO()
            with zipfile.ZipFile(archive, "w") as zf:
                zf.writestr("k.png", b"PNG3")
            tim_sync.extract_pull_zip(root, archive.getvalue())
            cache = json.loads((root / tim_sync.HASH_CACHE_FILE).read_text())
            self.assertEqual(hashlib.sha1(b"PNG3").hexdigest(), cache["k.png"][2])
            self.assertEqual(
                hashlib.sha1(b"PNG3").hexdigest(),
                tim_sync.local_files(root)["k.png"][0],
            )
            # A file that is gone leaves the cache.
            (root / "k.png").unlink()
            tim_sync.local_files(root)
            self.assertEqual({}, tim_sync.read_hash_cache(root))

    def test_build_push_zip_drops_ignored_items_from_metadata(self):
        """TIM must not take the items left out by .timignore as deleted."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / ".timignore").write_text("/*\n!/a\n", encoding="utf-8")
            (root / "a").write_bytes(b"A")
            (root / "b").write_bytes(b"B")
            items = [
                {"path": "a", "type": "document"},
                {"path": "a[en-US]", "type": "document"},
                {"path": "b", "type": "document"},
                {"path": "sub", "type": "folder"},
            ]
            sent = sent_metadata(root, items)
            self.assertEqual(
                ["a", "a[en-US]"], [item["path"] for item in sent["items"]]
            )

    def test_issues_are_printed_under_their_reason(self):
        """Structure errors and the files of a document say the reason once."""
        out = io.StringIO()
        with contextlib.redirect_stdout(out):
            tim_sync._print_issues(
                "Skipped",
                [
                    {"path": "r1", "reason": "Broken.", "issues": ["e1", "e2"]},
                    {"path": "r2", "reason": "Broken.", "issues": ["e3"]},
                    {"path": "f1", "reason": "Missing.", "document": "d"},
                    {"path": "f2", "reason": "Missing.", "document": "d"},
                    {"path": "x", "reason": "Other."},
                ],
            )
        self.assertEqual(
            [
                "  Skipped: x: Other.",
                "  Skipped: Broken.",
                "    r1",
                "        - e1",
                "        - e2",
                "    r2",
                "        - e3",
                "  Skipped: Missing.",
                "    d:",
                "      f1",
                "      f2",
            ],
            out.getvalue().splitlines(),
        )

    def test_exception_for_a_folder_keeps_its_contents(self):
        """ "/*" and "!/moniste*" keep only moniste* at the top, whole."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / ".timignore").write_text("/*\n!/moniste*\n", encoding="utf-8")
            # TIM must accept the pattern too.
            pattern = compile_user_regex(tim_sync.ignore_pattern(root, "k") or "")
            for path, ignored in [
                ("moniste", False),
                ("moniste/a", False),
                ("moniste/sub/b", False),
                ("moniste-1", False),
                ("muu", True),
                ("muu/c", True),
                ("d", True),
            ]:
                with self.subTest(path=path):
                    self.assertEqual(ignored, tim_sync.is_ignored_by_rules(root, path))
                    self.assertEqual(ignored, bool(pattern.search(f"k/{path}")))
            # The files of a document are ignored with it.
            for path, is_dir, ignored in [
                ("local.files", True, False),
                ("local.files/moniste", True, False),
                ("local.files/moniste/k.png", False, False),
                ("local.files/moniste[en-US]/k.png", False, False),
                ("local.files/muu", True, True),
                ("local.files/muu/k.png", False, True),
                ("moniste/local.files/b/k.png", False, False),
                ("k.png", False, True),
            ]:
                with self.subTest(path=path):
                    self.assertEqual(
                        ignored, tim_sync.is_ignored_by_rules(root, path, is_dir)
                    )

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
        self.assertEqual((set(), set()), tim_sync.not_fully_pushed_paths(b"not json"))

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
                (only_backup(root) / "a").read_text(encoding="utf-8"),
            )
            self.assertFalse((only_backup(root) / "same").exists())
            metadata = json.loads(
                (root / ".tim-metadata.json").read_text(encoding="utf-8")
            )
            self.assertEqual(new_metadata, metadata)

    def test_times_in_a_zip_are_in_utc(self):
        """A file keeps its time in a ZIP also if the ZIP is read in another
        time zone; without the time in UTC, the time is that of this computer."""
        modified = 1_780_000_001
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "a").write_text("text", encoding="utf-8")
            os.utime(root / "a", (modified, modified))
            data = tim_sync.build_push_zip(root)
            with zipfile.ZipFile(io.BytesIO(data)) as zf:
                info = zf.getinfo("a")
            without = zipfile.ZipInfo("a", info.date_time)
            # As written in another time zone.
            info.date_time = (2000, 1, 1, 0, 0, 0)
            self.assertEqual(modified, tim_sync.zip_entry_time(info))
            self.assertAlmostEqual(modified, tim_sync.zip_entry_time(without), delta=2)

            out = io.BytesIO()
            with zipfile.ZipFile(out, "w") as zf:
                zf.writestr(info, "new text")
            tim_sync.extract_pull_zip(root, out.getvalue())
            self.assertEqual(modified, (root / "a").stat().st_mtime)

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

    @staticmethod
    def _push_output(data, config=None) -> str:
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

    def test_print_push_result_lists_structure_errors(self):
        """The reason, then the document and each error on a line of its own,
        then the source address."""
        output = self._push_output(
            {
                "skipped": [
                    {
                        "path": "rikki",
                        "reason": "The document has errors in its structure.",
                        "issues": ["Area without end", "Duplicate task id 't'"],
                        "source_url": "https://other.tim/view/k/rikki",
                    }
                ],
            }
        )
        self.assertIn(
            "  Skipped: The document has errors in its structure.\n"
            "    rikki\n"
            "        - Area without end\n"
            "        - Duplicate task id 't'\n"
            "        https://other.tim/view/k/rikki\n",
            output,
        )

    def test_print_push_result_files(self):
        output = self._push_output(
            {
                "attached_files": [{"path": "sub/kuva.png", "document": "sub/doc"}],
                "unchanged_files": [{"path": "a.pdf", "document": "files"}],
                "file_counts": {"all": 2, "attached": 1},
            }
        )
        self.assertIn("Files: 2, of which attached now 1.\n", output)
        self.assertIn("  sub/kuva.png -> sub/doc\n", output)
        self.assertNotIn("a.pdf", output)
        output = self._push_output(
            {"missing_files": [{"document": "aikataulu", "path": "kuvat/u.png"}]}
        )
        self.assertIn("not found:\n  aikataulu: kuvat/u.png\n", output)
        self.assertNotIn("Files:", self._push_output({"updated_documents": ["a"]}))

    def test_print_push_result_marked_documents_and_pull_hint(self):
        output = self._push_output(
            {"updated_documents": ["sub/doc"], "marked": ["sub/doc"]},
            {"url": "https://tim.example", "folder": "kurssi", "username": "u"},
        )
        self.assertIn("sub/doc: https://tim.example/view/kurssi/sub/doc", output)
        self.assertIn("then pull", tim_sync.REPORT.tasks[-1])

    def test_print_push_result_merge_summary(self):
        output = self._push_output(
            {
                "updated_documents": ["a", "b"],
                "summary": {
                    "b": {
                        "changed": 0,
                        "added": 0,
                        "deleted": 0,
                        "moved": 0,
                        "conflicts": 0,
                    },
                    "a": {
                        "changed": 1,
                        "added": 2,
                        "deleted": 0,
                        "moved": 1,
                        "conflicts": 1,
                    },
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

    def test_split_urls_normalizes_and_drops_duplicates(self):
        self.assertEqual(
            ["https://a.example", "https://b.example"],
            tim_sync.split_urls(
                " https://a.example/, https://b.example ,,https://a.example"
            ),
        )

    def test_get_source_config_with_several_urls(self):
        cfg = tim_sync.get_source_config(
            {
                "source": {
                    "url": "https://a.example/, https://b.example",
                    "folder": "kurssi",
                    "user": "u",
                }
            }
        )
        assert cfg is not None
        self.assertEqual("https://a.example,https://b.example", cfg["url"])

    def test_do_push_sends_force_only_when_given(self):
        config = {"url": "https://a.example", "folder": "f", "username": "u", **KEY}
        with tempfile.TemporaryDirectory() as tmp:
            for force in (False, True):
                with mock.patch.object(
                    tim_sync, "post_multipart", return_value=(200, b"{}")
                ) as post, contextlib.redirect_stdout(io.StringIO()):
                    tim_sync.do_push(Path(tmp), config, force)
                fields = post.call_args.args[2]
                self.assertEqual(force, fields.get("force") == "true")
                self.assertEqual(force, "force" in fields)
                # Deletions follow the per-document Base only without force.
                self.assertEqual(not force, fields.get("sync_deletions") == "true")

    def test_do_push_sends_allow_deletions_only_when_given(self):
        """TIM may delete a large part of the folder only when asked."""
        config = {"url": "https://a.example", "folder": "f", "username": "u", **KEY}
        with tempfile.TemporaryDirectory() as tmp:
            for allow in (False, True):
                with mock.patch.object(
                    tim_sync, "post_multipart", return_value=(200, b"{}")
                ) as post, contextlib.redirect_stdout(io.StringIO()):
                    tim_sync.do_push(Path(tmp), config, allow_deletions=allow)
                fields = post.call_args.args[2]
                self.assertEqual(allow, "allow_deletions" in fields)

    def test_do_push_leaves_out_files_that_tim_has(self):
        config = {"url": "https://a.example", "folder": "f", "username": "u", **KEY}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / tim_sync.METADATA_FILE).write_text(
                json.dumps(
                    {"version": 1, "items": [{"path": "lib.js", "type": "document"}]}
                ),
                encoding="utf-8",
            )
            (root / "doc").write_text("text", encoding="utf-8")
            (root / "lib.js").write_text("f()", encoding="utf-8")
            (root / "kuva.png").write_bytes(b"png")
            (root / "uusi.png").write_bytes(b"new")
            (root / "1901_kuva").write_bytes(b"old\0")
            (root / "aaltoalvari").write_bytes(b"\x89PNG\0")
            files = tim_sync.local_files(root)
            self.assertEqual(
                {"kuva.png", "uusi.png", "1901_kuva", "aaltoalvari"}, set(files)
            )
            responses = [
                (200, json.dumps({"known": ["kuva.png", "1901_kuva", "x"]}).encode()),
                (200, b"{}"),
            ]
            with mock.patch.object(
                tim_sync, "post_multipart", side_effect=responses
            ) as post, contextlib.redirect_stdout(io.StringIO()):
                tim_sync.do_push(root, config)
            self.assertEqual("/api/zip-transfer/files", post.call_args_list[0].args[1])
            archive = post.call_args_list[1].args[3]["file"][1]
            with zipfile.ZipFile(io.BytesIO(archive)) as zf:
                names = set(zf.namelist())
                manifest = json.loads(zf.read(tim_sync.FILES_MANIFEST_NAME))
            self.assertIn("uusi.png", names)
            self.assertIn("lib.js", names)
            self.assertNotIn("kuva.png", names)
            self.assertNotIn("1901_kuva", names)
            self.assertEqual(sorted(files), [item["path"] for item in manifest])
            self.assertEqual(
                {"path": "uusi.png", "sha1": files["uusi.png"][0], "size": 3},
                next(item for item in manifest if item["path"] == "uusi.png"),
            )

    def test_pull_sends_local_files_and_keeps_those_left_out(self):
        """A forced pull keeps attachments that TIM left out of the ZIP."""
        config = {"url": "https://a.example", "folder": "f", "username": "u", **KEY}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "kuva.png").write_bytes(b"png")
            (root / "1901_kuva").write_bytes(b"\x89\0")
            (root / "vanha").write_text("old doc", encoding="utf-8")
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(".tim-metadata.json", '{"version": 1, "items": []}')
            with mock.patch.object(
                tim_sync, "post_multipart", return_value=(200, buf.getvalue())
            ) as post, contextlib.redirect_stdout(io.StringIO()):
                tim_sync.do_pull(root, config, force=True)
            sent = json.loads(post.call_args.args[2]["files"])
            self.assertEqual(["1901_kuva", "kuva.png"], [f["path"] for f in sent])
            self.assertTrue((root / "kuva.png").exists())
            self.assertTrue((root / "1901_kuva").exists())
            self.assertFalse((root / "vanha").exists())

    def test_skipped_file_is_copied_only_if_it_differs(self):
        """A skipped file that is the same in TIM gets no copy of the TIM version."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            copies = root / tim_sync.REMOTE_COPY_DIR
            (copies / "sub").mkdir(parents=True)
            (root / "sub").mkdir()
            for name in ("same", "sub/same", "changed"):
                (root / name).write_text("local", encoding="utf-8")
                (copies / name).write_text("old copy", encoding="utf-8")
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(".tim-metadata.json", '{"version": 1, "items": []}')
                zf.writestr("same", "local")
                zf.writestr("sub/same", "local")
                zf.writestr("changed", "TIM")
            skipped = {"same", "sub/same", "changed", "new"}
            (root / "new").write_text("not in TIM", encoding="utf-8")
            output = io.StringIO()
            with contextlib.redirect_stdout(output):
                tim_sync.apply_pull(root, buf.getvalue(), skipped)
            self.assertEqual(["changed"], [p.name for p in copies.iterdir()])
            self.assertEqual("TIM", (copies / "changed").read_text(encoding="utf-8"))
            self.assertEqual("local", (root / "changed").read_text(encoding="utf-8"))
            self.assertNotIn("same", output.getvalue())
            self.assertIn("changed", output.getvalue())
            self.assertIn("that are not in TIM:\n  new", output.getvalue())
            # Once the file is as in TIM, its copy goes too.
            (root / "changed").write_text("TIM", encoding="utf-8")
            with contextlib.redirect_stdout(io.StringIO()):
                tim_sync.apply_pull(root, buf.getvalue(), {"changed"})
            self.assertFalse(copies.exists())

    def test_pull_backs_up_only_edited_files(self):
        """A pull without a push keeps a copy of what was edited locally."""
        items = [
            {
                "path": name,
                "type": "document",
                "sha1": hashlib.sha1(b"base").hexdigest(),
            }
            for name in ("edited", "unedited", "same")
        ]
        config = {"url": "https://a.example", "folder": "f", "username": "u", **KEY}
        for only_pull in (True, False):
            with (
                self.subTest(only_pull=only_pull),
                tempfile.TemporaryDirectory() as tmp,
            ):
                root = Path(tmp)
                tim_sync.save_metadata(root, {"version": 1, "items": items})
                (root / "edited").write_bytes(b"mine")
                (root / "unedited").write_bytes(b"base")
                (root / "same").write_bytes(b"TIM")
                (root / "kuva.png").write_bytes(b"my picture")
                buf = io.BytesIO()
                with zipfile.ZipFile(buf, "w") as zf:
                    zf.writestr(".tim-metadata.json", '{"version": 1, "items": []}')
                    for name in ("edited", "unedited", "same", "kuva.png", "new"):
                        zf.writestr(name, "TIM")
                output = io.StringIO()
                with (
                    mock.patch.object(
                        tim_sync, "post_multipart", return_value=(200, buf.getvalue())
                    ),
                    contextlib.redirect_stdout(output),
                ):
                    if only_pull:
                        tim_sync.do_pull(root, config)
                    else:
                        tim_sync.apply_pull(root, buf.getvalue())
                copies = root / tim_sync.LOCAL_BACKUP_DIR
                if not only_pull:
                    self.assertFalse(copies.exists())
                    continue
                self.assertEqual(
                    {"edited": b"mine", "kuva.png": b"my picture"},
                    {p.name: p.read_bytes() for p in only_backup(root).iterdir()},
                )
                self.assertEqual(b"TIM", (root / "edited").read_bytes())
                self.assertIn("Replaced local changes", output.getvalue())

    def test_forced_pull_of_an_incomplete_zip_removes_nothing(self):
        """A file missing from an incomplete ZIP may still be in TIM."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "vanha").write_text("old doc", encoding="utf-8")
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(
                    ".tim-metadata.json",
                    '{"version": 1, "items": [], "incomplete": true}',
                )
            output = io.StringIO()
            with contextlib.redirect_stdout(output):
                tim_sync.apply_pull(root, buf.getvalue(), force=True)
            self.assertTrue((root / "vanha").exists())
            self.assertIn("were not removed", output.getvalue())

    def test_do_sync_pushes_and_pulls_in_one_request(self):
        config = {"url": "https://a.example", "folder": "f", "username": "u", **KEY}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "doc").write_text("local", encoding="utf-8")
            (root / "kuva.png").write_bytes(b"png")
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(".tim-metadata.json", '{"version": 1, "items": []}')
                zf.writestr("doc", "merged")
                zf.writestr(
                    tim_sync.SYNC_RESULT_NAME,
                    json.dumps({"updated_documents": ["doc"], "skipped": []}),
                )
            responses = [
                (200, json.dumps({"known": ["kuva.png"]}).encode()),
                (200, buf.getvalue()),
            ]
            with mock.patch.object(
                tim_sync, "post_multipart", side_effect=responses
            ) as post, contextlib.redirect_stdout(io.StringIO()) as out:
                tim_sync.do_sync(root, config)
            self.assertEqual("/api/zip-transfer/sync", post.call_args.args[1])
            self.assertIn("files", post.call_args.args[2])
            self.assertEqual("merged", (root / "doc").read_text(encoding="utf-8"))
            self.assertTrue((root / "kuva.png").exists())
            self.assertFalse((root / tim_sync.SYNC_RESULT_NAME).exists())
        self.assertIn("Push completed: 1 updated", out.getvalue())
        self.assertIn("Pull completed: 1 file updated.", out.getvalue())

    def test_unsent_files_are_those_changed_since_a_full_sync(self):
        """--fast lists the files that it does not send, and only those."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "doc").write_text("text", encoding="utf-8")
            (root / "k.png").write_bytes(b"PNG")
            (root / "j.png").write_bytes(b"JPG")
            tim_sync.local_files(root)
            self.assertEqual([], tim_sync.unsent_files(root))
            (root / "uusi.png").write_bytes(b"NEW")
            (root / "k.png").write_bytes(b"PNG2")
            # Written again with the same content: not changed.
            (root / "j.png").write_bytes(b"JPG")
            os.utime(root / "j.png", (1, 1))
            self.assertEqual(["k.png", "uusi.png"], tim_sync.unsent_files(root))
            # Listing them does not update the cache.
            self.assertEqual(["k.png", "uusi.png"], tim_sync.unsent_files(root))

    def test_fast_sync_sends_and_gets_only_documents(self):
        config = {"url": "https://a.example", "folder": "f", "username": "u", **KEY}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / tim_sync.METADATA_FILE).write_text(
                json.dumps(
                    {
                        "version": 1,
                        "items": [{"path": "doc", "type": "document"}],
                        "files_layout": "flat",
                        "files_exported_at": "2026-12-24T10:00:00+00:00",
                    }
                ),
                encoding="utf-8",
            )
            (root / "doc").write_text("local", encoding="utf-8")
            (root / "kuva.png").write_bytes(b"png")
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(
                    tim_sync.METADATA_FILE,
                    json.dumps(
                        {"version": 1, "items": [{"path": "doc", "type": "document"}]}
                    ),
                )
                zf.writestr("doc", "merged")
                zf.writestr(
                    tim_sync.SYNC_RESULT_NAME,
                    json.dumps(
                        {
                            "updated_documents": ["doc"],
                            "skipped": [],
                            "new_files_in_tim": [
                                {"path": "sub/tim.png", "document": "sub/d"}
                            ],
                        }
                    ),
                )
            with mock.patch.object(
                tim_sync, "post_multipart", return_value=(200, buf.getvalue())
            ) as post, contextlib.redirect_stdout(io.StringIO()) as out:
                tim_sync.do_sync(root, config, fast=True)
            self.assertEqual(1, post.call_count)
            self.assertEqual("/api/zip-transfer/sync", post.call_args.args[1])
            fields = post.call_args.args[2]
            self.assertEqual("true", fields["fast"])
            self.assertEqual("2026-12-24T10:00:00+00:00", fields["files_since"])
            self.assertNotIn("files", fields)
            sent = post.call_args.args[3]["file"][1]
            with zipfile.ZipFile(io.BytesIO(sent)) as zf:
                self.assertIn("doc", zf.namelist())
                self.assertNotIn("kuva.png", zf.namelist())
            self.assertEqual("merged", (root / "doc").read_text(encoding="utf-8"))
            self.assertTrue((root / "kuva.png").exists())
            kept = tim_sync.read_metadata(root)
            self.assertEqual("flat", kept["files_layout"])
            self.assertEqual("2026-12-24T10:00:00+00:00", kept["files_exported_at"])
        self.assertIn("Not sent with --fast", out.getvalue())
        self.assertIn("  kuva.png", out.getvalue())
        self.assertIn("Not pulled with --fast", out.getvalue())
        self.assertIn("  sub/tim.png (sub/d)", out.getvalue())
        self.assertIn("Pull completed: 1 file updated.", out.getvalue())

    def test_request_that_tim_does_not_know(self):
        """A TIM without a request is told of; another way is not tried."""
        config = {"url": "https://a.example", "folder": "f", "username": "u", **KEY}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "kuva.png").write_bytes(b"png")
            for run in (
                lambda: tim_sync.do_sync(root, config),
                lambda: tim_sync.do_sync(root, config, fast=True),
                lambda: tim_sync.do_push(root, config),
                lambda: tim_sync.do_pull(root, config),
            ):
                for body, wanted in (
                    (b"Not found", "Update TIM"),
                    (b"Remote folder not found.", "Remote folder not found."),
                ):
                    with (
                        mock.patch.object(
                            tim_sync, "post_multipart", return_value=(404, body)
                        ) as post,
                        contextlib.redirect_stdout(io.StringIO()),
                        self.assertRaises(SystemExit) as raised,
                    ):
                        run()
                    self.assertIn(wanted, str(raised.exception))
                    self.assertEqual(1, post.call_count)

    def test_do_push_tells_documents_deleted_in_tim(self):
        config = {"url": "https://a.example", "folder": "f", "username": "u", **KEY}
        body = json.dumps({"not_recreated": ["gone"], "skipped": []}).encode()
        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch.object(
                tim_sync, "post_multipart", return_value=(200, body)
            ), contextlib.redirect_stdout(io.StringIO()) as out:
                tim_sync.do_push(Path(tmp), config)
        self.assertIn("Not created again in TIM", out.getvalue())

    def test_pull_moves_files_deleted_in_tim_to_backup(self):
        """Only the files the push reported, and only if TIM still lacks them."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for name in ("gone", "back", "other"):
                (root / name).write_text(name, encoding="utf-8")
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(".tim-metadata.json", '{"version": 1, "items": []}')
                zf.writestr("back", "back")
            with contextlib.redirect_stdout(io.StringIO()):
                tim_sync.apply_pull(
                    root, buf.getvalue(), deleted_in_tim={"gone", "back", "../x"}
                )
            self.assertFalse((root / "gone").exists())
            backup = only_backup(root) / "gone"
            self.assertEqual("gone", backup.read_text(encoding="utf-8"))
            self.assertTrue((root / "back").exists())
            self.assertTrue((root / "other").exists())

    def test_pull_restores_skipped_documents_deleted_locally(self):
        """A skipped document missing locally comes back; others are kept."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "kept").write_text("local", encoding="utf-8")
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(".tim-metadata.json", '{"version": 1, "items": []}')
                zf.writestr("kept", "tim")
                zf.writestr("files", "tim files")
            with contextlib.redirect_stdout(io.StringIO()) as out:
                tim_sync.apply_pull(root, buf.getvalue(), {"kept", "files"})
            self.assertEqual("tim files", (root / "files").read_text(encoding="utf-8"))
            self.assertEqual("local", (root / "kept").read_text(encoding="utf-8"))
            remote = root / tim_sync.REMOTE_COPY_DIR
            self.assertEqual("tim", (remote / "kept").read_text(encoding="utf-8"))
            self.assertFalse((remote / "files").exists())
        output = out.getvalue()
        self.assertIn("Pull completed: 0 files updated.", output)
        self.assertIn(
            "Restored from TIM (deleted locally, but kept in TIM):\n  files\n", output
        )
        self.assertIn("their TIM versions are in .tim-remote/:\n  kept\n", output)

    def test_print_push_result_lists_deleted(self):
        output = self._push_output({"deleted": ["sub/", "old"]})
        self.assertIn("Moved to the TIM trash", output)
        self.assertIn("  sub/\n  old\n", output)


class TimSyncHttpTest(unittest.TestCase):
    """http is allowed only to this computer and the local network."""

    def test_only_local_hosts_are_local(self):
        """Loopback and private addresses are local; public ones are not."""
        for host in (
            "localhost",
            "127.0.0.1",
            "::1",
            "192.168.1.10",
            "10.0.0.5",
            "172.16.0.1",
            "fd00::1",
        ):
            self.assertTrue(tim_sync.is_local_host(host), host)
        for host in ("8.8.8.8", "1.1.1.1", "2001:4860:4860::8888"):
            self.assertFalse(tim_sync.is_local_host(host), host)

    def test_http_to_a_public_address_is_refused(self):
        """No connection is made with http to a public address; https and
        a local address are allowed. Nothing is sent in either case."""
        with self.assertRaises(SystemExit):
            tim_sync.open_connection("http://8.8.8.8")
        for url in ("http://127.0.0.1:1", "http://[::1]:1", "https://8.8.8.8"):
            conn, prefix = tim_sync.open_connection(url)
            conn.close()
            self.assertEqual("", prefix)


class TimSyncForcePullTest(unittest.TestCase):
    """Tests for making the local folder exactly like TIM."""

    def test_force_pull_replaces_and_moves_local_only_files(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "changed").write_text("local", encoding="utf-8")
            (root / "same").write_text("same", encoding="utf-8")
            (root / "local-only").write_text("mine", encoding="utf-8")
            (root / "gone").mkdir()
            (root / "gone" / "inner").write_text("x", encoding="utf-8")
            (root / ".git").mkdir()
            (root / ".git" / "config").write_text("git", encoding="utf-8")
            (root / "tim_sync.py").write_text("script", encoding="utf-8")
            (root / "kuva.png").write_bytes(b"png")
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(".tim-metadata.json", '{"version": 1, "items": []}')
                zf.writestr("changed", "tim")
                zf.writestr("same", "same")
                zf.writestr("sub/", "")
                zf.writestr("sub/new", "new")
            raw = buf.getvalue()

            backups = tim_sync.new_backup_folder(root)
            updated, backed_up = tim_sync.extract_pull_zip(
                root, raw, protected={"changed"}, force=True, backups=backups
            )
            removed = tim_sync.remove_local_only_files(
                root,
                {n.rstrip("/") for n in zipfile.ZipFile(io.BytesIO(raw)).namelist()},
                backups,
            )

            self.assertEqual(["changed", "sub/new"], updated)
            self.assertEqual(["changed"], backed_up)
            self.assertEqual(["gone/inner", "local-only"], removed)
            self.assertTrue((root / "kuva.png").exists())
            self.assertEqual("tim", (root / "changed").read_text(encoding="utf-8"))
            local = only_backup(root)
            self.assertEqual("local", (local / "changed").read_text(encoding="utf-8"))
            self.assertEqual("mine", (local / "local-only").read_text(encoding="utf-8"))
            self.assertEqual(
                "x", (local / "gone" / "inner").read_text(encoding="utf-8")
            )
            self.assertFalse((root / "local-only").exists())
            self.assertFalse((root / "gone").exists())
            self.assertTrue((root / "sub").is_dir())
            self.assertTrue((root / ".git" / "config").is_file())
            self.assertTrue((root / "tim_sync.py").is_file())
            self.assertFalse((root / tim_sync.REMOTE_COPY_DIR).exists())


class TimSyncWritesTest(unittest.TestCase):
    """What stays of the local files when they are replaced."""

    def setUp(self) -> None:
        """Makes an empty local folder."""
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)

    def test_every_run_keeps_its_own_backup(self):
        """A later backup of a file does not replace the earlier one."""
        for text in ("first", "second"):
            (self.root / "a").write_text(text, encoding="utf-8")
            tim_sync.remove_local_files(self.root, {"a"})
        copies = sorted((self.root / tim_sync.LOCAL_BACKUP_DIR).glob("*/a"))
        self.assertEqual(
            {"first", "second"}, {c.read_text(encoding="utf-8") for c in copies}
        )

    def test_only_old_backups_beyond_the_newest_are_deleted(self):
        """The newest backups are kept whatever their age, new ones whatever
        their number, and files that are not backups of a run always."""
        backups = self.root / tim_sync.LOCAL_BACKUP_DIR
        now = tim_sync.datetime.now()

        def make(ages: list[int]) -> list[str]:
            """Make backup folders.

            :param ages: Their ages in days.
            :return: Their names.
            """
            names = [
                (now - tim_sync.timedelta(days=age)).strftime(
                    tim_sync.BACKUP_NAME_FORMAT
                )
                for age in ages
            ]
            for name in names:
                (backups / name).mkdir(parents=True)
                (backups / name / "a").write_text("x", encoding="utf-8")
            return names

        def left() -> set[str]:
            """Delete the old backups.

            :return: The names of what is left.
            """
            tim_sync.delete_old_backups(self.root)
            return {p.name for p in backups.iterdir()}

        kept = tim_sync.BACKUPS_KEPT
        old = make([100 + i for i in range(kept)])
        (backups / "own").mkdir()
        self.assertEqual({*old, "own"}, left())
        new = make([1, 2, 3])
        self.assertEqual({*new, *old[: kept - 3], "own"}, left())
        many = make([4 + i for i in range(kept)])
        self.assertEqual({*new, *many, "own"}, left())

    def test_interrupted_write_keeps_the_old_file(self):
        """A failed write leaves the old content and no partial file."""
        path = self.root / "a"
        path.write_text("old", encoding="utf-8")
        with (
            mock.patch.object(tim_sync.os, "replace", side_effect=OSError("full")),
            self.assertRaises(OSError),
        ):
            tim_sync.write_file(path, b"new")
        self.assertEqual("old", path.read_text(encoding="utf-8"))
        self.assertEqual([path], list(self.root.iterdir()))
        # Windows does not replace an open file, so it is written in place.
        with mock.patch.object(tim_sync.os, "replace", side_effect=PermissionError):
            tim_sync.write_file(path, b"new")
        self.assertEqual("new", path.read_text(encoding="utf-8"))
        self.assertEqual([path], list(self.root.iterdir()))

    def test_interrupted_pull_keeps_the_old_base(self):
        """The metadata is written last, so that the Base is never newer than
        the files."""
        (self.root / ".tim-metadata.json").write_text('{"items": []}', encoding="utf-8")
        buf = io.BytesIO()
        with zipfile.ZipFile(buf, "w") as zf:
            zf.writestr(".tim-metadata.json", '{"items": [], "new": true}')
            zf.writestr("a", "text")
            zf.writestr("b", "text")
        write = tim_sync.write_file

        def fail_at_b(path: Path, data: bytes) -> None:
            """Write a file, but stop at b.

            :param path: The file.
            :param data: The content.
            """
            if path.name == "b":
                raise KeyboardInterrupt
            write(path, data)

        with (
            mock.patch.object(tim_sync, "write_file", fail_at_b),
            self.assertRaises(KeyboardInterrupt),
        ):
            tim_sync.extract_pull_zip(self.root, buf.getvalue())
        self.assertTrue((self.root / "a").is_file())
        self.assertNotIn("new", tim_sync.read_metadata(self.root))

    def test_pull_of_an_incomplete_zip_moves_nothing(self):
        """A document missing from an incomplete ZIP may still be in TIM, so its
        file and its Base are kept."""
        (self.root / "a").write_bytes(b"text")
        item = {
            "path": "a",
            "type": "document",
            "sha1": hashlib.sha1(b"text").hexdigest(),
        }
        for incomplete in (True, False):
            (self.root / ".tim-metadata.json").write_text(
                json.dumps({"items": [item]}), encoding="utf-8"
            )
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(
                    ".tim-metadata.json",
                    json.dumps({"items": [], "incomplete": incomplete}),
                )
            with contextlib.redirect_stdout(io.StringIO()) as out:
                tim_sync.apply_pull(self.root, buf.getvalue(), only_pull=True)
            self.assertEqual(incomplete, (self.root / "a").is_file())
            self.assertEqual(incomplete, "may still be there" in out.getvalue())
            self.assertEqual(
                [item] if incomplete else [],
                tim_sync.read_metadata(self.root)["items"],
            )

    def pull_names(self, *names: str) -> str:
        """Pull a ZIP whose documents have their names as their texts, to a disk
        that ignores the case of letters.

        :param names: Paths of the documents.
        :return: What the script printed.
        """
        buf = io.BytesIO()
        with zipfile.ZipFile(buf, "w") as zf:
            for name in names:
                zf.writestr(name, name)
            items = [{"path": n, "type": "document"} for n in names]
            zf.writestr(".tim-metadata.json", json.dumps({"items": items}))
        with (
            mock.patch.object(tim_sync, "ignores_case", return_value=True),
            contextlib.redirect_stdout(io.StringIO()) as out,
        ):
            tim_sync.apply_pull(self.root, buf.getvalue())
        return out.getvalue()

    def pushed_names(self) -> set[str]:
        """List what a push would send and what it would tell TIM to be known.

        :return: The paths of the files and of the items of the metadata.
        """
        with zipfile.ZipFile(io.BytesIO(tim_sync.build_push_zip(self.root))) as zf:
            metadata = json.loads(zf.read(".tim-metadata.json"))
            names = {n for n in zf.namelist() if not n.endswith(("/", ".json"))}
        self.assertEqual(names, {item["path"] for item in metadata["items"]})
        return names

    def test_names_that_differ_in_case(self):
        """Of Koti and koti only one is brought here, always the same, and the
        other is not told to TIM as deleted."""
        out = self.pull_names("Koti", "Sub/x", "koti", "sub/y")
        self.assertIn("  koti\n  sub/y\n", out)
        self.assertEqual({"Koti", "Sub/x"}, self.pushed_names())
        self.assertEqual("Koti", (self.root / "Koti").read_text(encoding="utf-8"))
        # The one here keeps its place although the other comes first.
        self.pull_names("koti", "Koti", "sub/y", "Sub/x")
        self.assertEqual({"Koti", "Sub/x"}, self.pushed_names())
        self.assertEqual("Koti", (self.root / "Koti").read_text(encoding="utf-8"))

    def test_file_that_differs_in_case_from_one_left_out(self):
        """TIM leaves out of the ZIP a file that is the same here. Another file
        whose name differs only in case does not take its place, and is
        not sent to TIM with its content."""
        (self.root / "Kuva.png").write_bytes(b"first")
        attachments = [
            {"path": path, "id": i, "documents": ["a"]}
            for i, path in enumerate(("Kuva.png", "kuva.png"), 1)
        ]
        items = [{"path": "a", "type": "document"}]
        too_large = [{**attachments[1], "size": 9}]
        for metadata, files in (
            ({"attachments": attachments}, {"kuva.png": "second"}),
            ({"attachments": attachments[:1], "left_out_files": too_large}, {}),
        ):
            with self.subTest(files=files):
                buf = io.BytesIO()
                with zipfile.ZipFile(buf, "w") as zf:
                    for name, text in {"a": "text", **files}.items():
                        zf.writestr(name, text)
                    zf.writestr(
                        ".tim-metadata.json", json.dumps({"items": items, **metadata})
                    )
                to_fetch: list[dict] = []
                with (
                    mock.patch.object(tim_sync, "ignores_case", return_value=True),
                    contextlib.redirect_stdout(io.StringIO()) as out,
                ):
                    tim_sync.extract_pull_zip(
                        self.root, buf.getvalue(), left_out=to_fetch
                    )
                self.assertIn("  kuva.png\n", out.getvalue())
                self.assertEqual([], to_fetch)
                images = {p.name: p.read_bytes() for p in self.root.glob("*.png")}
                self.assertEqual({"Kuva.png": b"first"}, images)
                self.assertEqual(
                    attachments[:1], tim_sync.read_metadata(self.root)["attachments"]
                )

    def test_case_of_a_name_changed_in_tim(self):
        """A document and a folder renamed in TIM only by case are renamed here."""
        self.pull_names("koti", "sub/x")
        out = self.pull_names("Koti", "Sub/X")
        self.assertNotIn("Not brought here", out)
        self.assertEqual({"Koti", "Sub/X"}, self.pushed_names())

    def test_disk_that_ignores_case_is_found(self):
        """The check agrees with the disk and leaves no files."""
        found = tim_sync.ignores_case(self.root)
        self.assertEqual([], list(self.root.iterdir()))
        (self.root / "A").write_text("x", encoding="utf-8")
        self.assertEqual((self.root / "a").exists(), found)

    def test_old_file_can_be_sent(self):
        """A ZIP has no times before 1980, but a file may."""
        for modified in (0, 5_000_000_000):
            (self.root / "a").write_text("x", encoding="utf-8")
            os.utime(self.root / "a", (modified, modified))
            info = tim_sync.zip_entry("a", self.root / "a")
            self.assertTrue(1980 <= info.date_time[0] <= 2107)
        os.utime(self.root / "a", (0, 0))
        with zipfile.ZipFile(io.BytesIO(tim_sync.build_push_zip(self.root))) as zf:
            self.assertEqual(0, tim_sync.zip_entry_time(zf.getinfo("a")))

    def test_forced_pull_removes_local_documents_with_a_dot(self):
        """A local document with an extension is moved away, but not a file that
        may be an attachment."""
        for name in ("own.md", "known.sh", "picture.png", "own.txt"):
            (self.root / name).write_text("x", encoding="utf-8")
        item = {"path": "known.sh", "type": "document"}
        (self.root / ".tim-metadata.json").write_text(
            json.dumps({"items": [item]}), encoding="utf-8"
        )
        buf = io.BytesIO()
        with zipfile.ZipFile(buf, "w") as zf:
            zf.writestr(".tim-metadata.json", '{"items": []}')
        with contextlib.redirect_stdout(io.StringIO()):
            tim_sync.apply_pull(self.root, buf.getvalue(), force=True)
        left = {p.name for p in self.root.iterdir() if not p.name.startswith(".")}
        self.assertEqual({"picture.png", "own.txt"}, left)

    def test_broken_metadata_is_told(self):
        """Broken metadata stops the script with advice."""
        (self.root / ".tim-metadata.json").write_text('{"ite', encoding="utf-8")
        with self.assertRaises(SystemExit) as raised:
            tim_sync.read_metadata(self.root)
        self.assertIn("is broken", str(raised.exception))


class TimSyncSelfUpdateTest(unittest.TestCase):
    """Tests for replacing the script with a newer version from TIM."""

    @staticmethod
    def run_update(response, old_text="old script", yes=True):
        with tempfile.TemporaryDirectory() as tmp:
            script = Path(tmp) / "tim_sync.py"
            script.write_text(old_text, encoding="utf-8")
            # The update replaces the file of the module.
            file_of_module = tim_sync.__name__ + ".__file__"
            with (
                mock.patch(file_of_module, str(script)),
                mock.patch.object(tim_sync, "post_multipart", **response) as post,
                contextlib.redirect_stdout(io.StringIO()) as out,
            ):
                updated = tim_sync.update_script("https://tim.example", yes)
            old = script.with_name("tim_sync.py.old")
            return (
                updated,
                script.read_text(encoding="utf-8"),
                old.read_text(encoding="utf-8") if old.exists() else None,
                post,
                out.getvalue(),
            )

    @staticmethod
    def reply(version, script):
        body = json.dumps({"version": version, "script": script}).encode()
        return {"return_value": (200, body)}

    def test_newer_script_replaces_the_running_one(self):
        version = tim_sync.SCRIPT_VERSION + 1
        updated, text, old, post, _ = self.run_update(self.reply(version, "new"))
        self.assertTrue(updated)
        self.assertEqual("new", text)
        self.assertEqual("old script", old)
        self.assertEqual(
            {"version": str(tim_sync.SCRIPT_VERSION)}, post.call_args.args[2]
        )

    def test_user_is_asked_before_the_update(self):
        """The script is replaced only if the user accepts it in a terminal."""
        version = tim_sync.SCRIPT_VERSION + 1
        for terminal, answer, expected in (
            (True, "", True),
            (True, "n", False),
            (False, "y", False),
            # Windows takes the empty input NUL for a terminal.
            (True, EOFError(), False),
        ):
            with (
                self.subTest(terminal=terminal, answer=answer),
                mock.patch.object(tim_sync.sys, "stdin") as stdin,
                mock.patch("builtins.input", side_effect=[answer]) as ask,
            ):
                stdin.isatty.return_value = terminal
                updated, text, _, _, out = self.run_update(
                    self.reply(version, "new"), yes=False
                )
                self.assertEqual(expected, updated)
                self.assertEqual("new" if expected else "old script", text)
                self.assertEqual(terminal, ask.called)
                no_answer = not terminal or isinstance(answer, EOFError)
                self.assertEqual(no_answer, "Run with --yes to update." in out)

    def test_no_update_from_a_tim_without_a_saved_key(self):
        """The metadata of a folder from someone else cannot name the TIM whose
        script is run: it must have a key saved by the user."""
        source = {"url": "https://a.example", "folder": "f", "user": "u"}
        for saved, asked in ((None, False), (("k", "p"), True)):
            with (
                self.subTest(saved=saved),
                mock.patch("sys.argv", ["tim_sync.py", "--pull"]),
                mock.patch.object(
                    tim_sync, "read_metadata", return_value={"source": source}
                ),
                mock.patch.object(tim_sync, "load_credentials", return_value=saved),
                mock.patch.object(tim_sync, "get_credentials", return_value=("k", "p")),
                mock.patch.object(
                    tim_sync, "update_script", return_value=False
                ) as update,
                mock.patch.object(tim_sync, "do_pull") as pull,
                contextlib.redirect_stdout(io.StringIO()) as out,
            ):
                tim_sync.main()
            pull.assert_called_once()
            self.assertEqual(asked, update.called)
            self.assertEqual(not asked, "No key is saved" in out.getvalue())

    def test_same_or_older_version_is_kept(self):
        for version in (tim_sync.SCRIPT_VERSION, tim_sync.SCRIPT_VERSION - 1):
            updated, text, old, _, _ = self.run_update(self.reply(version, "other"))
            self.assertFalse(updated)
            self.assertEqual("old script", text)
            self.assertIsNone(old)

    def test_failed_check_does_not_stop_the_sync(self):
        for response in (
            {"side_effect": OSError("no network")},
            {"return_value": (404, b"Not found")},
            {"return_value": (200, b"not json")},
        ):
            updated, text, _, _, out = self.run_update(response)
            self.assertFalse(updated)
            self.assertEqual("old script", text)
            self.assertIn("Could not check for a newer tim_sync.py", out)

    def test_main_reruns_the_updated_script(self):
        metadata = {"source": {"url": "https://a.example", "folder": "f", "user": "u"}}
        with (
            mock.patch("sys.argv", ["tim_sync.py", "--pull"]),
            mock.patch.object(tim_sync, "read_metadata", return_value=metadata),
            mock.patch.object(tim_sync, "load_credentials", return_value=("k", "p")),
            mock.patch.object(tim_sync, "update_script", return_value=True),
            mock.patch.object(tim_sync, "do_pull") as pull,
            mock.patch.object(tim_sync.subprocess, "run") as run,
        ):
            run.return_value.returncode = 0
            with self.assertRaises(SystemExit):
                tim_sync.main()
        pull.assert_not_called()
        command = run.call_args.args[0]
        self.assertEqual(["--pull", "--no-self-update"], command[2:])

    def test_status_offers_a_newer_script(self):
        """--status shows the version, and updates the script as a sync does."""
        metadata = {"source": {"url": "https://a.example", "folder": "f", "user": "u"}}
        for extra, key, updated, asked in (
            ([], ("k", "p"), False, True),
            ([], ("k", "p"), True, True),
            ([], None, False, False),
            (["--no-self-update"], ("k", "p"), False, False),
        ):
            with (
                self.subTest(extra=extra, key=key, updated=updated),
                mock.patch("sys.argv", ["tim_sync.py", "--status", *extra]),
                mock.patch.object(tim_sync, "read_metadata", return_value=metadata),
                mock.patch.object(tim_sync, "load_credentials", return_value=key),
                mock.patch.object(
                    tim_sync, "update_script", return_value=updated
                ) as update,
                mock.patch.object(
                    tim_sync, "rerun_script", side_effect=SystemExit(0)
                ) as rerun,
                mock.patch.object(tim_sync, "do_sync") as sync,
                contextlib.redirect_stdout(io.StringIO()) as out,
            ):
                if updated:
                    with self.assertRaises(SystemExit):
                        tim_sync.main()
                else:
                    tim_sync.main()
                self.assertEqual(asked, update.called)
                self.assertEqual(updated, rerun.called)
                sync.assert_not_called()
                # The newer script shows the status after an update.
                self.assertEqual(
                    not updated, f"version {tim_sync.SCRIPT_VERSION}" in out.getvalue()
                )

    def test_script_check_does_not_wait_long(self):
        """A TIM that does not answer does not stop the script."""
        with (
            mock.patch.object(
                tim_sync, "post_multipart", side_effect=TimeoutError("timed out")
            ) as post,
            contextlib.redirect_stdout(io.StringIO()) as out,
        ):
            self.assertFalse(tim_sync.update_script("https://a.example"))
        self.assertLessEqual(post.call_args.kwargs["timeout"], 15)
        self.assertIn("Could not check for a newer", out.getvalue())

    def test_main_updates_before_it_reads_an_option_of_a_newer_script(self):
        metadata = {"source": {"url": "https://a.example", "folder": "f", "user": "u"}}
        with (
            mock.patch("sys.argv", ["tim_sync.py", "--newer-option", "a"]),
            mock.patch.object(tim_sync, "read_metadata", return_value=metadata),
            mock.patch.object(tim_sync, "load_credentials", return_value=("k", "p")),
            mock.patch.object(tim_sync, "update_script", return_value=True) as update,
            mock.patch.object(tim_sync.subprocess, "run") as run,
        ):
            run.return_value.returncode = 0
            with self.assertRaises(SystemExit) as raised:
                tim_sync.main()
        update.assert_called_once_with("https://a.example", False)
        self.assertEqual(0, raised.exception.code)
        command = run.call_args.args[0]
        self.assertEqual(["--newer-option", "a", "--no-self-update"], command[2:])
        # Without an update, the unknown option stops the script.
        with (
            mock.patch("sys.argv", ["tim_sync.py", "--newer-option"]),
            mock.patch.object(tim_sync, "read_metadata", return_value=metadata),
            mock.patch.object(tim_sync, "may_update_from", return_value=False),
            contextlib.redirect_stderr(io.StringIO()),
        ):
            with self.assertRaises(SystemExit) as raised:
                tim_sync.main()
        self.assertEqual(2, raised.exception.code)


class FakeKeyring:
    """A keyring in memory."""

    def __init__(self):
        self.saved: dict[tuple[str, str], str] = {}

    def get_password(self, service, username):
        return self.saved.get((service, username))

    def set_password(self, service, username, password):
        self.saved[(service, username)] = password


class TimSyncExcludeTest(unittest.TestCase):
    def test_exclusion_pattern_of_metadata_is_sent(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            # Thumbs.db and desktop.ini are always left out.
            only_defaults = tim_sync.exclude_fields(root, "k")["exclude"]
            self.assertIn("Thumbs", only_defaults)
            (root / ".tim-metadata.json").write_text(
                json.dumps({"version": 1, "items": [], "exclude": "drafts"}),
                encoding="utf-8",
            )
            self.assertEqual(
                {"exclude": f"(?:drafts)|(?:{only_defaults})"},
                tim_sync.exclude_fields(root, "k"),
            )


class TimSyncNewTranslationTest(unittest.TestCase):
    """--new-translation makes an empty translation without TIM."""

    def setUp(self) -> None:
        """Make a folder with one document."""
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.addCleanup(tim_sync._outside_work.clear)
        self.addCleanup(tim_sync._work.clear)
        self.root = Path(directory.name)
        (self.root / "a").write_bytes(b'#- {id="aaa"}\ntext\n')

    def make(self, *names: str, language: str = "en-US") -> str:
        """Make translations.

        :param names: The documents.
        :param language: The language.
        :return: What was printed.
        """
        with contextlib.redirect_stdout(io.StringIO()) as out:
            tim_sync.new_translations(self.root, language, list(names))
        return out.getvalue()

    def test_blocks(self):
        """Every block gets a reference; areas and settings are kept."""
        text = (
            "\n"
            '``` {settings="" id="s"}\n# not a heading\n```\n'
            '# Heading {#anchor .class id="h"}\n\ntext {id="no"}\n'
            '```` {id="c" plugin="csPlugin" stem="a \\"b\\" {c} id=x"}\n'
            "```\n#- {no}\n<<<<<<< [conflict]\n```\n````\n"
            '#- {area="z" collapse="true" id="a1"}\n'
            '#- {area_end="z" id="a2"}\n'
            '~~~ {id="t"}\n# no\n~~~\n'
            '#- {rd="12" rp="xyz" id="q"}\n'
        )
        self.assertEqual(
            (
                '#- {r="tr" rp="s" settings=""}\n\n'
                '#- {r="tr" rp="h"}\n\n'
                '#- {r="tr" rp="c"}\n\n'
                '#- {r="tr" rp="a1" area="z"}\n\n'
                '#- {r="tr" rp="a2" area_end="z"}\n\n'
                '#- {r="tr" rp="t"}\n\n'
                '#- {r="tr" rp="q"}\n',
                7,
            ),
            tim_sync.translation_template(text),
        )

    def test_block_without_an_id(self):
        """Nothing can refer to a block that TIM has not seen."""
        for text in (
            "text",
            'text\n#- {id="a"}',
            '#- {id="a"}\n\n# New',
            '#- {id="a"}\n#-\nb',
            '#- {id="a"}\n```\ncode\n```',
            " \n",
            '#- {id="a"}\n<<<<<<< [conflict]\nx',
        ):
            with self.subTest(text), self.assertRaises(ValueError):
                tim_sync.translation_template(text)

    def test_files(self):
        """The name has the language before .md."""
        (self.root / "b.md").write_bytes(b'\xef\xbb\xbf#- {id="b"}\r\nx\r\n')
        self.assertIn("a[en-US], empty blocks: 1.", self.make("a", "b.md"))
        self.assertEqual(
            b'#- {r="tr" rp="aaa"}\n', (self.root / "a[en-US]").read_bytes()
        )
        self.assertEqual(
            b'#- {r="tr" rp="b"}\n', (self.root / "b[en-US].md").read_bytes()
        )
        self.make("a", language="sv")
        self.assertTrue((self.root / "a[sv]").is_file())

    def test_nothing_is_replaced_or_half_done(self):
        """An existing translation, here or only in the metadata, stays."""
        (self.root / "b").write_bytes(b'#- {id="b"}\nx')
        (self.root / "b[en-US]").write_bytes(b"old")
        (self.root / ".tim-metadata.json").write_text(
            json.dumps(
                {"version": 1, "items": [{"path": "a[sv]", "type": "document"}]}
            ),
            encoding="utf-8",
        )
        (self.root / "c").write_bytes(b"no id")
        (self.root / "k.png").write_bytes(b"\x89PNG")
        for names, language in (
            (["a", "b"], "en-US"),
            (["a", "c"], "en-US"),
            (["a", "k.png"], "en-US"),
            (["a", "missing"], "en-US"),
            (["a"], "sv"),
            (["a"], "../x"),
        ):
            with self.subTest(names), self.assertRaises(SystemExit):
                self.make(*names, language=language)
        self.assertEqual(b"old", (self.root / "b[en-US]").read_bytes())
        self.assertFalse((self.root / "a[en-US]").exists())

    def test_command_line(self):
        """The documents are needed, and other options are refused."""
        for arguments in (
            ["--new-translation", "en-US"],
            ["--new-translation", "en-US", "a", "--fast"],
            ["--new-translation", "en-US", "a", "--to-zip"],
        ):
            args = tim_sync.make_parser().parse_args(arguments)
            with self.subTest(arguments), self.assertRaises(SystemExit):
                tim_sync.run_offline(self.root, args)
        args = tim_sync.make_parser().parse_args(["--new-translation", "en-US", "a"])
        with contextlib.redirect_stdout(io.StringIO()):
            tim_sync.run_offline(self.root, args)
        self.assertTrue((self.root / "a[en-US]").is_file())


class TimSyncWorkDocumentsTest(unittest.TestCase):
    """Documents named on the command line are the only ones synchronized."""

    def tearDown(self) -> None:
        """Forget the documents of the test."""
        tim_sync._outside_work.clear()
        tim_sync._work.clear()

    @staticmethod
    def make_folder(root: Path) -> None:
        """Make a folder of documents a, b and sub/c, a translation of a,
        a file and metadata of them.

        :param root: The folder.
        """
        (root / "sub").mkdir()
        for name in ("a", "a[en-US]", "b", "sub/c"):
            (root / name).write_bytes(name.encode())
        (root / "kuva.png").write_bytes(b"\x89PNG")
        items = [
            {"path": p, "type": "document"} for p in ("a", "a[en-US]", "b", "sub/c")
        ] + [{"path": "sub", "type": "folder"}]
        (root / ".tim-metadata.json").write_text(
            json.dumps({"version": 1, "items": items}), encoding="utf-8"
        )

    def test_only_the_named_documents_are_pushed(self):
        """The other documents are not sent, and their items are left out
        of the metadata, so that TIM does not delete them; files go."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.make_folder(root)
            self.assertEqual(
                ["a"], tim_sync.set_work_documents(root, [str(root / "a")])
            )
            with zipfile.ZipFile(io.BytesIO(tim_sync.build_push_zip(root))) as zf:
                names = set(zf.namelist())
                sent = json.loads(zf.read(".tim-metadata.json"))
            self.assertLessEqual({"a", "a[en-US]", "kuva.png"}, names)
            self.assertFalse({"b", "sub/c"} & names)
            self.assertEqual(
                ["a", "a[en-US]", "sub"], sorted(i["path"] for i in sent["items"])
            )

    def test_tim_leaves_the_other_documents_out(self):
        """The pattern sent to TIM matches exactly the other documents."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.make_folder(root)
            self.assertNotIn("only", tim_sync.exclude_fields(root, "k/f"))
            tim_sync.set_work_documents(root, ["sub\\c"])
            fields = tim_sync.exclude_fields(root, "k/f")
            # The pattern does not match what only TIM has, so this is told too.
            self.assertEqual(
                {"documents": ["sub/c"], "folders": ["sub"]}, json.loads(fields["only"])
            )
            pattern = re.compile(fields["exclude"])
            for path in ("k/f/a", "k/f/a/en-US", "k/f/b"):
                self.assertIsNotNone(pattern.search(path), path)
            for path in ("k/f/sub/c", "k/f/sub", "k/f/kuva.png", "k/f/bb"):
                self.assertIsNone(pattern.search(path), path)

    def test_name_of_a_translation(self):
        """The name of a translation means its document and all its
        translations: nothing was sent and no error given before."""
        for names in (["a[en-US]"], ["a[en-US]", "a"]):
            with self.subTest(names), tempfile.TemporaryDirectory() as tmp:
                root = Path(tmp)
                self.make_folder(root)
                self.assertEqual(["a"], tim_sync.set_work_documents(root, names))
                with zipfile.ZipFile(io.BytesIO(tim_sync.build_push_zip(root))) as zf:
                    sent = set(zf.namelist())
                self.assertLessEqual({"a", "a[en-US]"}, sent)
                self.assertFalse({"b", "sub/c"} & sent)
                fields = tim_sync.exclude_fields(root, "k/f")
                self.assertEqual(["a"], json.loads(fields["only"])["documents"])

    def test_name_of_a_markdown_translation(self):
        """The translation of x.md is x[en-US].md."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.make_folder(root)
            for name in ("d.md", "d[en-US].md"):
                (root / name).write_bytes(b"d")
            self.assertEqual(
                ["d.md"], tim_sync.set_work_documents(root, ["d[en-US].md"])
            )

    def test_unknown_translation_is_an_error(self):
        """A misspelt language stops the run."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.make_folder(root)
            with self.assertRaises(SystemExit):
                tim_sync.set_work_documents(root, ["a[en]"])

    def test_unknown_document_is_an_error(self):
        """A misspelt name stops the run before anything is sent."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.make_folder(root)
            with self.assertRaises(SystemExit):
                tim_sync.set_work_documents(root, ["c"])

    def test_pull_keeps_the_metadata_of_ignored_items(self):
        """Items that TIM left out keep their last state locally, so that
        they still have a Base when they are synchronized again."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.make_folder(root)
            (root / ".timignore").write_text("b\n", encoding="utf-8")
            pulled = {"version": 1, "items": [{"path": "a", "type": "document"}]}
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(".tim-metadata.json", json.dumps(pulled))
            tim_sync.extract_pull_zip(root, buf.getvalue())
            saved = json.loads((root / ".tim-metadata.json").read_text("utf-8"))
            self.assertEqual(["a", "b"], sorted(i["path"] for i in saved["items"]))

    def saved_attachments(self, work: list[str], fast: bool) -> dict[str, int]:
        """Pull into a folder that knows the ids of four files.

        TIM lists only the file of a, or none with --fast.

        :param work: The documents to synchronize; empty for all.
        :param fast: Whether TIM leaves the files out.
        :return: The id of each file in the metadata after the pull.
        """

        def entry(path: str, number: int, document: str) -> dict:
            """Make an attachment of metadata.

            :param path: Path of the file.
            :param number: Its id.
            :param document: The document it belongs to.
            :return: The attachment.
            """
            return {"path": path, "id": number, "documents": [document]}

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.make_folder(root)
            (root / "12_kuva.png").write_bytes(b"\x89b")
            (root / "vanha.png").write_bytes(b"\x89a")
            metadata = json.loads((root / ".tim-metadata.json").read_text("utf-8"))
            metadata["attachments"] = [
                entry("kuva.png", 11, "a"),
                entry("12_kuva.png", 12, "b"),
                entry("poistettu.png", 13, "b"),
                entry("vanha.png", 14, "a"),
            ]
            (root / ".tim-metadata.json").write_text(
                json.dumps(metadata), encoding="utf-8"
            )
            if work:
                tim_sync.set_work_documents(root, work)
            pulled: dict = {
                "version": 1,
                "items": [{"path": "a", "type": "document"}],
            }
            if not fast:
                pulled["attachments"] = [entry("kuva.png", 21, "a")]
            saved = json.loads(
                tim_sync.metadata_to_save(
                    root, json.dumps(pulled).encode(), set(), set(), fast, None
                )
            )
            tim_sync._outside_work.clear()
            tim_sync._work.clear()
            return {a["path"]: a["id"] for a in saved.get("attachments", [])}

    def test_pull_keeps_the_ids_of_files_that_it_did_not_cover(self):
        """The files of other documents keep their ids, so that <id>_<name>
        is not pushed as a new file; one that a no longer has does not, nor
        one that is not here."""
        self.assertEqual(
            {"kuva.png": 21, "12_kuva.png": 12}, self.saved_attachments(["a"], False)
        )
        self.assertEqual(
            {"kuva.png": 11, "12_kuva.png": 12, "vanha.png": 14},
            self.saved_attachments([], True),
        )
        self.assertEqual({"kuva.png": 21}, self.saved_attachments([], False))


class TimSyncReportTest(unittest.TestCase):
    def setUp(self):
        """Start each test with an empty report."""
        report = mock.patch.object(tim_sync, "REPORT", tim_sync.TransferReport())
        report.start()
        self.addCleanup(report.stop)

    def finish(self, root: Path) -> str:
        """End the report.

        :param root: The local folder.
        :return: What was printed.
        """
        with contextlib.redirect_stdout(io.StringIO()) as out:
            tim_sync.finish_report(root)
        return out.getvalue()

    def test_long_lists_are_shortened(self):
        """A long list is shown in part, and it is whole in the file."""
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            report = root / ".tim-local" / "last-transfer.txt"
            with contextlib.redirect_stdout(io.StringIO()) as out:
                tim_sync.tell_list("Ten:", [f"a{i}" for i in range(10)])
                tim_sync.tell_list("None:", [])
            self.assertNotIn("more", out.getvalue())
            self.assertNotIn("None:", out.getvalue())
            self.assertEqual(
                "\nOK, you do not need to do anything.\n", self.finish(root)
            )
            self.assertFalse(report.exists())
            with contextlib.redirect_stdout(io.StringIO()) as out:
                tim_sync.tell_list("Many:", [f"kissa{i}" for i in range(28)])
            self.assertTrue(out.getvalue().endswith("  kissa9\n  ... and 18 more\n"))
            self.assertIn(".tim-local/last-transfer.txt", self.finish(root))
            text = report.read_text(encoding="utf-8")
            self.assertIn("  kissa27\n", text)
            self.assertNotIn("more", text)
            # The report of the next transfer starts empty.
            self.assertEqual([], tim_sync.REPORT.lines)

    def test_things_to_do_are_told_last(self):
        """What needs the user is told last, and other things are not there."""
        answer = {
            "skipped": [{"path": "kissa", "reason": "No edit right."}],
            "rights_issues": [{"path": "koira", "reason": "No such group."}],
            "marked": [f"uinti{i}" for i in range(7)],
        }
        with contextlib.redirect_stdout(io.StringIO()):
            tim_sync.print_push_result(json.dumps(answer).encode())
        text = self.finish(Path("."))
        self.assertTrue(text.startswith("\nTO DO:\n1. "))
        self.assertIn("correct the reason: kissa\n2. Resolve the red TODO", text)
        self.assertTrue(text.endswith("uinti3, uinti4 and 2 more\n"))
        self.assertNotIn("koira", text)

    def test_files_missing_in_tim_need_nothing(self):
        """Files that TIM does not have are only told for information."""
        files = [
            {"path": "b.png", "id": 2, "document": "uinti"},
            {"path": "a.png", "id": 1, "document": "kissa"},
        ]
        metadata = {"unavailable_files": files}
        with contextlib.redirect_stdout(io.StringIO()) as out:
            tim_sync.report_left_out_files(metadata)
        self.assertEqual({}, metadata)
        self.assertIn("For information: 2 files are missing", out.getvalue())
        self.assertTrue(
            out.getvalue().endswith("  kissa: a.png (id 1)\n  uinti: b.png (id 2)\n")
        )
        self.assertIn("OK, you do not need", self.finish(Path(".")))


class TimSyncRefusalTest(unittest.TestCase):
    def test_refusal_is_shown_as_text(self):
        """The message of TIM is shown as text, not as JSON or HTML."""
        for body, text in (
            (json.dumps({"error": "Mitään ei tuotu."}).encode(), "Mitään ei tuotu."),
            (
                json.dumps({"error": "Mitään ei tuotu.\n\nDokumentit: a, b"}).encode(),
                "\nMitään ei tuotu.\n\nDokumentit: a, b",
            ),
            (
                b"<html><head><title>502 Bad\n Gateway</title></head><p>x</p></html>",
                "502 Bad Gateway",
            ),
            (b"<p>No title</p>", "<p>No title</p>"),
            (b'{"error": 5}', '{"error": 5}'),
            (b"[1]", "[1]"),
            (b"", ""),
        ):
            with self.subTest(body=body):
                with self.assertRaises(SystemExit) as raised:
                    tim_sync.check_answer("Sync", 502, body)
                self.assertEqual(
                    f"Sync failed (HTTP 502): {text}", str(raised.exception)
                )


class TimSyncPythonVersionTest(unittest.TestCase):
    def test_script_suits_python_3_9(self):
        """Users may have Python 3.9, such as in macOS and Red Hat 9."""
        source = Path(tim_sync.__file__).read_text(encoding="utf-8")
        tree = ast.parse(source, feature_version=(3, 9))
        futures = [
            name.name
            for node in tree.body
            if isinstance(node, ast.ImportFrom) and node.module == "__future__"
            for name in node.names
        ]
        # Without this, annotations such as str | None stop the script.
        self.assertIn("annotations", futures)


class TimSyncCredentialsTest(unittest.TestCase):
    """Keys are kept by folder, because a key works only in its folder."""

    def test_folder_and_parents(self):
        self.assertEqual(["a/b", "a", ""], tim_sync.folder_and_parents("/a/b/"))
        self.assertEqual([""], tim_sync.folder_and_parents(""))

    def test_key_of_a_folder_above_is_found(self):
        ring = FakeKeyring()
        with mock.patch.object(tim_sync, "keyring", ring):
            tim_sync.save_credentials("https://t", "u", "kurssit", "k1", "p1")
            tim_sync.save_credentials("https://t", "u", "tim/ohjeita", "k2", "p2")
            self.assertEqual(
                ("k1", "p1"),
                tim_sync.load_credentials("https://t", "u", "kurssit/uinti/x"),
            )
            self.assertEqual(
                ("k2", "p2"), tim_sync.load_credentials("https://t", "u", "tim/ohjeita")
            )
            self.assertIsNone(tim_sync.load_credentials("https://t", "u", "tim"))
            self.assertIsNone(tim_sync.load_credentials("https://o", "u", "kurssit"))

    def test_computer_without_key_store(self):
        """The package is installed but does not work: the key is asked, and the
        reason is told once instead of stopping in an error."""

        def broken(*_args):
            """Fail as the package does without a key store.

            :param _args: The arguments of the replaced function.
            :raises KeyringError: Always.
            """
            raise tim_sync.KeyringError("No recommended backend. Install one.")

        for broken_call in ("get_password", "set_password"):
            with self.subTest(broken_call):
                ring = FakeKeyring()
                setattr(ring, broken_call, broken)
                output = io.StringIO()
                with (
                    mock.patch.object(tim_sync, "keyring", ring),
                    mock.patch.object(tim_sync, "keyring_failed", False),
                    mock.patch.object(
                        tim_sync, "prompt_credentials", return_value=("k", "p")
                    ) as prompt,
                    contextlib.redirect_stdout(output),
                ):
                    for _i in range(2):
                        self.assertEqual(
                            ("k", "p"),
                            tim_sync.get_credentials("https://t", "u", "f", {}),
                        )
                    self.assertEqual(2, prompt.call_count)
                text = output.getvalue()
                self.assertEqual(1, text.count("(No recommended backend)"), text)
                self.assertNotIn("Install", text)
                self.assertNotIn("Saved", text)

    def test_computer_without_keyring_package(self):
        """Without the package the user is told to install it."""
        output = io.StringIO()
        with (
            mock.patch.object(tim_sync, "keyring", None),
            mock.patch.object(tim_sync, "prompt_credentials", return_value=("k", "p")),
            contextlib.redirect_stdout(output),
        ):
            tim_sync.get_credentials("https://t", "u", "f", {})
        self.assertIn("pip install keyring", output.getvalue())

    def test_key_of_another_folder_is_asked_again(self):
        ring = FakeKeyring()
        config = {"username": "u", "folder": "kurssit/uinti"}
        used = []

        # The signature of the replaced function.
        # noinspection PyUnusedParameter
        def action(key, pin):
            used.append(key)
            if key == "old":
                tim_sync.check_answer(
                    "Sync",
                    403,
                    b'{"error": "This API key works only in the folder tim/ohjeita '
                    b'and its subfolders."}',
                )
            return "done"

        with (
            mock.patch.object(tim_sync, "keyring", ring),
            mock.patch.object(
                tim_sync, "prompt_credentials", return_value=("new", "p")
            ),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            tim_sync.save_credentials("https://t", "u", "", "old", "p")
            cache: dict[str, tuple[str, str]] = {}
            result = tim_sync.run_with_key("https://t", config, cache, action)
            self.assertEqual("done", result)
            self.assertEqual(["old", "new"], used)
            # The new key is saved for this folder; the old one stays.
            self.assertEqual(
                ("new", "p"),
                tim_sync.load_credentials("https://t", "u", "kurssit/uinti"),
            )
            self.assertEqual(
                ("old", "p"), tim_sync.load_credentials("https://t", "u", "x")
            )

    def test_refused_settings_start_the_setup(self):
        """One URL needs a setup, several only the key of the refusing one."""

        # The signature of the replaced function.
        # noinspection PyUnusedParameter
        def action(key, pin):
            if key == "old":
                tim_sync.check_answer(
                    "Sync", 400, json.dumps({"error": error}).encode()
                )
            return "done"

        # The settings are right also when the owner has disabled the key.
        self.assertFalse(
            tim_sync.is_wrong_settings(
                "This API key is disabled. Its owner can enable it again in the "
                "TIM settings."
            )
        )
        one = {"username": "u", "folder": "f", "url": "https://t"}
        two = {**one, "url": "https://t,https://o"}
        for error in (
            "Invalid API credentials or attempt rate exceeded.",
            "Invalid key.",
            "Remote folder not found.",
        ):
            for tty, config in ((True, one), (True, two), (False, one)):
                with (
                    self.subTest(error=error, tty=tty, url=config["url"]),
                    mock.patch.object(
                        tim_sync, "get_credentials", return_value=("old", "p")
                    ),
                    mock.patch.object(
                        tim_sync, "prompt_credentials", return_value=("new", "p")
                    ),
                    mock.patch.object(tim_sync, "save_credentials", return_value=True),
                    mock.patch.object(sys, "stdin", mock.Mock(isatty=lambda: tty)),
                    contextlib.redirect_stdout(io.StringIO()),
                ):
                    if config is two:
                        self.assertEqual(
                            "done",
                            tim_sync.run_with_key("https://t", config, {}, action),
                        )
                        continue
                    with self.assertRaises(SystemExit) as raised:
                        tim_sync.run_with_key("https://t", config, {}, action)
                    self.assertEqual(
                        tty, isinstance(raised.exception, tim_sync.SetupNeeded)
                    )

    def test_setup_is_done_again_and_the_command_rerun(self):
        """After refused settings, the same command runs without --setup."""
        source = {"url": "https://t", "folder": "f", "user": "u"}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            tim_sync.save_metadata(root, {"version": 1, "source": source})
            with (
                contextlib.chdir(root),
                mock.patch.object(
                    sys, "argv", ["tim_sync.py", "--pull", "--no-self-update"]
                ),
                mock.patch.object(
                    tim_sync, "run_with_key", side_effect=tim_sync.SetupNeeded("x")
                ),
                mock.patch.object(tim_sync, "setup_sync") as setup,
                mock.patch.object(
                    tim_sync.subprocess, "run", return_value=mock.Mock(returncode=0)
                ) as run,
                contextlib.redirect_stdout(io.StringIO()),
            ):
                with self.assertRaises(SystemExit) as raised:
                    tim_sync.main()
            self.assertEqual(0, raised.exception.code)
            setup.assert_called_once_with(root, {"version": 1, "source": source})
            self.assertIn("--pull", run.call_args.args[0])
            self.assertNotIn("--setup", run.call_args.args[0])

    def test_text_copied_with_the_key_is_taken_as_the_key(self):
        """Also the question of the key takes the text, but not of another user."""
        key = "18_" + "AB" * 32
        text = f"tim-transfer http://localhost/a/b {{}} {key}"
        with (
            mock.patch(
                "builtins.input",
                side_effect=[text.format("other"), "tim-transfer x", text.format("u")],
            ),
            mock.patch.object(tim_sync, "prompt_pin", return_value="p"),
            contextlib.redirect_stdout(io.StringIO()) as out,
        ):
            self.assertEqual((key, "p"), tim_sync.prompt_credentials(username="u"))
        self.assertIn("is of the user other", out.getvalue())
        self.assertIn("That is not an API key", out.getvalue())
        self.assertNotIn(key, out.getvalue())

    def test_saved_text_that_is_no_key_is_not_used(self):
        """What an older script saved as a key does not stop the sync."""
        with mock.patch.object(tim_sync, "keyring", FakeKeyring()):
            tim_sync.save_credentials("https://t", "u", "f", "tim-transfer a u k", "p")
            self.assertIsNone(tim_sync.load_credentials("https://t", "u", "f"))

    def test_large_files_are_left_out_of_a_push(self):
        files = {"big.mp4": ("a", 300), "small.png": ("b", 10)}
        with contextlib.redirect_stdout(io.StringIO()) as out:
            self.assertEqual({"big.mp4"}, tim_sync.drop_large_files(files, 100))
        self.assertEqual({"small.png": ("b", 10)}, files)
        self.assertIn("big.mp4", out.getvalue())
        self.assertIn("--large-files", out.getvalue())
        self.assertEqual(set(), tim_sync.drop_large_files(files, None))
        # Files sent alone after the push are not warned about.
        files = {"big.mp4": ("a", 300)}
        with contextlib.redirect_stdout(io.StringIO()) as out:
            self.assertEqual(
                {"big.mp4"}, tim_sync.drop_large_files(files, 100, alone=True)
            )
        self.assertEqual({}, files)
        self.assertEqual("", out.getvalue())
        # A large file that TIM has already is neither warned about nor dropped.
        files = {"haettu.mp4": ("c", 300)}
        with contextlib.redirect_stdout(io.StringIO()) as out:
            self.assertEqual(
                set(), tim_sync.drop_large_files(files, 100, {"haettu.mp4"})
            )
        self.assertEqual({"haettu.mp4": ("c", 300)}, files)
        self.assertEqual("", out.getvalue())

    def test_left_out_files_are_told_and_not_kept(self):
        kept = {
            "version": 1,
            "items": [],
            "left_out_files": [
                {"path": "luento.mp4", "size": 280 * 1024 * 1024, "limit": "file"}
            ],
        }
        with contextlib.redirect_stdout(io.StringIO()) as out:
            tim_sync.report_left_out_files(kept)
        self.assertNotIn("left_out_files", kept)
        self.assertIn("luento.mp4 (280.0 MB)", out.getvalue())
        plain = {"version": 1}
        tim_sync.report_left_out_files(plain)
        self.assertEqual({"version": 1}, plain)

    def test_unavailable_files_are_told_and_not_kept(self):
        """Files missing from the disk of TIM are listed with their id."""
        kept = {
            "version": 1,
            "items": [],
            "unavailable_files": [{"path": "A1-1.mp4", "id": 630696}],
        }
        with contextlib.redirect_stdout(io.StringIO()) as out:
            tim_sync.report_left_out_files(kept)
        self.assertNotIn("unavailable_files", kept)
        self.assertIn("A1-1.mp4 (id 630696)", out.getvalue())

    def test_large_files_are_fetched_alone(self):
        import tempfile

        # The signature of the replaced function.
        # noinspection PyUnusedParameter
        def post(base_url, endpoint, fields, files=None, sink=None):
            self.assertEqual("/api/zip-transfer/file", endpoint)
            if fields["id"] == "2":
                return 404, b"No such file."
            assert sink is not None
            sink.write(b"video")
            return 200, b""

        config = {"url": "https://t", "username": "u", "folder": "f", **KEY}
        items = [
            {"path": "sub/luento.mp4", "size": 5, "limit": "file", "id": 1},
            {"path": "poistettu.mp4", "size": 5, "limit": "file", "id": 2},
            {"path": "oma.mp4", "size": 5, "limit": "file", "id": 3},
            {"path": "../ulos.mp4", "size": 5, "limit": "file", "id": 4},
        ]
        with (
            tempfile.TemporaryDirectory() as tmp,
            mock.patch.object(tim_sync, "post_multipart", side_effect=post),
            contextlib.redirect_stdout(io.StringIO()) as out,
        ):
            root = Path(tmp)
            (root / "oma.mp4").write_bytes(b"local")
            with self.assertRaises(SystemExit):
                tim_sync.fetch_large_files(root, config, items)
            self.assertEqual(b"video", (root / "sub/luento.mp4").read_bytes())
            self.assertFalse((root / "poistettu.mp4").exists())
            self.assertFalse((root / "poistettu.mp4.part").exists())
            self.assertEqual(b"local", (root / "oma.mp4").read_bytes())
            self.assertIn("kept the local file", out.getvalue())

    def test_large_files_are_sent_alone(self):
        sent = []

        # The signature of the replaced function.
        # noinspection PyUnusedParameter
        def post(base_url, endpoint, query, credentials, path):
            self.assertEqual("/api/zip-transfer/upload", endpoint)
            self.assertEqual({"username": "u", "key": "k", "pin": "p"}, credentials)
            sent.append((query, path.name))
            if query["path"] == "rikki.mp4":
                return 400, b"The file differs from its SHA-1."
            return (
                200,
                json.dumps(
                    {
                        "attached": [{"path": query["path"], "document": "luennot"}],
                        "unchanged": [],
                        "skipped": [],
                    }
                ).encode(),
            )

        config = {"url": "https://t", "username": "u", "folder": "f", **KEY}
        large = {
            "sub/luento.mp4": ("a" * 40, 300),
            "rikki.mp4": ("b" * 40, 300),
            "valtava.mp4": ("c" * 40, 3000),
        }
        with (
            mock.patch.object(tim_sync, "post_file", side_effect=post),
            contextlib.redirect_stdout(io.StringIO()) as out,
        ):
            tim_sync.upload_large_files(Path("."), config, large, 1000)
        self.assertEqual(
            [
                ({"folder": "f", "path": "rikki.mp4", "sha1": "b" * 40}, "rikki.mp4"),
                (
                    {"folder": "f", "path": "sub/luento.mp4", "sha1": "a" * 40},
                    "luento.mp4",
                ),
            ],
            sent,
        )
        text = out.getvalue()
        self.assertIn("sub/luento.mp4 (0.0 MB) -> luennot", text)
        self.assertIn("rikki.mp4: failed (HTTP 400)", text)
        self.assertIn("valtava.mp4 (0.0 MB): not sent", text)

    def test_large_file_is_not_given_to_a_document_with_its_own(self):
        """An upload tells who shares the file, or who has an own file of the name."""
        import tempfile

        sent: list[dict[str, str]] = []

        # The signature of the replaced function.
        # noinspection PyUnusedParameter
        def post(base_url, endpoint, query, credentials, path):
            sent.append(query)
            return 200, b'{"attached": [], "unchanged": [], "skipped": []}'

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            own = "local.files/y/video.mp4"
            (root / own).parent.mkdir(parents=True)
            (root / own).write_bytes(b"own")
            attachments = [{"path": own, "id": 5, "documents": ["y", "z"]}]
            (root / tim_sync.METADATA_FILE).write_text(
                json.dumps(
                    {
                        "version": 1,
                        "source": {"machine_id": 100},
                        "items": [],
                        "attachments": attachments,
                    }
                )
            )
            config = {"url": "https://t", "username": "u", "folder": "f", **KEY}
            large = {"video.mp4": ("a" * 40, 5), "vapaa.mp4": ("b" * 40, 5)}
            large[own] = ("c" * 40, 3)
            with (
                mock.patch.object(tim_sync, "post_file", side_effect=post),
                contextlib.redirect_stdout(io.StringIO()),
            ):
                tim_sync.upload_large_files(root, config, large, None)
        self.assertEqual(
            {
                "vapaa.mp4": (None, None, None),
                "video.mp4": ('["y"]', None, None),
                own: (None, '["y", "z"]', "5"),
            },
            {
                q["path"]: (q.get("not_to"), q.get("documents"), q.get("id"))
                for q in sent
            },
        )

    def test_push_sends_large_files_only_when_asked(self):
        import tempfile

        result = json.dumps({"imported": [], "skipped": []}).encode()
        for large_files in (False, True):
            with (
                tempfile.TemporaryDirectory() as tmp,
                mock.patch.object(
                    tim_sync,
                    "known_files",
                    return_value=(set(), 100, None),
                ),
                mock.patch.object(
                    tim_sync, "post_multipart", return_value=(200, result)
                ),
                mock.patch.object(tim_sync, "upload_large_files") as upload,
                contextlib.redirect_stdout(io.StringIO()),
            ):
                root = Path(tmp)
                (root / "iso.mp4").write_bytes(b"\0" * 300)
                config = {"url": "https://t", "username": "u", "folder": "f", **KEY}
                tim_sync.do_push(root, config, large_files=large_files)
                self.assertEqual(large_files, upload.called)

    def test_broken_connections_skip_only_one_large_file(self):
        import tempfile

        config = {"url": "https://t", "username": "u", "folder": "f", **KEY}

        # The signature of the replaced function.
        # noinspection PyUnusedParameter
        def send(base_url, endpoint, query, credentials, path):
            if query["path"] == "a.mp4":
                raise ConnectionResetError("reset")
            return 200, b'{"attached": [{"document": "d"}]}'

        with (
            mock.patch.object(tim_sync, "post_file", side_effect=send),
            contextlib.redirect_stdout(io.StringIO()) as out,
        ):
            large = {"a.mp4": ("a" * 40, 5), "b.mp4": ("b" * 40, 5)}
            tim_sync.upload_large_files(Path("."), config, large, None)
        self.assertIn("a.mp4: failed: reset", out.getvalue())
        self.assertIn("b.mp4 (0.0 MB) -> d", out.getvalue())

        # The signature of the replaced function.
        # noinspection PyUnusedParameter
        def fetch(base_url, endpoint, fields, files=None, sink=None):
            assert sink is not None
            if fields["id"] == "1":
                sink.write(b"half")
                raise TimeoutError("timed out")
            if fields["id"] == "2":
                # A proxy redirect is not the file.
                return 302, b"<html>moved</html>"
            sink.write(b"video")
            return 200, b""

        items = [
            {"path": "katkesi.mp4", "id": 1},
            {"path": "ohjattu.mp4", "id": 2},
            {"path": "tuli.mp4", "id": 3},
        ]
        with (
            tempfile.TemporaryDirectory() as tmp,
            mock.patch.object(tim_sync, "post_multipart", side_effect=fetch),
            contextlib.redirect_stdout(io.StringIO()) as out,
        ):
            root = Path(tmp)
            tim_sync.fetch_large_files(root, config, items)
            self.assertEqual(["tuli.mp4"], sorted(p.name for p in root.iterdir()))
            self.assertIn("katkesi.mp4: failed: timed out", out.getvalue())
            self.assertIn("ohjattu.mp4: failed (HTTP 302)", out.getvalue())

    def test_upload_answer_is_read_after_a_refused_body(self):
        class Conn:
            def request(self, *args, **kwargs):
                raise BrokenPipeError("broken pipe")

            @staticmethod
            def getresponse():
                return mock.Mock(status=403, read=lambda: b"Invalid API credentials")

            def close(self):
                pass

        import tempfile

        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "a.mp4"
            path.write_bytes(b"x")
            with mock.patch.object(
                tim_sync, "open_connection", return_value=(Conn(), "")
            ):
                self.assertEqual(
                    (403, b"Invalid API credentials"),
                    tim_sync.post_file("https://t", "/u", {}, {}, path),
                )

    def test_files_left_out_for_their_size_are_under_one_reason(self):
        """The reason is said once, and each file is on a line with its size."""
        items = [
            {"path": f"{name}.mp4", "reason": "Too large.", "size": size << 20}
            for name, size in (("a", 30), ("sub/b", 276))
        ]
        with contextlib.redirect_stdout(io.StringIO()) as out:
            tim_sync._print_issues("Skipped", items)
        self.assertEqual(
            "  Skipped: Too large.\n"
            "    a.mp4 (30.0 MB)\n"
            "    sub/b.mp4 (276.0 MB)\n",
            out.getvalue(),
        )

    def test_files_sent_alone_are_not_reported_missing(self):
        result = json.dumps(
            {
                "missing_files": [
                    {"document": "luennot", "path": "luento.mp4"},
                    {"document": "luennot", "path": "kuva.png", "reason": "No."},
                ]
            }
        ).encode()
        with contextlib.redirect_stdout(io.StringIO()) as out:
            tim_sync.print_push_result(result, None, {"sub/luento.mp4"})
        self.assertNotIn("luento.mp4", out.getvalue())
        self.assertIn("not found:\n  luennot: kuva.png (No.)\n", out.getvalue())

    def test_url_is_selected_by_host(self):
        urls = ["https://exam04-01.tim.education", "https://exam04.tim.education"]
        select = tim_sync.select_url
        self.assertEqual(urls[1], select(urls, "exam04"))
        self.assertEqual(urls[0], select(urls, "exam04-01"))
        self.assertEqual(urls[1], select(urls, "exam04.tim.education"))
        self.assertEqual(urls[1], select(urls, "https://exam04.tim.education/"))
        self.assertEqual(urls[0], select(urls, "04-01"))
        with self.assertRaises(SystemExit):
            select(urls, "tim.education")
        with self.assertRaises(SystemExit):
            select(urls, "kyber")

    def test_pull_keeps_the_local_urls(self):
        pulled = {"version": 1, "source": {"url": "https://a", "folder": "f"}}
        # A new folder takes the address of TIM.
        tim_sync.keep_local_urls({"version": 1, "items": []}, pulled)
        self.assertEqual({"url": "https://a", "folder": "f"}, pulled["source"])
        tim_sync.keep_local_urls({"source": {"url": "https://a,https://b"}}, pulled)
        self.assertEqual(
            {"url": "https://a,https://b", "folder": "f"}, pulled["source"]
        )

    def test_key_is_shown_only_by_its_start(self):
        key = "2_556E61BD59755664AA492CBA8AA8EC514271AE1946FF1849243A6B9215B3969F"
        self.assertEqual("2_556E6...", tim_sync.mask_key(key))
        self.assertEqual("abcd...", tim_sync.mask_key("abcdefgh"))

    def test_setup_takes_the_text_copied_with_the_key(self):
        """One paste gives the folder, the username and the key as the
        defaults of their questions; Enter takes each, and the key is not
        shown."""
        ring = FakeKeyring()
        key = "2_556E61BD59755664AA492CBA8AA8EC51"
        text = f"tim-transfer https://tim.example/users/me/kurssi me {key}"
        answers = iter([text, "", ""])
        out = io.StringIO()

        def answer(_label: str, default: str = "") -> str:
            """Answer the questions of the setup.

            :param _label: The question.
            :param default: Its default.
            :return: The pasted text first, then Enter.
            """
            return next(answers) or default

        with (
            mock.patch.object(tim_sync, "keyring", ring),
            mock.patch.object(tim_sync, "prompt_value", side_effect=answer),
            mock.patch.object(tim_sync, "save_metadata"),
            mock.patch("builtins.input", return_value=""),
            mock.patch.object(tim_sync.getpass, "getpass", return_value="pin"),
            contextlib.redirect_stdout(out),
        ):
            config, creds = tim_sync.setup_sync(Path("."), {})
        self.assertEqual(
            {
                "url": "https://tim.example",
                "folder": "users/me/kurssi",
                "username": "me",
            },
            config,
        )
        self.assertEqual({"https://tim.example": (key, "pin")}, creds)
        self.assertNotIn(key, out.getvalue())

    def test_transfer_text_must_have_all_parts(self):
        """Other text is taken as a URL, as before."""
        self.assertIsNone(tim_sync.parse_transfer_text("https://tim.example"))
        self.assertIsNone(tim_sync.parse_transfer_text("tim-transfer https://t me"))
        self.assertIsNone(tim_sync.parse_transfer_text("tim-transfer t/f me k"))
        self.assertEqual(
            ("https://t/f", "me", "k"),
            tim_sync.parse_transfer_text(" tim-transfer https://t/f me k\n"),
        )

    def test_setup_offers_the_first_key_for_the_other_urls(self):
        ring = FakeKeyring()
        values = iter(["https://a, https://b, https://c", "f", "u"])
        with (
            mock.patch.object(tim_sync, "keyring", ring),
            mock.patch.object(
                tim_sync, "prompt_value", side_effect=lambda *a: next(values)
            ),
            mock.patch.object(tim_sync, "save_metadata"),
            mock.patch.object(
                tim_sync, "prompt_credentials", side_effect=[("k1", "p1"), ("k3", "p3")]
            ),
            # Enter for b, "n" for c.
            mock.patch("builtins.input", side_effect=["", "n"]),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            _config, creds = tim_sync.setup_sync(Path("."), {})
            self.assertEqual(
                {
                    "https://a": ("k1", "p1"),
                    "https://b": ("k1", "p1"),
                    "https://c": ("k3", "p3"),
                },
                creds,
            )
            self.assertEqual(
                ("k1", "p1"), tim_sync.load_credentials("https://b", "u", "f")
            )

    def test_key_of_another_url_is_offered(self):
        ring = FakeKeyring()
        config = {"username": "u", "folder": "f", "url": "https://a,https://b"}
        with (
            mock.patch.object(tim_sync, "keyring", ring),
            mock.patch.object(tim_sync, "prompt_credentials") as prompt,
            mock.patch("builtins.input", return_value=""),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            tim_sync.save_credentials("https://a", "u", "f", "k", "p")
            used = tim_sync.run_with_key("https://b", config, {}, lambda k, p: (k, p))
            self.assertEqual(("k", "p"), used)
            prompt.assert_not_called()
            self.assertEqual(
                ("k", "p"), tim_sync.load_credentials("https://b", "u", "f")
            )

    def test_other_errors_are_not_retried(self):
        config = {"username": "u", "folder": "f"}

        # The signature of the replaced function.
        # noinspection PyUnusedParameter
        def action(key, pin):
            raise SystemExit("Sync failed (HTTP 500): boom")

        with (
            mock.patch.object(tim_sync, "get_credentials", return_value=("k", "p")),
            mock.patch.object(tim_sync, "prompt_credentials") as prompt,
        ):
            with self.assertRaises(SystemExit):
                tim_sync.run_with_key("https://t", config, {}, action)
            prompt.assert_not_called()


class FindRootTest(unittest.TestCase):
    """The script may be started in a subfolder, as Git."""

    def run_in(self, folder, *args, answer="n"):
        """Run the script with a stubbed sync in a folder.

        :param folder: The current folder.
        :param args: The arguments of the command line.
        :param answer: The answer to a question.
        :return: The mocks of the sync and the setup, and the output with the
            error.
        """
        out = io.StringIO()
        with (
            contextlib.chdir(folder),
            mock.patch("sys.argv", ["tim_sync.py", *args]),
            mock.patch.object(tim_sync, "may_update_from", return_value=False),
            mock.patch.object(tim_sync, "get_credentials", return_value=("k", "p")),
            mock.patch.object(tim_sync, "do_sync") as sync,
            mock.patch.object(tim_sync, "do_push") as push,
            mock.patch.object(
                tim_sync, "setup_sync", side_effect=SystemExit("setup")
            ) as setup,
            mock.patch("builtins.input", return_value=answer),
            contextlib.redirect_stdout(out),
        ):
            try:
                tim_sync.main()
            except SystemExit as e:
                out.write(str(e))
        push.assert_not_called()
        return sync, setup, out.getvalue()

    def test_subfolder(self):
        """The nearest folder with metadata is used, and names are relative."""
        with tempfile.TemporaryDirectory() as temp:
            top = Path(temp).resolve()
            root = top / "rec"
            sub = root / "sub" / "deep"
            sub.mkdir(parents=True)
            (sub / "a").write_text("a\n", encoding="utf-8")
            (root / "b").write_text("b\n", encoding="utf-8")
            source = {"url": "https://a.example", "folder": "f", "user": "u"}
            items = [{"type": "document", "path": p} for p in ("sub/gone", "b")]
            text = json.dumps({"version": 1, "source": source, "items": items})
            (root / tim_sync.METADATA_FILE).write_text(text, encoding="utf-8")
            self.addCleanup(tim_sync._outside_work.clear)
            self.addCleanup(tim_sync._work.clear)

            sync, _, out = self.run_in(sub)
            self.assertEqual(root, sync.call_args.args[0])
            self.assertIn(f"Folder: {root}\n", out)
            sync, _, out = self.run_in(root)
            self.assertEqual(root, sync.call_args.args[0])
            self.assertNotIn("Folder:", out)

            _, _, out = self.run_in(sub, "a", "../gone", "../../b")
            self.assertIn("Only: sub/deep/a, sub/gone, b\n", out)
            sync, _, out = self.run_in(sub, "b")
            sync.assert_not_called()
            self.assertIn("Not a document of this folder", out)

            sync, _, out = self.run_in(sub, "--force")
            sync.assert_not_called()
            self.assertIn(f"like the local folder {root} on:", out)

            # A setup is for the current folder, but asks first.
            _, setup, out = self.run_in(sub, "--setup")
            setup.assert_not_called()
            self.assertIn(f"inside the synchronized folder {root}.", out)
            _, setup, _ = self.run_in(sub, "--setup", answer="y")
            self.assertEqual(sub, setup.call_args.args[0])
            _, setup, out = self.run_in(root, "--setup")
            self.assertEqual(root, setup.call_args.args[0])
            self.assertNotIn("inside", out)
            _, setup, _ = self.run_in(top)
            self.assertEqual(top, setup.call_args.args[0])

            # The nearest one, not the topmost.
            (sub.parent / tim_sync.METADATA_FILE).write_text(text, encoding="utf-8")
            (sub.parent / "b").write_text("b\n", encoding="utf-8")
            sync, _, _ = self.run_in(sub)
            self.assertEqual(sub.parent, sync.call_args.args[0])


class TimSyncMainTest(unittest.TestCase):
    """Tests for the rules of main: which targets are pushed and when to pull."""

    @staticmethod
    def run_main(args, url="https://a.example", answer="y", sync=None):
        """Run main with stubbed requests.

        :param args: The arguments of the command line.
        :param url: The URLs of the folder.
        :param answer: The answer to a question.
        :param sync: The mock of do_sync, if the test needs it.
        :return: The mocks of do_push, do_pull and input, the error, and the output.
        """
        metadata = {"source": {"url": url, "folder": "f", "user": "u"}}
        out = io.StringIO()
        with (
            mock.patch("sys.argv", ["tim_sync.py", *args]),
            mock.patch.object(tim_sync, "read_metadata", return_value=metadata),
            mock.patch.object(tim_sync, "may_update_from", return_value=False),
            mock.patch.object(tim_sync, "get_credentials", return_value=("k", "p")),
            mock.patch.object(tim_sync, "do_push") as push,
            mock.patch.object(tim_sync, "do_pull") as pull,
            mock.patch.object(tim_sync, "do_sync", sync or mock.Mock()),
            mock.patch("builtins.input", return_value=answer) as ask,
            contextlib.redirect_stdout(out),
        ):
            error = None
            try:
                tim_sync.main()
            except SystemExit as e:
                error = str(e)
        return push, pull, ask, error, out.getvalue()

    @staticmethod
    def pushed_urls(push):
        return [c.args[1]["url"] for c in push.call_args_list]

    def test_one_url_syncs_in_one_request(self):
        sync = mock.Mock()
        push, pull, ask, error, _ = self.run_main([], sync=sync)
        self.assertIsNone(error)
        self.assertEqual(["https://a.example"], self.pushed_urls(sync))
        push.assert_not_called()
        pull.assert_not_called()
        ask.assert_not_called()

    def run_emptied(self, args: list[str], answer: str, terminal: bool = True):
        """Run main in a folder whose documents of the last sync are gone.

        :param args: The arguments of the command line.
        :param answer: The answer to the question.
        :param terminal: Whether somebody can answer.
        :return: The mock of do_sync, and what run_main returns.
        """
        sync = mock.Mock()
        with (
            mock.patch.object(tim_sync, "count_missing_documents", return_value=3),
            mock.patch("sys.stdin.isatty", return_value=terminal),
        ):
            return sync, *self.run_main(args, answer=answer, sync=sync)

    def test_emptied_folder_asks_before_it_deletes_in_tim(self):
        """The documents are fetched, or deleted in TIM, only as the user says."""
        for answer in ("", "f", "d", "c"):
            with self.subTest(answer=answer):
                sync, push, pull, ask, error, out = self.run_emptied([], answer)
                ask.assert_called_once()
                self.assertIn("had 3 documents", out)
                push.assert_not_called()
                self.assertEqual(answer in ("", "f"), pull.called)
                self.assertEqual(answer == "d", sync.called)
                self.assertEqual("Cancelled." if answer == "c" else None, error)
                if answer == "d":
                    self.assertTrue(sync.call_args.args[3])

    def test_emptied_folder_without_a_question(self):
        """Nothing is guessed if nobody can answer. The options tell it alone."""
        sync, _, pull, ask, error, _ = self.run_emptied([], "", terminal=False)
        assert error is not None
        self.assertIn("--pull", error)
        self.assertIn("--allow-deletions", error)
        for untouched in (sync, pull, ask):
            untouched.assert_not_called()
        sync, _, pull, ask, _, _ = self.run_emptied(["--allow-deletions"], "")
        sync.assert_called_once()
        ask.assert_not_called()
        _, _, pull, ask, _, _ = self.run_emptied(["--pull"], "")
        pull.assert_called_once()
        ask.assert_not_called()

    def test_missing_documents_are_counted_only_if_none_is_left(self):
        """A new folder and one that has a document left are synced as before."""
        items = [{"path": p, "type": "document"} for p in ("a", "sub/b")]
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.assertEqual(0, tim_sync.count_missing_documents(root))
            tim_sync.save_metadata(root, {"items": items})
            (root / "kuva.png").write_bytes(b"x")
            self.assertEqual(2, tim_sync.count_missing_documents(root))
            (root / "a").write_text("x", encoding="utf-8")
            self.assertEqual(0, tim_sync.count_missing_documents(root))

    def test_several_urls_force_push_to_all_without_pull(self):
        """Only the pulled-from TIM shares a base, so the others get a force push."""
        push, pull, ask, error, out = self.run_main(
            [], url="https://a.example,https://b.example"
        )
        self.assertIsNone(error)
        self.assertEqual(
            ["https://a.example", "https://b.example"], self.pushed_urls(push)
        )
        self.assertTrue(all(c.args[2] for c in push.call_args_list))
        ask.assert_called_once()
        pull.assert_not_called()
        self.assertIn("the push is forced", out)
        self.assertIn("== https://b.example ==", out)

    def test_several_urls_force_push_can_be_cancelled(self):
        push, _, _, error, _ = self.run_main(
            ["--push"], url="https://a.example,https://b.example", answer="n"
        )
        self.assertEqual("Cancelled.", error)
        push.assert_not_called()

    def test_url_selects_one_for_a_normal_sync(self):
        for wanted in ("https://b.example/", "b.example"):
            sync = mock.Mock()
            push, pull, ask, error, _ = self.run_main(
                ["--url", wanted],
                url="https://a.example,https://b.example",
                sync=sync,
            )
            self.assertIsNone(error)
            self.assertEqual(["https://b.example"], self.pushed_urls(sync))
            push.assert_not_called()
            pull.assert_not_called()
            ask.assert_not_called()

    def test_url_must_match_one(self):
        urls = "https://tentti1.example,https://tentti2.example"
        _, _, _, error, _ = self.run_main(["--url", "other"], url=urls)
        assert error is not None
        self.assertIn("matches none", error)
        _, _, _, error, _ = self.run_main(["--url", "tentti"], url=urls)
        assert error is not None
        self.assertIn("matches several", error)

    def test_pull_with_several_urls_is_an_error(self):
        push, pull, _, error, _ = self.run_main(
            ["--pull"], url="https://a.example,https://b.example"
        )
        assert error is not None
        self.assertIn("only with one TIM URL", error)
        self.assertIn("--url", error)
        push.assert_not_called()
        pull.assert_not_called()

    def test_pull_force_asks_and_does_not_push(self):
        push, pull, ask, error, _ = self.run_main(["--pull", "--force"])
        self.assertIsNone(error)
        ask.assert_called_once()
        push.assert_not_called()
        self.assertTrue(pull.call_args.kwargs["force"])

    def test_pull_force_with_several_urls_is_an_error(self):
        _, pull, _, error, _ = self.run_main(
            ["--pull", "--force"], url="https://a.example,https://b.example"
        )
        assert error is not None
        self.assertIn("only with one TIM URL", error)
        pull.assert_not_called()

    def test_force_asks_and_never_pulls(self):
        push, pull, ask, error, _ = self.run_main(["--force"])
        self.assertIsNone(error)
        ask.assert_called_once()
        self.assertTrue(push.call_args.args[2])
        pull.assert_not_called()

    def test_force_cancelled(self):
        push, _, _, error, _ = self.run_main(["--force"], answer="n")
        self.assertEqual("Cancelled.", error)
        push.assert_not_called()

    def test_force_without_an_answer_is_stopped(self):
        """Without input nothing is sent, and the script tells why."""
        with mock.patch.object(tim_sync, "confirm_force", side_effect=EOFError):
            push, _, _, error, _ = self.run_main(["--force"])
        self.assertIn("got no answer", error or "")
        push.assert_not_called()

    def test_force_yes_does_not_ask(self):
        push, _, ask, error, _ = self.run_main(["--force", "--yes"])
        self.assertIsNone(error)
        ask.assert_not_called()
        push.assert_called_once()

    def test_failed_target_does_not_stop_others(self):
        def push_side_effect(_root, config, *_args):
            if config["url"] == "https://a.example":
                raise OSError("connection refused")

        metadata = {
            "source": {
                "url": "https://a.example,https://b.example",
                "folder": "f",
                "user": "u",
            }
        }
        with (
            mock.patch("sys.argv", ["tim_sync.py", "--yes"]),
            mock.patch.object(tim_sync, "read_metadata", return_value=metadata),
            mock.patch.object(tim_sync, "may_update_from", return_value=False),
            mock.patch.object(tim_sync, "get_credentials", return_value=("k", "p")),
            mock.patch.object(
                tim_sync, "do_push", side_effect=push_side_effect
            ) as push,
            contextlib.redirect_stdout(io.StringIO()),
        ):
            with self.assertRaises(SystemExit) as cm:
                tim_sync.main()
        self.assertEqual(2, push.call_count)
        self.assertIn("https://a.example", str(cm.exception))
        self.assertNotIn("https://b.example", str(cm.exception))

    @staticmethod
    def write_ignore(root: Path, text: str) -> None:
        (root / ".timignore").write_text(text, encoding="utf-8")

    def test_timignore_rules(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.write_ignore(
                root,
                "# comment\n*.bak\n/muistio.txt\nluonnokset/\n"
                "!desktop.ini\nsub/**/x?.md\nkissat\n!luonnokset/tarkea\n",
            )
            cases = [
                ("a.bak", False, True),
                ("s/a.bak", False, True),
                ("muistio.txt", False, True),
                ("s/muistio.txt", False, False),
                ("luonnokset", True, True),
                ("luonnokset", False, False),
                # An exception does not bring back a file in an ignored folder.
                ("luonnokset/tarkea", False, True),
                ("desktop.ini", False, False),
                ("Thumbs.db", False, True),
                ("s/THUMBS.DB", False, True),
                ("sub/a/b/x1.md", False, True),
                ("sub/x1.md", False, True),
                ("sub/x12.md", False, False),
                ("kissat[en-GB]", False, True),
                ("sub/x1[en-GB].md", False, True),
                ("sub/x12[en-GB].md", False, False),
                ("kissa", False, False),
            ]
            for path, is_dir, expected in cases:
                with self.subTest(path=path, is_dir=is_dir):
                    self.assertEqual(
                        expected, tim_sync.is_ignored_by_rules(root, path, is_dir)
                    )

    def test_timignore_pattern_matches_the_same_tim_paths(self):
        import re

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.write_ignore(root, "*.bak\n/muistio.txt\nluonnokset/\n!desktop.ini\n")
            pattern_text = tim_sync.ignore_pattern(root, "kurssit/uinti")
            assert pattern_text is not None
            pattern = re.compile(pattern_text)
            for path in (
                "a.bak",
                "s/a.bak",
                "muistio.txt",
                "s/muistio.txt",
                "luonnokset",
                "luonnokset/x",
                "luonnokset/desktop.ini",
                "desktop.ini",
                "thumbs.db",
                "kissa",
            ):
                with self.subTest(path=path):
                    self.assertEqual(
                        tim_sync.is_ignored_by_rules(root, path, path == "luonnokset"),
                        bool(pattern.search(f"kurssit/uinti/{path}")),
                    )
            self.assertFalse(pattern.search("muu/a.bak"))

    def test_timignore_rules_are_read_again_when_changed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.assertFalse(tim_sync.is_ignored_by_rules(root, "a.bak"))
            self.write_ignore(root, "*.bak\n")
            self.assertTrue(tim_sync.is_ignored_by_rules(root, "a.bak"))
            self.write_ignore(root, "*.bak\n!a.bak\n# longer\n")
            self.assertFalse(tim_sync.is_ignored_by_rules(root, "a.bak"))

    def test_push_leaves_out_ignored_files_and_tells_tim_to_keep_them(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / ".tim-metadata.json").write_text(
                json.dumps({"version": 1, "items": [], "exclude": "old"}),
                encoding="utf-8",
            )
            self.write_ignore(root, "luonnokset/\n*.bak\n")
            (root / "doc").write_text("# Hello", encoding="utf-8")
            (root / "doc.bak").write_text("# Old", encoding="utf-8")
            (root / "Thumbs.db").write_bytes(b"\0thumbs")
            (root / "luonnokset").mkdir()
            (root / "luonnokset" / "draft").write_text("# Draft", encoding="utf-8")

            exclude = tim_sync.push_exclude(root, "kurssit/uinti")
            assert exclude is not None
            self.assertTrue(exclude.startswith("(?:old)|"))
            self.assertEqual(
                {"exclude": exclude}, tim_sync.exclude_fields(root, "kurssit/uinti")
            )
            self.assertNotIn("doc.bak", tim_sync.local_files(root))
            self.assertNotIn("Thumbs.db", tim_sync.local_files(root))
            raw = tim_sync.build_push_zip(root, exclude=exclude)
            with zipfile.ZipFile(io.BytesIO(raw), "r") as zf:
                self.assertEqual({".tim-metadata.json", "doc"}, set(zf.namelist()))
                metadata = json.loads(zf.read(".tim-metadata.json"))
            self.assertEqual(exclude, metadata["exclude"])
            # The local metadata keeps its own pattern.
            self.assertEqual("old", tim_sync.read_metadata(root)["exclude"])

    def test_pull_does_not_write_ignored_files_or_keep_the_sent_pattern(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / ".tim-metadata.json").write_text(
                json.dumps({"version": 1, "items": []}), encoding="utf-8"
            )
            self.write_ignore(root, "luonnokset/\n*.bak\n")
            (root / "doc.bak").write_text("local", encoding="utf-8")
            buf = io.BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                zf.writestr(
                    ".tim-metadata.json",
                    json.dumps({"version": 1, "items": [], "exclude": "sent"}),
                )
                zf.writestr("doc", "# Hello")
                zf.writestr("doc.bak", "from TIM")
                zf.writestr("luonnokset/", "")
                zf.writestr("luonnokset/draft", "# Draft")
            updated, _ = tim_sync.extract_pull_zip(root, buf.getvalue())
            self.assertEqual(["doc"], updated)
            self.assertEqual("local", (root / "doc.bak").read_text(encoding="utf-8"))
            self.assertFalse((root / "luonnokset").exists())
            self.assertNotIn("exclude", tim_sync.read_metadata(root))


class TimSyncProgressTest(unittest.TestCase):
    def test_progress_line_on_a_terminal_and_in_a_log(self):
        """A terminal gets each report in place; a log a line per step."""
        self.assertEqual("", tim_sync.progress_line("", 3, True, ""))
        self.assertEqual(
            "\r  Importing 1/5 (3 s)\033[K",
            tim_sync.progress_line("Importing 1/5", 3, True, ""),
        )
        self.assertEqual(
            "  Importing 1/5\n", tim_sync.progress_line("Importing 1/5", 3, False, "")
        )
        self.assertEqual(
            "", tim_sync.progress_line("Importing 2/5", 4, False, "Importing 1/5")
        )

    def test_watch_progress_prints_what_tim_tells(self):
        """The progress id is sent with each question, and an answer of
        TIM is printed while the request runs."""
        asked: list[dict[str, str]] = []

        def answer(*args: Any, **_kwargs: Any) -> tuple[int, bytes]:
            """Answer a progress question.

            :param args: The arguments of post_multipart.
            :param _kwargs: Its keyword arguments.
            :return: The status and body of TIM.
            """
            asked.append(args[2])
            return 200, b'{"text": "Importing documents: 1/2"}'

        out = io.StringIO()
        config = {"url": "https://tim.example", "username": "u", **KEY}
        with (
            mock.patch.object(tim_sync, "PROGRESS_INTERVAL", 0.01),
            mock.patch.object(tim_sync, "post_multipart", side_effect=answer),
            contextlib.redirect_stdout(out),
        ):
            with tim_sync.watch_progress(config) as progress:
                for _ in range(200):
                    if "Importing" in out.getvalue():
                        break
                    time.sleep(0.01)
        self.assertIn("Importing documents: 1/2", out.getvalue())
        self.assertTrue(asked)
        self.assertEqual(progress, asked[0]["progress"])
        self.assertEqual("k", asked[0]["key"])


class LayoutTest(unittest.TestCase):
    """Moving the files of the documents from one layout to the other."""

    def setUp(self) -> None:
        """Make a local folder."""
        directory = tempfile.TemporaryDirectory()
        self.addCleanup(directory.cleanup)
        self.root = Path(directory.name)

    def make(self, attachments: list[tuple[str, int, list[str]]], **files: str) -> None:
        """Write the metadata and the files.

        :param attachments: Path, id and documents of each file in TIM.
        :param files: The content of files that differs from their names.
        """
        documents = ["a", "b", "kuvat/files", "sub/c"]
        metadata = {
            "version": 1,
            "items": [{"type": "document", "path": d} for d in documents],
            "attachments": [
                {"path": path, "id": file_id, "documents": docs}
                for path, file_id, docs in attachments
            ],
        }
        tim_sync.save_metadata(self.root, metadata)
        for name in [*documents, *(path for path, _, _ in attachments)]:
            self.write(name, files.get(name, name))

    def write(self, name: str, content: str) -> None:
        """Write a file.

        :param name: Relative path.
        :param content: The content.
        """
        path = self.root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8")

    def change(self, layout: str) -> str:
        """Change the layout.

        :param layout: The new one.
        :return: What was printed.
        """
        with contextlib.redirect_stdout(io.StringIO()) as out:
            tim_sync.change_layout(self.root, layout)
        metadata = tim_sync.read_metadata(self.root)
        self.assertEqual(layout, metadata[tim_sync.LAYOUT_KEY])
        for item in metadata["attachments"]:
            self.assertTrue((self.root / item["path"]).is_file(), item)
        return out.getvalue()

    def files(self) -> dict[str, str]:
        """Read the images.

        :return: Content by relative path.
        """
        return {
            path.relative_to(self.root).as_posix(): path.read_text(encoding="utf-8")
            for path in self.root.rglob("*.png")
        }

    def test_to_folders(self):
        """Each file goes to its document; what TIM does not have is told."""
        self.make(
            [
                ("x.png", 1, ["a", "b"]),
                ("sub/y.png", 2, ["a", "sub/c"]),
                ("kuvat/z.png", 3, ["kuvat/files"]),
                ("5_s.png", 5, ["b"]),
                ("t.png", 6, ["b"]),
            ]
        )
        self.write("new.png", "new")
        self.write("local.files/b/t.png", "other")
        os.utime(self.root / "x.png", (1000000000, 1000000000))
        tim_sync.local_files(self.root)
        self.write("5_s.png", "edited after it was sent")
        before = tim_sync.read_hash_cache(self.root)
        printed = self.change(tim_sync.FOLDERS)
        self.assertEqual(
            {
                "local.files/a/x.png": "x.png",
                "sub/local.files/c/y.png": "sub/y.png",
                "kuvat/z.png": "kuvat/z.png",
                "local.files/b/5_s.png": "edited after it was sent",
                "local.files/b/t.png": "other",
                "local.files/b/6_t.png": "t.png",
                "new.png": "new",
            },
            self.files(),
        )
        moved = self.root / "local.files/a/x.png"
        self.assertEqual(1000000000, int(moved.stat().st_mtime))
        after = tim_sync.read_hash_cache(self.root)
        self.assertEqual(before["5_s.png"], after["local.files/b/5_s.png"])
        self.assertNotIn("5_s.png", after)
        self.assertIn("Moved: 4", printed)
        self.assertIn("not files of the documents in TIM:\n  new.png\n", printed)
        # Nothing is left to do.
        files = self.files()
        self.assertIn("Moved: 0", self.change(tim_sync.FOLDERS))
        self.assertEqual(files, self.files())

    def test_to_flat(self):
        """Only the first of different files of one name fits beside the documents."""
        self.make(
            [
                ("local.files/a/x.png", 1, ["a"]),
                ("local.files/b/x.png", 2, ["b"]),
                ("local.files/a/same.png", 3, ["a"]),
                ("local.files/b/same.png", 4, ["b"]),
                ("sub/local.files/c/y.png", 5, ["sub/c"]),
            ],
            **{"local.files/a/same.png": "same", "local.files/b/same.png": "same"},
        )
        printed = self.change(tim_sync.FLAT)
        flat = {
            "x.png": "local.files/a/x.png",
            "local.files/b/x.png": "local.files/b/x.png",
            "same.png": "same",
            "sub/y.png": "sub/local.files/c/y.png",
        }
        self.assertEqual(flat, self.files())
        self.assertFalse((self.root / "sub/local.files").exists())
        self.assertIn("could not be moved:\n  local.files/b/x.png\n", printed)
        # One file here is two in TIM, so both documents get their own again.
        self.change(tim_sync.FOLDERS)
        self.assertEqual(
            {"local.files/a/same.png", "local.files/b/same.png"},
            {path for path, content in self.files().items() if content == "same"},
        )

    def test_interrupted(self):
        """A new run does the rest, also if the metadata was not saved."""
        self.make([("x.png", 1, ["a"]), ("y.png", 2, ["b"]), ("z.png", 3, ["b"])])
        (self.root / "local.files/a").mkdir(parents=True)
        (self.root / "x.png").rename(self.root / "local.files/a/x.png")
        real = shutil.copy2

        def copy(source: Path, part: Path) -> None:
            """Copy y.png, and be interrupted in the others.

            :param source: The file.
            :param part: The copy.
            :raises KeyboardInterrupt: As Ctrl+C does.
            """
            if source.name != "y.png":
                raise KeyboardInterrupt
            real(source, part)

        with (
            mock.patch.object(tim_sync.shutil, "copy2", side_effect=copy),
            contextlib.redirect_stdout(io.StringIO()),
            self.assertRaises(KeyboardInterrupt),
        ):
            tim_sync.change_layout(self.root, tim_sync.FOLDERS)
        self.assertEqual(
            {"local.files/a/x.png", "local.files/b/y.png", "z.png"}, set(self.files())
        )
        self.change(tim_sync.FOLDERS)
        self.assertEqual(
            {"local.files/a/x.png", "local.files/b/y.png", "local.files/b/z.png"},
            set(self.files()),
        )

    def test_setup_asks(self):
        """The layout of now is the default, and another answer moves the files."""
        self.make([("x.png", 1, ["a"])])
        for answers, path in (
            ([""], "x.png"),
            (["y", "Folders"], "local.files/a/x.png"),
            ([""], "local.files/a/x.png"),
            (["flat"], "x.png"),
        ):
            with (
                self.subTest(answers=answers),
                mock.patch("builtins.input", side_effect=answers),
                contextlib.redirect_stdout(io.StringIO()),
            ):
                tim_sync.ask_layout(self.root)
                self.assertEqual({path: "x.png"}, self.files())
                layout = tim_sync.read_metadata(self.root)[tim_sync.LAYOUT_KEY]
                self.assertEqual(path == "x.png", layout == tim_sync.FLAT)

    def test_command_line(self):
        """--files needs no connection, and goes with no other action."""
        self.make([("x.png", 1, ["a"])])
        for extra in ([], ["--push"], ["a"], ["--to-zip", "x.zip"]):
            with (
                self.subTest(extra=extra),
                mock.patch("sys.argv", ["tim_sync.py", *extra, "--files", "folders"]),
                mock.patch.object(Path, "cwd", return_value=self.root),
                mock.patch.object(tim_sync, "change_layout") as change,
                mock.patch.object(tim_sync, "update_script") as update,
                contextlib.redirect_stdout(io.StringIO()),
            ):
                if extra:
                    with self.assertRaises(SystemExit):
                        tim_sync.main()
                    change.assert_not_called()
                else:
                    tim_sync.main()
                    change.assert_called_once_with(self.root, "folders")
                update.assert_not_called()
