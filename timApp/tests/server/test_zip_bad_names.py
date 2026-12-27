"""Files and folders in a ZIP whose name TIM does not accept."""

import io
import json
from contextlib import redirect_stdout
from io import BytesIO
from pathlib import Path
from tempfile import TemporaryDirectory

from timApp.document.docentry import DocEntry
from timApp.item.tim_sync import (
    apply_pull,
    build_push_zip,
    local_files,
    not_fully_pushed_paths,
)
from timApp.tests.server.test_zip_attachments import PNG, make_zip
from timApp.tests.server.timroutetest import TimRouteTest


class ZipBadNamesTest(TimRouteTest):
    """Only the items with a bad name are skipped, with a better name."""

    def send(self, root: dict, archive: BytesIO, status: int = 200) -> dict:
        """Import a ZIP.

        :param root: The folder.
        :param archive: The ZIP.
        :param status: The expected status.
        :return: The result of the import.
        """
        return self.post(
            f"/unzip/{root['id']}",
            data={"file": (archive, "t.zip")},
            expect_status=status,
        )

    def test_others_are_imported(self):
        """The skip has the topmost bad name and a name that TIM accepts."""
        self.login_test1()
        root = self.create_folder(self.get_personal_item_path("bad-names"))
        files: dict[str, bytes | str] = {
            "hyva.txt": "a\n",
            "Kissa istuu.txt": "b\n",
            "ei_näin.md": "c\n",
            "kuva 1.png": PNG,
            "uusi ohje[en]": "d\n",
            "Hyva.md[en-US]": "d\n",
            "uusi ohje[en].md": "d\n",
            "???": "e\n",
            "oma kansio/x": "f\n",
            "oma kansio/ali/y y": "g\n",
            "v1.2/z": "h\n",
            "kansio/toinen nimi": "i\n",
        }
        result = self.send(root, make_zip(files))
        self.assertEqual(["hyva.txt"], result["created_documents"])
        names = {
            s["path"]: s["reason"].partition("for example to ")[2]
            for s in result["skipped"]
        }
        self.assertEqual(
            {
                "Kissa istuu.txt": "kissa-istuu.txt",
                "ei_näin.md": "ei_nain.md",
                "kuva 1.png": "kuva-1.png",
                "uusi ohje[en]": "uusi-ohje[en]",
                "Hyva.md[en-US]": "Hyva[en-US].md",
                "uusi ohje[en].md": "uusi-ohje[en].md",
                "???": "",
                "oma kansio/": "oma-kansio",
                "v1.2/": "v1-2",
                "kansio/toinen nimi": "toinen-nimi",
            },
            names,
        )
        self.assertEqual(len(names), len(result["skipped"]))

    def test_new_translation(self):
        """A new local file kissat[en].md is a translation of kissat.md."""
        self.login_test1()
        root = self.create_folder(self.get_personal_item_path("bad-new-tr"))
        files = {"Kissat.md": "Kissa\n", "Kissat[en-US].md": "Cat\n"}
        result = self.send(root, make_zip(files))
        self.assertEqual([], result["skipped"])
        self.assertEqual(sorted(files), sorted(result["created_documents"]))
        tr = DocEntry.find_by_path(f"{root['path']}/Kissat.md/en-US")
        assert tr is not None
        self.assertEqual("en-US", tr.lang_id)
        self.assertIn("Cat", tr.document.export_markdown())

    def test_unsafe_path(self):
        """A path that no file of a folder can have still refuses the ZIP."""
        self.login_test1()
        root = self.create_folder(self.get_personal_item_path("bad-unsafe"))
        for path in ("../a", "a/../b", "/a", "a//b"):
            with self.subTest(path=path):
                result = self.send(root, make_zip({"ok": "a\n", path: "b\n"}), 400)
                self.assertIn("Invalid TIM path in ZIP", result["error"])
        self.assertIsNone(DocEntry.find_by_path(f"{root['path']}/ok"))

    def test_tim_sync(self):
        """A sync keeps the skipped file, and the next one sends it renamed."""
        self.login_test1()
        root = self.create_folder(self.get_personal_item_path("bad-sync"))
        with TemporaryDirectory() as folder:
            local = Path(folder)

            def sync() -> tuple[dict, str]:
                """Push and pull as tim_sync does.

                :return: The result of the push and the output of the pull.
                """
                archive = build_push_zip(local, manifest=local_files(local))
                pushed = self.send(root, BytesIO(archive))
                exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
                protected, _ = not_fully_pushed_paths(json.dumps(pushed).encode())
                output = io.StringIO()
                with redirect_stdout(output):
                    apply_pull(local, exported, protected)
                return pushed, output.getvalue()

            (local / "a.txt").write_text("a\n")
            (local / "kissa istuu.txt").write_text("b\n")
            (local / "oma kansio").mkdir()
            (local / "oma kansio" / "x").write_text("c\n")
            for _ in range(2):
                result, printed = sync()
                self.assertEqual(
                    {"kissa istuu.txt", "oma kansio/"},
                    {s["path"] for s in result["skipped"]},
                )
                self.assertEqual("b\n", (local / "kissa istuu.txt").read_text())
                self.assertEqual("c\n", (local / "oma kansio" / "x").read_text())
                self.assertIn("skipped, and that are not in TIM:", printed)
                self.assertNotIn("their TIM versions", printed)
            (local / "kissa istuu.txt").rename(local / "kissa-istuu.txt")
            (local / "oma kansio").rename(local / "oma-kansio")
            result, _ = sync()
            self.assertEqual([], result["skipped"])
            self.assertEqual(
                {"kissa-istuu.txt", "oma-kansio/x"}, set(result["created_documents"])
            )
