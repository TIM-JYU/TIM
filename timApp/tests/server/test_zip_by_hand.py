"""The options --to-zip and --from-zip of tim_sync, which need no API key."""

import contextlib
import io
import zipfile
from io import BytesIO
from pathlib import Path
from tempfile import TemporaryDirectory
from unittest import mock

from timApp.document.docentry import DocEntry
from timApp.item import tim_sync
from timApp.tests.server.test_zip_attachments import PNG, make_zip
from timApp.tests.server.timroutetest import TimRouteTest


class ZipByHandTest(TimRouteTest):
    """A folder goes to TIM and back as ZIP files."""

    def setUp(self) -> None:
        """Make a local folder and a place for the ZIP files beside it."""
        super().setUp()
        temp = TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.outside = Path(temp.name)
        self.local = self.outside / "rec"
        self.local.mkdir()

    def run_script(self, *args: str, answer: str = "n") -> tuple[str, str | None]:
        """Run tim_sync in the local folder; it must not use the network.

        :param args: The arguments of the command line.
        :param answer: The answer to a question.
        :return: The output, and the error or None.
        """
        out = io.StringIO()
        error = None
        with (
            contextlib.chdir(self.local),
            mock.patch("sys.argv", ["tim_sync.py", *args]),
            mock.patch.object(
                tim_sync, "post_multipart", side_effect=AssertionError("network")
            ),
            mock.patch("builtins.input", return_value=answer),
            contextlib.redirect_stdout(out),
        ):
            try:
                tim_sync.main()
            except SystemExit as e:
                error = str(e)
        return out.getvalue(), error

    def send(self, root: dict) -> dict:
        """Import the ZIP that the script wrote.

        :param root: The folder in TIM.
        :return: The result of the import.
        """
        data = (self.outside / "to.zip").read_bytes()
        return self.post(
            f"/unzip/{root['id']}", data={"file": (BytesIO(data), "to.zip")}
        )

    def download(self, root: dict) -> None:
        """Save a ZIP made in TIM.

        :param root: The folder in TIM.
        """
        data = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
        (self.outside / "from.zip").write_bytes(data)

    def write(self, name: str, text: str) -> None:
        """Write a local file.

        :param name: Path in the local folder.
        :param text: The content.
        """
        path = self.local / name
        path.parent.mkdir(exist_ok=True)
        path.write_bytes(text.encode())

    def read(self, name: str) -> str:
        """Read a local file.

        :param name: Path in the local folder.
        :return: The content.
        """
        return (self.local / name).read_bytes().decode()

    def test_round_trip(self):
        """A folder that was never in TIM goes there, back, and there again."""
        self.login_test1()
        root = self.create_folder(self.get_personal_item_path("by-hand"))
        self.write("ohje.md", "# Ohje\n\n![k](/images/%%docpath%%/k.png)\n")
        self.write("sub/a.sh", "echo a\n")
        self.write("muistio.bak", "x\n")
        self.write(".timignore", "*.bak\n")
        (self.local / "k.png").write_bytes(PNG)
        out, error = self.run_script("--to-zip", "../to")
        self.assertIsNone(error)
        self.assertIn("Wrote 3 files", out)
        result = self.send(root)
        self.assertEqual([], result["skipped"])
        self.assertEqual({"ohje.md", "sub/a.sh"}, set(result["created_documents"]))
        self.assertEqual(1, len(result["attached_files"]))

        # The ids come back; the file edited after --to-zip is backed up.
        self.write("sub/a.sh", "echo b\n")
        self.download(root)
        out, error = self.run_script("--from-zip", "../from.zip")
        self.assertIsNone(error)
        self.assertIn('{id="', self.read("ohje.md"))
        self.assertEqual("echo a\n", self.read("sub/a.sh"))
        (copy,) = (self.local / ".tim-local").glob("*/sub/a.sh")
        self.assertEqual("echo b\n", copy.read_bytes().decode())
        self.assertEqual("x\n", self.read("muistio.bak"))

        # New blocks of both sides are kept, and only once.
        doc = DocEntry.find_by_path(f"{root['path']}/ohje.md")
        assert doc is not None
        doc.document_as_current_user.add_text("TIMissä")
        self.commit_db()
        self.write("ohje.md", self.read("ohje.md") + "\n#-\nLokaalissa\n")
        self.run_script("--to-zip", "../to.zip", "--yes")
        result = self.send(root)
        self.assertEqual(["ohje.md"], result["updated_documents"])
        self.assertEqual(["sub/a.sh"], result["unchanged_documents"])
        self.download(root)
        self.run_script("--from-zip", "../from.zip")
        text = self.read("ohje.md")
        self.assertEqual((1, 1), (text.count("TIMissä"), text.count("Lokaalissa")))
        self.run_script("--to-zip", "../to.zip", "--yes")
        self.assertEqual([], self.send(root)["updated_documents"])

    def test_deleted_in_tim(self):
        """A document that is no longer in the ZIP is told, not deleted."""
        self.login_test1()
        root = self.create_folder(self.get_personal_item_path("by-hand-del"))
        archive = make_zip({"a": "a\n", "b": "b\n"})
        self.post(f"/unzip/{root['id']}", data={"file": (archive, "t.zip")})
        self.download(root)
        self.run_script("--from-zip", "../from.zip")
        doc = DocEntry.find_by_path(f"{root['path']}/b")
        assert doc is not None
        self.delete(f"/documents/{doc.id}")
        self.download(root)
        out, _ = self.run_script("--from-zip", "../from.zip")
        self.assertIn("creates them again:\n  b\n", out)
        self.assertTrue((self.local / "b").is_file())

    def test_clipboard(self):
        """--clip copies the ZIP file; if it fails, the ZIP is still there."""
        self.write("a", "a\n")
        for reason, message in (
            (None, "The ZIP is on the clipboard"),
            ("no clipboard", "could not copy the ZIP to the clipboard: no clipboard"),
        ):
            with (
                self.subTest(reason=reason),
                mock.patch.object(
                    tim_sync, "copy_file_to_clipboard", return_value=reason
                ) as copy,
            ):
                out, error = self.run_script("--to-zip", "../to", "--yes", "--clip")
                self.assertIsNone(error)
                self.assertIn(message, out)
                copy.assert_called_once_with(Path("../to.zip"))
                self.run_script("--to-zip", "../to", "--yes")
                copy.assert_called_once()
        _, error = self.run_script("--from-zip", "../to.zip", "--clip")
        self.assertIn("without documents", error or "")
        with mock.patch.object(tim_sync.sys, "platform", "linux"):
            reason = tim_sync.copy_file_to_clipboard(Path("a"))
        self.assertIn("only in Windows", reason or "")

    def test_default_names(self):
        """The ZIP gets the name of the folder, and --clip needs no file."""
        self.write("a", "a\n")
        beside = self.outside / "rec.zip"
        temp = self.outside / "temp"
        temp.mkdir()
        with (
            mock.patch.object(
                tim_sync, "copy_file_to_clipboard", return_value=None
            ) as copy,
            mock.patch.object(tim_sync.tempfile, "gettempdir", return_value=str(temp)),
        ):
            for _ in range(2):
                # The second time replaces the file without asking.
                self.assertIsNone(self.run_script("--clip")[1])
                copy.assert_called_with(temp / "tim_sync" / "rec.zip")
            self.assertFalse(beside.exists())
            self.assertIsNone(self.run_script("--clip", "--to-zip")[1])
            copy.assert_called_with(beside)
            self.assertTrue(beside.is_file())
            self.assertIn("Cancelled", self.run_script("--to-zip")[1] or "")
            self.assertIsNone(self.run_script("--to-zip", "--yes")[1])
            self.assertEqual(3, copy.call_count)

    def test_from_subfolder(self):
        """In a subfolder, the whole synchronized folder is packed."""
        self.write("a", "a\n")
        self.write("sub/b", "b\n")
        self.write(".tim-metadata.json", '{"version": 1, "items": []}')
        root, self.local = self.local, self.local / "sub"
        out, error = self.run_script("--to-zip", "../../to.zip")
        self.assertIsNone(error)
        self.assertIn(f"Folder: {root.resolve()}", out)
        with zipfile.ZipFile(self.outside / "to.zip") as zf:
            self.assertLessEqual({"a", "sub/b"}, set(zf.namelist()))

    def test_too_large(self):
        """A ZIP that TIM would refuse is written, but with a warning."""
        self.write("small", "a\n")
        self.write("sub/large", "b" * 3000)
        out, _ = self.run_script("--to-zip", "../to.zip")
        self.assertNotIn("Warning", out)
        for limit, value, message in (
            ("IMPORT_ZIP_SIZE", 10, "MB, limit"),
            ("IMPORT_UNPACKED_SIZE", 2000, "MB unpacked, limit"),
            ("IMPORT_ENTRIES", 2, "3 files and folders, limit 2"),
        ):
            with self.subTest(limit=limit), mock.patch.object(tim_sync, limit, value):
                out, error = self.run_script("--to-zip", "../to.zip", "--yes")
                self.assertIsNone(error)
                self.assertIn("Warning: TIM may refuse", out)
                self.assertIn(message, out)
                self.assertLess(out.index("sub/large"), out.index("  small"))

    def test_refused(self):
        """Files are not replaced by mistake."""
        self.assertIn("no files", self.run_script("--to-zip", "../to.zip")[1] or "")
        self.write("a", "a\n")
        (self.outside / "to.zip").write_bytes(b"old")
        for args, message in (
            (("--to-zip", "../to.zip"), "Cancelled"),
            (("--to-zip", "../none/to.zip"), "Cannot write"),
            (("--from-zip", "../to.zip"), "Cannot read"),
            (("--from-zip", "../none.zip"), "Cannot read"),
            (("--to-zip", "x.zip", "--from-zip", "y.zip"), "without documents"),
            (("--to-zip", "x.zip", "--push"), "without documents"),
            (("--to-zip", "x.zip", "a"), "without documents"),
        ):
            with self.subTest(args=args):
                self.assertIn(message, self.run_script(*args)[1] or "")
        self.assertEqual(b"old", (self.outside / "to.zip").read_bytes())
        (self.outside / "own.zip").write_bytes(make_zip({"a": "b\n"}).getvalue())
        _, error = self.run_script("--from-zip", "../own.zip")
        self.assertIn("Not a ZIP made in TIM", error or "")

    def test_zip_of_another_folder(self):
        """A ZIP of another TIM folder does not replace the files."""
        self.login_test1()
        for name in ("by-hand-1", "by-hand-2"):
            root = self.create_folder(self.get_personal_item_path(name))
            archive = make_zip({"a": f"{name}\n"})
            self.post(f"/unzip/{root['id']}", data={"file": (archive, "t.zip")})
            self.download(root)
            _, error = self.run_script("--from-zip", "../from.zip")
        self.assertIn("The ZIP is of the TIM folder", error or "")
        self.assertIn("by-hand-1", self.read("a"))
