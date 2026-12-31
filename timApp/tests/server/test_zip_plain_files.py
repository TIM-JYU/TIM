"""Pure text files, such as scripts, in a ZIP (see timApp.item.plain_files)."""

import json
import zipfile
from collections.abc import Mapping
from io import BytesIO
from pathlib import Path
from tempfile import TemporaryDirectory

from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.item.plain_files import LANGUAGES, new_plain_source, shown_markdown
from timApp.item.tim_sync import build_push_zip, extract_pull_zip, local_files
from timApp.tests.server.test_zip_attachments import make_zip, uploads
from timApp.tests.server.timroutetest import TimRouteTest
from tim_common.dumboclient import call_dumbo

SCRIPT = "#!/bin/bash\n# otsikko\n\nN=1\necho a\n\necho b\necho %%x%% §\n"


class PlainFileTest(TimRouteTest):
    """A text file comes back from TIM exactly as it was sent there."""

    def make_root(self, name: str) -> dict:
        """Create an empty folder for the current user.

        :param name: Name of the folder.
        :return: The folder as JSON.
        """
        return self.create_folder(self.get_personal_item_path(name))

    def send(
        self, root: dict, files: Mapping[str, bytes | str], **options: str
    ) -> dict:
        """Import files as a ZIP.

        :param root: The folder.
        :param files: Content by path.
        :param options: Other fields of the form.
        :return: The result of the import.
        """
        return self.post(
            f"/unzip/{root['id']}",
            data={"file": (make_zip(files), "t.zip"), **options},
        )

    def fetch(self, root: dict) -> dict[str, bytes]:
        """Export the folder.

        :param root: The folder.
        :return: Content by path, with the metadata.
        """
        exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            return {n: zf.read(n) for n in zf.namelist() if not n.endswith("/")}

    @staticmethod
    def doc(root: dict, name: str) -> DocInfo:
        """Find a document of the folder.

        :param root: The folder.
        :param name: Path relative to the folder.
        :return: The document.
        """
        return DocEntry.try_find_by_path(f"{root['path']}/{name}")

    def code(self, root: dict, name: str) -> tuple[list[str], str]:
        """Read a document past the caches.

        :param root: The folder.
        :param name: Path relative to the folder.
        :return: The ids of its paragraphs and the text of the last one.
        """
        document = self.doc(root, name).document
        document.clear_mem_cache()
        pars = document.get_paragraphs()
        return [p.get_id() for p in pars], pars[-1].get_markdown()

    def edit_in_tim(self, root: dict, name: str, old: str, new: str) -> None:
        """Change the text of a document in TIM.

        :param root: The folder.
        :param name: Path relative to the folder.
        :param old: Text to replace.
        :param new: The new text.
        """
        doc = self.doc(root, name)
        document = doc.document_as_current_user
        document.clear_mem_cache()
        text = document.export_markdown()
        self.assertIn(old, text)
        document.update(text.replace(old, new), text, True)
        self.commit_db()

    def test_content_is_kept(self):
        """Every kind of text comes back as the same bytes, also when sent again."""
        self.login_test1()
        root = self.make_root("plain-kept")
        files = {
            "a.sh": SCRIPT.encode(),
            "b.json": b'{"a": [1, 2]}',
            "tyhja.log": b"",
            "rivit.log": b"\n\n  a  \n\n\n",
            "crlf.bat": b"@echo off\r\necho a\r\n",
            "aidat.py": b'"""\n```\nx\n````\n"""\n',
            "bom.csv": b"\xef\xbb\xbfa;b\n",
            "kuva.svg": b'<svg xmlns="http://www.w3.org/2000/svg"></svg>\n',
            "luento.tex": b"\\section{A}\n%%docid%%\n",
            "sub/lib.js": b"// x\n# y\nfunction f() {}\n",
        }
        result = self.send(root, files)
        self.assertEqual([], result["skipped"])
        self.assertEqual(set(files), set(result["created_documents"]))
        exported = self.fetch(root)
        for name, data in files.items():
            with self.subTest(name=name):
                self.assertEqual(data, exported[name])
        result = self.send(root, exported)
        self.assertEqual(set(files), set(result["unchanged_documents"]))
        self.assertEqual([], result["marked"])
        tex = self.doc(root, "luento.tex").document.export_markdown()
        self.assertIn("texplain: true", tex)

    def test_text_that_tim_would_change_is_attached(self):
        """A file that a document could not keep exactly is an attachment."""
        self.login_test1()
        root = self.make_root("plain-attached")
        files = {
            "seka.log": b"a\r\nb\n",
            "ff.txt": b"a\x0cb\n",
            "iso.log": b"a" * 300000,
        }
        result = self.send(root, files)
        self.assertEqual(["files"], self.names(root))
        self.assertEqual(3, len(result["attached_files"]))
        self.assertEqual(
            set(files.values()),
            {u.data for u in uploads(f"{root['path']}/files")},
        )

    @staticmethod
    def names(root: dict) -> list[str]:
        """List the documents of the folder.

        :param root: The folder.
        :return: Their names, sorted.
        """
        prefix = root["path"] + "/"
        return sorted(
            e.name.removeprefix(prefix)
            for e in DocEntry.get_all()
            if e.name.startswith(prefix)
        )

    def test_changes_are_merged_by_line(self):
        """Changes of both sides to separate lines are both kept, with the ids."""
        self.login_test1()
        root = self.make_root("plain-merge")
        self.send(root, {"a.sh": SCRIPT})
        exported = self.fetch(root)
        ids, _ = self.code(root, "a.sh")
        self.edit_in_tim(root, "a.sh", "N=1", "N=2")
        exported["a.sh"] = exported["a.sh"].replace(b"echo b", b"echo c")
        result = self.send(root, exported)
        self.assertEqual([], result["marked"])
        self.assertEqual(["a.sh"], result["updated_documents"])
        expected = SCRIPT.replace("N=1", "N=2").replace("echo b", "echo c")
        self.assertEqual(expected, self.fetch(root)["a.sh"].decode())
        self.assertEqual(ids, self.code(root, "a.sh")[0])

    def test_conflict(self):
        """A conflict shows in the file, in /print and in TIM until it is resolved."""
        self.login_test1()
        for side in ("file", "tim"):
            with self.subTest(resolved_in=side):
                root = self.make_root(f"plain-conflict-{side}")
                self.send(root, {"a.sh": SCRIPT})
                exported = self.fetch(root)
                ids, _ = self.code(root, "a.sh")
                self.edit_in_tim(root, "a.sh", "N=1", "N=2")
                exported["a.sh"] = exported["a.sh"].replace(b"N=1", b"N=3")
                result = self.send(root, exported)
                self.assertEqual(["a.sh"], result["marked"])
                exported = self.fetch(root)
                text = exported["a.sh"].decode()
                for part in ("\n<<<<<<< [conflict]", "\nN=1\n", "\nN=2\n", "\nN=3\n"):
                    self.assertIn(part, text)
                self.assertTrue(text.startswith("#!/bin/bash\n"))
                self.assertIn("tim-conflict", exported[".tim-metadata.json"].decode())
                self.get(
                    f"/print/{root['path']}/a.sh",
                    expect_contains=["<<<<<<< [conflict]", "N=3"],
                )
                # Sending the conflict back as it is changes nothing.
                result = self.send(root, exported)
                self.assertEqual(["a.sh"], result["unchanged_documents"])

                resolved = SCRIPT.replace("N=1", "N=3")
                if side == "file":
                    exported["a.sh"] = resolved.encode()
                    self.send(root, exported)
                else:
                    start = text.index("<<<<<<<")
                    end = text.index("\n", text.index(">>>>>>>"))
                    self.edit_in_tim(root, "a.sh", text[start:end], "N=3")
                self.assertEqual(resolved, self.fetch(root)["a.sh"].decode())
                self.assertEqual(ids, self.code(root, "a.sh")[0])

    def test_file_without_metadata(self):
        """A changed file of a ZIP made by hand replaces the text of the same block."""
        self.login_test1()
        root = self.make_root("plain-hand")
        self.send(root, {"a.log": "eka\n"})
        ids, _ = self.code(root, "a.log")
        # The file is saved after the first import; a ZIP has the time in seconds.
        archive = BytesIO()
        with zipfile.ZipFile(archive, "w") as zf:
            zf.writestr(zipfile.ZipInfo("a.log", (2100, 1, 1, 0, 0, 0)), "toka\n")
        archive.seek(0)
        result = self.post(f"/unzip/{root['id']}", data={"file": (archive, "t.zip")})
        self.assertEqual([], result["marked"])
        self.assertEqual(ids, self.code(root, "a.log")[0])
        self.assertEqual(b"toka\n", self.fetch(root)["a.log"])

    def test_force(self):
        """With force the file replaces the changes made in TIM."""
        self.login_test1()
        root = self.make_root("plain-force")
        self.send(root, {"a.sh": SCRIPT})
        exported = self.fetch(root)
        self.edit_in_tim(root, "a.sh", "N=1", "N=2")
        self.send(root, exported, force="true")
        self.assertEqual(SCRIPT, self.fetch(root)["a.sh"].decode())

    def test_to_another_folder(self):
        """The settings and the line ends go along to a new document."""
        self.login_test1()
        root = self.make_root("plain-from")
        self.send(root, {"a.bat": b"a\r\nb\r\n"})
        self.edit_in_tim(root, "a.bat", "textplain: true", "textplain: true\nx: 1")
        exported = self.fetch(root)
        other = self.make_root("plain-to")
        self.send(other, exported)
        self.assertIn("x: 1", self.doc(other, "a.bat").document.export_markdown())
        self.assertEqual(exported["a.bat"], self.fetch(other)["a.bat"])

    def test_ordinary_documents_stay_as_they_are(self):
        """Without the setting, or with other blocks, the file has the source."""
        self.login_test1()
        root = self.make_root("plain-ordinary")
        source = '``` {settings=""}\ntextplain: true\n```\n\n```\nx\n```\n'
        self.send(root, {"lib.js": source, "a.log": "eka\n"})
        self.edit_in_tim(root, "a.log", "eka\n", 'eka\n```\n\n``` {a="b"}\ntoka\n')
        exported = self.fetch(root)
        self.assertIn(b"textplain: true", exported["lib.js"])
        for part in (b"plainfile: true", b"eka", b"toka"):
            self.assertIn(part, exported["a.log"])
        items = json.loads(exported[".tim-metadata.json"])["items"]
        self.assertFalse(any("plain_template" in item for item in items))
        self.assertEqual(
            {"lib.js", "a.log"}, set(self.send(root, exported)["unchanged_documents"])
        )
        # A file made pure by hand does not turn an ordinary document to one.
        self.send(root, {"lib.js": "uusi\n"})
        self.assertNotIn(
            "plainfile", self.doc(root, "lib.js").document.export_markdown()
        )

    def test_block_added_in_tim(self):
        """A block added in TIM meanwhile is kept when the file has changed."""
        self.login_test1()
        root = self.make_root("plain-block")
        self.send(root, {"a.log": "eka\n"})
        exported = self.fetch(root)
        doc = self.doc(root, "a.log")
        doc.document_as_current_user.add_paragraph("Huomautus")
        self.commit_db()
        exported["a.log"] = b"muutettu\n"
        self.send(root, exported)
        text = self.fetch(root)["a.log"].decode()
        self.assertIn("muutettu", text)
        self.assertIn("Huomautus", text)
        self.assertNotIn("eka", text)

    def test_print(self):
        """/print gives the file itself, and an SVG as an image."""
        self.login_test1()
        root = self.make_root("plain-print")
        svg = '<svg xmlns="http://www.w3.org/2000/svg"><circle r="4"></circle></svg>\n'
        tex = "\\section{A}\n"
        texts = {"a.sh": SCRIPT, "b.json": '{"a": 1}\n', "c.html": "<p>a</p>\n"}
        self.send(root, {**texts, "k.svg": svg, "l.tex": tex})
        with self.client.get(f"/print/{root['path']}/k.svg") as resp:
            self.assertEqual("image/svg+xml", resp.mimetype)
            self.assertEqual("sandbox", resp.headers["Content-Security-Policy"])
            self.assertEqual(svg, resp.get_data(as_text=True))
        for path, text in {**texts, "l.tex?file_type=plain": tex}.items():
            with self.subTest(path=path):
                with self.client.get(f"/print/{root['path']}/{path}") as resp:
                    self.assertEqual("text/plain", resp.mimetype)
                    self.assertEqual(text, resp.get_data(as_text=True))

    def test_tex_as_print_template(self):
        """A pure .tex file is a LaTeX print template once its block is marked in TIM."""
        self.login_test1()
        root = self.make_root("plain-template")
        tex = (
            "\\documentclass{article}\n\\begin{document}\n"
            "Alku %%x%%\n\n$body$\n\\end{document}\n"
        )
        printed = '``` {settings=""}\nmacros:\n  x: ARVO\n```\n\nRunko\n'
        self.send(root, {"pohja.tex": tex, "tuloste": printed})
        template = self.doc(root, "pohja.tex")

        def print_latex() -> str:
            """Print the document with the template.

            :return: The LaTeX source.
            """
            return self.get(
                f"/print/{root['path']}/tuloste",
                query_string={
                    "file_type": "latex",
                    "template_doc_id": template.id,
                    "force": True,
                },
            )

        # The language of the code block is not a part of the text.
        source = self.get(
            f"/print/{root['path']}/pohja.tex",
            query_string={"file_type": "latex", "template_doc_id": template.id},
        )
        self.assertEqual(tex.strip(), source.strip())

        # Like any template, it needs the attribute; without it the print is empty.
        self.assertEqual("", print_latex())

        mark = 'printing_template=""'
        self.edit_in_tim(
            root, "pohja.tex", 'nomacros="true"', f'nomacros="true" {mark}'
        )
        expected = tex.replace("$body$", "Runko").strip()
        self.assertEqual(expected, print_latex())

        self.edit_in_tim(root, "pohja.tex", 'nomacros="true"', 'nomacros="false"')
        self.assertEqual(expected.replace("%%x%%", "ARVO"), print_latex())

        # The attributes are not in the file, and they survive a change made there.
        exported = self.fetch(root)
        self.assertEqual(tex, exported["pohja.tex"].decode())
        exported["pohja.tex"] = tex.replace("Alku", "Uusi").encode()
        result = self.send(root, exported)
        self.assertEqual(["pohja.tex"], result["updated_documents"])
        self.assertEqual(expected.replace("Alku %%x%%", "Uusi ARVO"), print_latex())
        self.assertEqual(exported["pohja.tex"], self.fetch(root)["pohja.tex"])

    def test_tim_sync(self):
        """The files of a folder that tim_sync pushes and pulls stay the same."""
        self.login_test1()
        root = self.make_root("plain-sync")
        files = {"a.sh": SCRIPT.encode(), "b.bat": b"a\r\nb\r\n", "c.json": b"{}"}
        with TemporaryDirectory() as folder:
            local = Path(folder)
            for name, data in files.items():
                (local / name).write_bytes(data)

            def sync() -> tuple[dict, list[str]]:
                """Push and pull as tim_sync does.

                :return: The result of the push and the files that the pull wrote.
                """
                archive = build_push_zip(local, manifest=local_files(local))
                pushed = self.post(
                    f"/unzip/{root['id']}", data={"file": (BytesIO(archive), "t.zip")}
                )
                exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
                return pushed, extract_pull_zip(local, exported)[0]

            result, written = sync()
            self.assertEqual(set(files), set(result["created_documents"]))
            self.assertEqual([], written)
            result, written = sync()
            self.assertEqual(set(files), set(result["unchanged_documents"]))
            self.assertEqual([], written)
            (local / "c.json").write_bytes(b'{"a": 1}')
            result, written = sync()
            self.assertEqual(["c.json"], result["updated_documents"])
            self.assertEqual([], written)
            self.edit_in_tim(root, "a.sh", "N=1", "N=2")
            _, written = sync()
            self.assertEqual(["a.sh"], written)
            self.assertEqual(
                SCRIPT.replace("N=1", "N=2").encode(), (local / "a.sh").read_bytes()
            )

    def test_language(self):
        """The text has colours on the page, and the language can be changed in TIM."""
        self.login_test1()
        root = self.make_root("plain-language")
        text = '{"a": 1}\n'
        self.send(root, {"a.json": text, "b.log": text})
        for name, coloured in (("a.json", True), ("b.log", False)):
            page = self.get(self.doc(root, name).url, as_tree=True)
            found = page.cssselect(".parContent pre.sourceCode.json")
            self.assertEqual(coloured, bool(found))
        self.edit_in_tim(root, "a.json", "```json ", "```javascript ")
        exported = self.fetch(root)
        self.assertEqual(text, exported["a.json"].decode())
        exported["a.json"] = b'{"a": 2}\n'
        self.assertEqual([], self.send(root, exported)["marked"])
        source = self.doc(root, "a.json").document.export_markdown()
        self.assertIn("```javascript {", source)
        self.assertIn('{"a": 2}', source)

    def test_json_is_indented_on_page(self):
        """A page shows JSON indented, but the file and /print do not change."""
        self.login_test1()
        root = self.make_root("plain-json")
        values = '{"nimi": "a", "arvo": 3507.993440027350012345}'
        text = f'{{"eka": {values}, "toka": {values}}}'
        self.send(root, {"a.json": text})
        page = self.get(self.doc(root, "a.json").url, as_tree=True)
        shown = page.cssselect(".parContent pre.json")[0].text_content()
        self.assertIn('\n    "arvo": 3507.993440027350012345\n  },\n', shown)
        self.assertEqual(json.loads(text), json.loads(shown))
        self.assertEqual(text, self.fetch(root)["a.json"].decode())
        with self.client.get(f"/print/{root['path']}/a.json") as resp:
            self.assertEqual(text, resp.get_data(as_text=True))
        # The same block in an ordinary document has the layout of its author.
        d = self.create_doc(initial_par=f"```json\n{text}\n```")
        assert d is not None
        page = self.get(d.url, as_tree=True)
        shown = page.cssselect(".parContent pre.json")[0].text_content()
        self.assertEqual(text, shown.strip())

    def test_shown_json(self):
        """Only the white space of valid JSON on one long line changes."""
        long = "x" * 80
        numbers = "[" + ", ".join(["1234"] * 20) + "]"
        for text, shown in (
            (
                f'{{"a":"{long}","b":[1, 2,3],"c":{{}},"d":[],"a":1.0}}',
                f'{{\n  "a": "{long}",\n  "b": [1, 2, 3],\n  "c": {{}},\n'
                '  "d": [],\n  "a": 1.0\n}',
            ),
            (
                f'[{{"a, [b]": "\\"{{:,}}```{long}"}}, null]',
                f'[\n  {{\n    "a, [b]": "\\"{{:,}}```{long}"\n  }},\n  null\n]',
            ),
            (numbers, "[\n  " + ",\n  ".join(["1234"] * 20) + "\n]"),
            (f'"{long}"', f'"{long}"'),
        ):
            with self.subTest(text=text):
                block = shown_markdown(f"````json\n{text}\n````")
                self.assertEqual(f"````json\n{shown}\n````", block)
        for text in (
            '{"a": 1}',
            f'{{"a": "{long}",\n"b": 1}}',
            f'{{"a": "{long}"',
            f'{{"a": "{long}"}} {{}}',
            "[" * 20_000 + "]" * 20_000,
            f'["{long * 1000}"]',
        ):
            with self.subTest(kept=text[:100]):
                block = f"```json\n{text}\n```"
                self.assertEqual(block, shown_markdown(block))
        other = f'```python\n["{long}"]\n```'
        self.assertEqual(other, shown_markdown(other))

    def test_languages_are_known(self):
        """TIM can colour every language that a new document may get."""
        languages = sorted(set(LANGUAGES.values()))
        blocks = [f"```{language}\na = 1\n```" for language in languages]
        for language, html in zip(languages, call_dumbo(blocks)):
            with self.subTest(language=language):
                self.assertIn("sourceCode", html)

    def test_source_language(self):
        """The language comes from the extension, except for a large file."""
        large = b"a = 1\n" * 10_000
        for name, data, fence in (
            ("a.py", b"a = 1\n", "```python {"),
            ("A.JSON", b"{}", "```json {"),
            ("a.tex", b"a\n", "```latex {"),
            ("a.py", b"a = '```'\n", "````python {"),
            ("a.log", b"a\n", "``` {"),
            ("a.py", large, "``` {"),
        ):
            with self.subTest(name=name, size=len(data)):
                source = new_plain_source(name, data) or ""
                self.assertIn(f'\n{fence}nomacros="true"}}\n', source)

    def test_source(self):
        """The source of a new document has the settings and one longer fence."""
        source = new_plain_source("a.md.txt", b"```\n")
        self.assertEqual(
            '``` {settings=""}\ntextplain: true\nplainfile: true\n```\n\n'
            '```` {nomacros="true"}\n```\n\n````\n',
            source,
        )
