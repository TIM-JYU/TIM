"""Server tests for finding the settings blocks that define a macro."""
from timApp.auth.accesstype import AccessType
from timApp.document.docinfo import DocInfo
from timApp.document.specialnames import (
    DEFAULT_PREAMBLE_DOC,
    PREAMBLE_FOLDER_NAME,
    TEMPLATE_FOLDER_NAME,
)
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db


class MacroSourceTest(TimRouteTest):
    """Tests the macroSource route."""

    def make_docs(
        self, folder: str, preamble: str, own: str = ""
    ) -> tuple[DocInfo, DocInfo]:
        """
        Makes a document and its preamble.

        :param folder: The folder of the document in the user's own folder.
        :param preamble: The text of the preamble.
        :param own: The text of the document.
        :return: The document and the preamble.
        """
        root = f"{self.current_user.get_personal_folder().path}/{folder}"
        p = self.try_create_doc(
            f"{root}/{TEMPLATE_FOLDER_NAME}/{PREAMBLE_FOLDER_NAME}/{DEFAULT_PREAMBLE_DOC}",
            initial_par=preamble,
        )
        return self.try_create_doc(f"{root}/d", initial_par=own or "text"), p

    def sources(self, d: DocInfo, name: str) -> list[dict]:
        """
        Asks for the sources of a macro.

        :param d: The document that uses the macro.
        :param name: The name of the macro.
        :return: The definitions.
        """
        return self.get(f"/macroSource/{d.id}", query_string={"name": name})["sources"]

    def check(self, d: DocInfo, name: str, *expected: tuple) -> list[dict]:
        """
        Checks the sources of a macro.

        :param d: The document that uses the macro.
        :param name: The name of the macro.
        :param expected: Document, index of the block, setting, whether in
            effect and line of each definition.
        :return: The definitions.
        """
        found = self.sources(d, name)
        self.assertEqual(
            [
                (p.id, p.document.get_paragraphs()[i].get_id(), kind, eff, line)
                for p, i, kind, eff, line in expected
            ],
            [
                (s["doc_id"], s["par_id"], s["kind"], s["effective"], s["line"])
                for s in found
            ],
        )
        return found

    def test_preamble_and_own(self):
        """The definitions of the preamble and the document are found."""
        self.login_test1()
        d, p = self.make_docs(
            "own",
            """
``` {settings=""}
css: ""
macros:
  a: 1
  b: 2
  person:
    age: 5
```

``` {settings=""}
macros:
  c: 3
fieldmacros:
  - t1
  - "t2.points=pts"
```
""",
            """
``` {settings=""}
macros:
  a: 10
```
""",
        )
        found = self.check(
            d, "a", (d, 0, "macros", True, 3), (p, 0, "macros", False, 4)
        )
        own_id = d.document.get_paragraphs()[0].get_id()
        self.assertEqual(f"/view/{d.path}#{own_id}", found[0]["url"])
        self.assertTrue(found[1]["can_edit"])
        self.check(d, "b", (p, 0, "macros", True, 5))
        self.check(d, "c", (p, 1, "macros", True, 3))
        self.check(d, "person.age", (p, 0, "macros", True, 7))
        self.check(d, "person.age.x", (p, 0, "macros", True, 7))
        self.check(d, "t1", (p, 1, "fieldmacros", True, 5))
        self.check(d, "pts", (p, 1, "fieldmacros", True, 6))
        self.check(d, "t2")
        self.check(d, "missing")
        self.assertFalse(
            self.get(f"/macroSource/{d.id}", query_string={"name": "a"})["builtin"]
        )
        self.assertTrue(
            self.get(f"/macroSource/{d.id}", query_string={"name": "docid"})["builtin"]
        )

    def test_code_macros(self):
        """Macro and set tags are found in the texts that are added to every block."""
        self.login_test1()
        code = """
``` {settings=""}
globalmacros:
  %s: |!!
{%% macro hello(x) %%}hi{%% endmacro %%}
{%% set one, two = 1, 2 %%}
!!
```
"""
        d, p = self.make_docs("code", code % "ADDFOREVERY", code % "ADDFOREVERY")
        kind = "globalmacros.ADDFOREVERY"
        self.check(d, "hello", (d, 0, kind, True, 4), (p, 0, kind, False, 4))
        self.check(d, "two", (d, 0, kind, True, 5), (p, 0, kind, False, 5))
        self.check(d, "hell")
        d, p = self.make_docs("ccode", code % "CADDFOREVERY")
        self.check(d, "hello", (p, 0, "globalmacros.CADDFOREVERY", True, 4))

    def test_reference(self):
        """The source of a referenced settings block is the original block."""
        self.login_test1()
        src = self.try_create_doc(
            initial_par='``` {settings=""}\nmacros:\n  far: 1\n```'
        )
        src_id = src.document.get_paragraphs()[0].get_id()
        d, p = self.make_docs(
            "ref", f'#- {{settings="" rd="{src.id}" rp="{src_id}"}}\n'
        )
        found = self.check(d, "far", (src, 0, "macros", True, 3))
        self.assertEqual(
            {"doc_id": p.id, "par_id": p.document.get_paragraphs()[0].get_id()},
            found[0]["via"],
        )

    def test_translation(self):
        """A translation finds the macros of the original through its own block."""
        self.login_test1()
        d = self.try_create_doc(
            initial_par='``` {settings=""}\nmacros:\n  tr: 1\n```\n\n#-\n%%tr%%'
        )
        tr = self.create_translation(d)
        found = self.check(tr, "tr", (d, 0, "macros", True, 3))
        self.assertEqual(tr.id, found[0]["via"]["doc_id"])

    def test_recursive_settings(self):
        """Macros of recursive settings are found, also those with a made up name."""
        self.login_test1()
        d, p = self.make_docs(
            "rec",
            """
``` {settings="rec"}
macros:
  full: "%%base%%/x"
  gen_%%base%%: 2
charmacros:
  "§": "%%base%%"
```
""",
            """
``` {settings=""}
macros:
  base: root
```
""",
        )
        # Use the normal settings first: the sources must not depend on the cache.
        macros = d.document.get_settings(show_errors=True).get("macros")
        self.assertEqual("root/x", macros["full"])
        self.assertEqual(2, macros["gen_root"])
        self.check(d, "full", (p, 0, "macros", True, 3))
        self.check(d, "gen_root", (p, 0, "macros", True, None))
        self.check(d, "base", (d, 0, "macros", True, 3))
        self.check(d, "§", (p, 0, "charmacros", True, 6))

    def test_values_agree_with_settings(self):
        """The value of the definition in effect is the one that the document uses."""
        self.login_test1()
        block = '``` {settings=""}\nmacros:\n  a: %s\n  b%s: %s\n```\n'
        d, _ = self.make_docs(
            "agree",
            "\n".join(block % (i, i % 3, i) for i in range(5)),
            "\n".join(block % (i, i % 4, i) for i in range(5, 9)),
        )
        settings = d.document.get_settings_with_sources()
        self.assertEqual(
            d.document.get_settings().get_yaml_block().values,
            settings.get_yaml_block().values,
        )
        sources = settings.get_yaml_block().sources.children["macros"].children
        for name, value in settings.get("macros").items():
            self.assertEqual(
                [value], [s.value for s in sources[name].definitions if s.effective]
            )

    def test_access(self):
        """The route needs edit access, and it hides documents of other users."""
        self.login_test2()
        secret = self.try_create_doc(
            initial_par='``` {settings=""}\nmacros:\n  s: 1\n```'
        )
        secret_id = secret.document.get_paragraphs()[0].get_id()
        self.login_test1()
        d, p = self.make_docs(
            "access",
            '``` {settings=""}\nmacros:\n  a: 1\n```',
            f'#- {{settings="" rd="{secret.id}" rp="{secret_id}"}}\n',
        )
        for s in self.sources(d, "s"):
            self.assertIsNone(s["path"])
            self.assertIsNone(s["url"])
            self.assertIsNone(s["line"])
            self.assertFalse(s["can_edit"])
        self.test_user_2.grant_access(d, AccessType.view)
        db.session.commit()
        self.login_test2()
        self.get(f"/macroSource/{d.id}", query_string={"name": "a"}, expect_status=403)
        self.test_user_2.grant_access(d, AccessType.edit)
        db.session.commit()
        (found,) = self.sources(d, "a")
        self.assertEqual(p.path, found["path"])
        self.assertIsNone(found["line"])
        self.assertFalse(found["can_edit"])
