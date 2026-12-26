"""Server tests for finding the settings blocks that define a macro."""
from timApp.auth.accesstype import AccessType
from timApp.document.docinfo import DocInfo
from timApp.document.specialnames import (
    DEFAULT_PREAMBLE_DOC,
    PREAMBLE_FOLDER_NAME,
    TEMPLATE_FOLDER_NAME,
)
from timApp.document.usercontext import UserContext
from timApp.document.viewcontext import default_view_ctx
from timApp.plugin.plugin import Plugin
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


class MacroQueryTest(TimRouteTest):
    """Tests explaining the text that is selected in the editor."""

    SETTINGS = """
``` {settings=""}
macros:
  a: 5
  b: 7
  text: "x<y"
  person:
    age: 40
globalmacros:
  glob: "G%%a%%"
  ADDFOREVERY: |!!
{% macro double(x) %}%%x*2%%{% endmacro %}
!!
charmacros:
  "§": "%%b%%"
urlmacros:
  u: 1
```
"""

    def setUp(self) -> None:
        """Makes the document whose macros are used."""
        super().setUp()
        self.login_test1()
        self.d = self.try_create_doc(initial_par=self.SETTINGS)

    def ask(self, selected: str, before: str = "", after: str = "", **url: str) -> dict:
        """
        Explains a selection.

        :param selected: The selected text.
        :param before: The text before it.
        :param after: The text after it.
        :param url: The parameters of the URL.
        :return: The explanation.
        """
        return self.json_post(
            f"/macroSource/{self.d.id}",
            {
                "before": before,
                "selected": selected,
                "after": after,
                "urlmacros": url,
            },
        )

    def check(self, result: dict, value: str | None, *macros: tuple) -> None:
        """
        Checks an explanation.

        :param result: The explanation.
        :param value: The expected value of the whole text.
        :param macros: The name, status, value and number of sources of each macro.
        """
        self.assertIsNone(result["error"])
        self.assertEqual(value, result["value"])
        self.assertEqual(
            list(macros),
            [
                (m["name"], m["status"], m["value"], len(m["sources"]))
                for m in result["macros"]
            ],
        )

    def test_one_macro(self):
        """A macro can be selected with or without its delimiters."""
        a = ("a", "value", "5", 1)
        for s in ("a", "%%a%%", " a ", "%%a", "a%%", "%a%"):
            with self.subTest(s):
                self.check(self.ask(s), None, a)
        self.check(self.ask("person.age"), None, ("person.age", "value", "40", 1))
        self.check(self.ask("text"), None, ("text", "value", "x<y", 1))
        self.check(self.ask("nothing"), None, ("nothing", "undefined", None, 0))
        self.check(self.ask("nothing.x"), None, ("nothing.x", "undefined", None, 0))

    def test_text(self):
        """All the macros of a text are explained, and the value of the text."""
        a, b = ("a", "value", "5", 1), ("b", "value", "7", 1)
        self.check(self.ask("%%a%% on %%b%%"), "5 on 7", a, b)
        self.check(self.ask("a+b"), "12", a, b)
        self.check(self.ask("%%a|fmt('5.2f')%%"), " 5.00", a)
        self.check(self.ask("%%glob%%"), None, ("glob", "value", "G5", 1))
        self.check(self.ask("§"), "7", ("§", "value", "%%b%%", 1), b)
        self.check(self.ask("%%u%%", u="3"), None, ("u", "value", "3", 1))

    def test_function(self):
        """A call has a value, and the function its source."""
        f = ("double", "function", None, 1)
        self.check(self.ask("%%double(a)%%"), "10", f, ("a", "value", "5", 1))
        self.check(self.ask("double(4)"), "8", f)
        self.check(self.ask("double"), None, f)
        r = self.ask("range(3)|list")
        self.check(r, "[0, 1, 2]", ("range", "function", None, 0))
        self.assertTrue(r["macros"][0]["builtin"])

    def test_cursor(self):
        """Without a selection the macro at the cursor is used."""
        a = ("a", "value", "5", 1)
        self.check(self.ask("", "%%b%% %%", "a%% x"), None, a)
        self.check(self.ask("", "%%b%% %%a%", "% x"), None, a)
        self.check(self.ask("", "{% if a", " %}"), None, a)
        r = self.ask("", "x ", " y")
        self.assertEqual("", r["text"])
        self.assertEqual([], r["macros"])

    def test_local(self):
        """The definitions of the block are used, but not those of other blocks."""
        for before in (
            "{% set a = 6 %}\n",
            "{% set a %}6{% endset %}\n",
            "{!!!LOCAL\na: 6\n!!!}\n",
        ):
            with self.subTest(before):
                r = self.ask("%%a%%", before)
                self.check(r, None, ("a", "value", "6", 1))
                self.assertTrue(r["macros"][0]["local"])
        r = self.ask("%%a%%", "{% set a = 6 %}\n\n#-\n")
        self.check(r, None, ("a", "value", "5", 1))
        self.assertFalse(r["macros"][0]["local"])
        r = self.ask("i", "{% for k, i in [] %}%%", "%%{% endfor %}")
        self.check(r, None, ("i", "undefined", None, 0))
        self.assertTrue(r["macros"][0]["local"])
        r = self.ask("p", "{% macro f(o, p) %}%%", "%%{% endmacro %}")
        self.assertTrue(r["macros"][0]["local"])

    def test_errors(self):
        """Errors are told as text, and the macros are still explained."""
        r = self.ask("just some words")
        self.assertTrue(r["error"])
        self.assertEqual([], r["macros"])
        r = self.ask("%%a/0%%")
        self.assertIn("division by zero", r["error"])
        self.assertNotIn("<", r["error"])
        self.assertEqual("5", r["macros"][0]["value"])

    def test_access(self):
        """Explaining needs edit access."""
        self.test_user_2.grant_access(self.d, AccessType.view)
        db.session.commit()
        self.login_test2()
        self.json_post(
            f"/macroSource/{self.d.id}",
            {"before": "", "selected": "a", "after": ""},
            expect_status=403,
        )

    def expand(
        self, selected: str, before: str = "", after: str = "", area: bool = True
    ) -> list[str]:
        """
        Expands the macros of the selected blocks.

        :param selected: The selected text.
        :param before: The text before it.
        :param after: The text after it.
        :param area: Whether an area is being edited.
        :return: The blocks without the surrounding white space.
        """
        blocks = self.json_post(
            f"/expandedSource/{self.d.id}",
            {"before": before, "selected": selected, "after": after, "area": area},
        )
        self.assertEqual([None] * len(blocks), [b["error"] for b in blocks])
        return [b["text"].strip() for b in blocks]

    def test_expanded_source(self):
        """The blocks at the cursor or in the selection are expanded."""
        one = "#- {.x #y}\n%%a%%\n{% if b %}\n- %%b%%\n{% endif %}\n"
        two = '``` {plugin="textfield"}\nx: %%b%%\n```\n'
        three = '#- {nomacros="true"}\n%%a%%\n'
        text = one + two + three
        blocks = ["5\n- 7", "```\nx: 7\n```", "%%a%%"]
        for i, start in enumerate((0, len(one), len(one + two))):
            size = len((one, two, three)[i])
            for pos in (start, start + 3, start + size - 1):
                with self.subTest(pos):
                    self.assertEqual(
                        [blocks[i]], self.expand("", text[:pos], text[pos:])
                    )
        self.assertEqual(blocks, self.expand(text))
        self.assertEqual(blocks[:2], self.expand(one + two, "", three))
        self.assertEqual(
            blocks[:2],
            self.expand(text[13 : len(one) + 9], text[:13], text[len(one) + 9 :]),
        )
        self.assertEqual([], self.expand(""))

    def test_expanded_code_block(self):
        """A code block without attributes is a part of the block being edited."""
        text = "%%a%%\n\n```\n%%b%%\n```\n"
        self.assertEqual(["5\n\n```\n7\n```"], self.expand("", "", text, area=False))
        self.assertEqual(["5"], self.expand("", "", text))

    def test_expanded_settings_and_errors(self):
        """Settings are not expanded, and an error is told as text."""
        text = '``` {settings=""}\nmacros:\n  z: "%%a%%"\n```'
        self.assertEqual(['```\nmacros:\n  z: "%%a%%"\n```'], self.expand(text))
        (b,) = self.json_post(
            f"/expandedSource/{self.d.id}",
            {"before": "%%a/0%%", "selected": "", "after": ""},
        )
        self.assertEqual("", b["text"])
        self.assertIn("division by zero", b["error"])

    def test_expanded_access(self):
        """Expanding needs edit access."""
        self.login_test2()
        self.json_post(
            f"/expandedSource/{self.d.id}",
            {"before": "", "selected": "a", "after": ""},
            expect_status=403,
        )

    def test_random_numbers(self):
        """The random numbers of the block are those that its plugin has on the page."""
        md = (
            '``` {#rndtask plugin="csPlugin" rnd="[[-10,10],[-10,-1]]" seed="answernr"}\n'
            "type: text\n"
            "stem: 'N%%rnd[0]%%,%%rnd[1]%%N'\n"
            "```\n"
        )
        d = self.create_doc(initial_par=md)
        par = d.document.get_paragraphs()[0]
        par_id = par.get_id()
        plugin = Plugin.from_paragraph(
            par, default_view_ctx, UserContext.from_one_user(self.test_user_1)
        )
        first, second = plugin.values["stem"].strip("N").split(",")
        pos = md.index("%%rnd[0]") + 4
        params = {"before": md[:pos], "selected": "", "after": md[pos:], "par": par_id}
        r = self.json_post(f"/macroSource/{d.id}", params)
        self.check(r, first, ("rnd", "value", f"[{first}, {second}]", 0))
        self.assertTrue(r["macros"][0]["local"])
        (b,) = self.json_post(f"/expandedSource/{d.id}", params)
        self.assertIn(f"N{first},{second}N", b["text"])

        # A new block has no id, but its numbers do not change all the time.
        del params["par"]
        for route in ("macroSource", "expandedSource"):
            self.assertEqual(
                self.json_post(f"/{route}/{d.id}", params),
                self.json_post(f"/{route}/{d.id}", params),
            )

    def test_named_random_numbers(self):
        """The names of rndnames are found also in other blocks than plugins."""
        text = '#- {rndnames="r1,r2" r1="s1:[5,5]" r2="s1:[6,6]"}\n%%r1[0]+r2[0]%%'
        r = self.ask("%%r1[0]+r2[0]%%", text[: -len("%%r1[0]+r2[0]%%")])
        self.check(r, "11", ("r1", "value", "[5]", 0), ("r2", "value", "[6]", 0))
        self.assertEqual(["11"], self.expand(text))

    def test_expanded_attributes(self):
        """The macros of attributes are expanded in those that TIM expands."""

        def expand(text: str, view: str) -> list[tuple[str, str | None]]:
            """
            Expands the attributes of one block.

            :param text: The text of the block.
            :param view: The name of the view of the page.
            :return: The names of the attributes that have macros and the values.
            """
            (b,) = self.json_post(
                f"/expandedSource/{self.d.id}",
                {"before": text, "selected": "", "after": "", "view": view},
            )
            self.assertEqual([None], list({a["error"] for a in b["attributes"]}))
            return [(a["name"], a["value"]) for a in b["attributes"]]

        text = (
            '``` {#t plugin="csPlugin" rnd="[[1,5]]" x="%%a%%" '
            'visible="%% False | isview%%" nocache="true"}\ntype: text\n```'
        )
        for view, value in ("view", "False"), ("teacher", "True"):
            self.assertEqual([("x", None), ("visible", value)], expand(text, view))
            r = self.json_post(
                f"/macroSource/{self.d.id}",
                {
                    "before": "",
                    "selected": "%% False | isview%%",
                    "after": "",
                    "view": view,
                },
            )
            self.assertEqual(value, r["value"])
        # Only an area can be collapsed.
        self.assertEqual(
            [("collapse", "True")],
            expand('#- {area="x" collapse="%%a > 0%%"}', "view"),
        )
        self.assertEqual(
            [("collapse", None)], expand('#- {collapse="%%a > 0%%"}\nx', "view")
        )
        self.assertEqual(
            [("question", "\n5")],
            expand('``` {plugin="qst" question="%%a%%"}\nx: 1\n```', "view"),
        )

    def test_attributes_on_page(self):
        """The value of visible is the one that the page uses."""
        d = self.create_doc()
        for macro, view, shown in (
            ("False | isview", "view", False),
            ("False | isview", "teacher", True),
            ("username[0:4]=='test'", "view", True),
            ("username[0:5]=='Anony'", "view", False),
        ):
            with self.subTest(macro=macro, view=view):
                text = f'#- {{visible="%%{macro}%%" nocache=true}}\nsometext'
                d.document.update(text, d.document.export_markdown())
                page = self.get(f"/{view}/{d.path}")
                self.assertEqual(shown, "sometext" in page)
                (b,) = self.json_post(
                    f"/expandedSource/{d.id}",
                    {"before": text, "selected": "", "after": "", "view": view},
                )
                self.assertEqual(str(shown), b["attributes"][0]["value"])

    def test_attribute_error(self):
        """An error of an attribute is told, and the text is still shown."""
        (b,) = self.json_post(
            f"/expandedSource/{self.d.id}",
            {"before": '#- {visible="%%a/0%%"}\n%%a%%', "selected": "", "after": ""},
        )
        self.assertEqual("5", b["text"].strip())
        self.assertIsNone(b["attributes"][0]["value"])
        self.assertIn("division by zero", b["attributes"][0]["error"])
