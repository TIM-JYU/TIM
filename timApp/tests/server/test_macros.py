"""Server tests for macros."""
import html

from timApp.auth.accesstype import AccessType
from timApp.document.docentry import DocEntry
from timApp.document.specialnames import (
    TEMPLATE_FOLDER_NAME,
    PREAMBLE_FOLDER_NAME,
    DEFAULT_PREAMBLE_DOC,
)
from timApp.document.usercontext import UserContext
from timApp.document.viewcontext import default_view_ctx
from timApp.markdown.markdownconverter import expand_macros, md_to_html
from timApp.plugin.plugin import Plugin
from timApp.tests.db.timdbtest import TEST_USER_1_ID, TEST_USER_2_ID
from timApp.tests.server.timroutetest import TimRouteTest, get_content
from timApp.tim_app import app
from timApp.timdb.sqa import db
from timApp.user.user import User, UserInfo
from timApp.user.usergroup import UserGroup
from timApp.user.userutils import grant_access
from timApp.util.utils import decode_csplugin


class MacroTest(TimRouteTest):
    def test_macro_doc(self):
        self.login_test1()
        doc = self.try_create_doc(
            settings={"macro_delimiter": "%%", "macros": {"rivi": "kerros"}}
        ).document
        table_text = """
{% set sarakeleveys = 50 %}
{% set sarakkeet = ['eka', 'toka', 'kolmas', 'neljäs'] %}
{% set rivit = ['eka', 'toka', 'kolmas', 'neljäs', 'viides'] %}

{% for x in sarakkeet %} %%'-'*sarakeleveys%% {% endfor %}

{% for r in rivit %}
{% for s in sarakkeet %}%%('{} {}, {} sarake').format(r,rivi,s).rjust(sarakeleveys)%% {% endfor %}

{% endfor %}
{% for x in sarakkeet %} %%'-'*sarakeleveys%% {% endfor %}
            """
        table_html = md_to_html(table_text, sanitize=True, macros={"rivi": "kerros"})

        self.new_par(doc, table_text, json_key="texts", expect_contains=table_html)
        self.get(f"/view/{doc.doc_id}", expect_contains=table_html)

    def test_user_macros(self):
        self.login_test1()
        d = self.try_create_doc(
            initial_par=r"""Username is %%username%% and real name is %%realname%% and email is %%useremail%% and 
            logged name is %%loggedUsername%% and id is %%userid%%

#-
Percents: \%\%
#-
Broken: %%

``` {#test plugin="csPlugin"}
type: cs
header: %%username%% and %%realname%%
```
            """
        )
        self.test_user_2.grant_access(d, AccessType.view)
        db.session.commit()

        pars = self.get(d.url, as_tree=True).cssselect(".parContent")
        self.assertEqual(
            f"Username is {self.test_user_1.name} and real name is"
            f" {self.test_user_1.real_name} and email is {self.test_user_1.email}"
            f" and logged name is {self.test_user_1.name} and id is {self.test_user_1.id}",
            pars[0].text_content().strip(),
        )
        self.assertEqual("Percents: %%", pars[1].text_content().strip())
        self.assertEqual(
            "Syntax error in macro template: unexpected 'end of template'",
            pars[2].text_content().strip(),
        )
        p, _ = Plugin.from_task_id(
            f"{d.id}.test",
            UserContext.from_one_user(db.session.get(User, TEST_USER_1_ID)),
            default_view_ctx,
        )
        self.assertEqual("testuser1 and Test user 1", p.values["header"])
        self.login_test2()
        self.assertEqual(
            f"Username is {self.test_user_2.name} and real name is"
            f" {self.test_user_2.real_name} and email is {self.test_user_2.email}"
            f" and logged name is {self.test_user_2.name} and id is {self.test_user_2.id}",
            self.get(f"/view/{d.id}", as_tree=True)
            .cssselect(".parContent")[0]
            .text_content()
            .strip(),
        )
        p, _ = Plugin.from_task_id(
            f"{d.id}.test",
            UserContext.from_one_user(db.session.get(User, TEST_USER_2_ID)),
            default_view_ctx,
        )
        self.assertEqual("testuser2 and Test user 2", p.values["header"])

    def test_user_nocache(self):
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
#- {nocache=true}
I am %%username%%.
        """
        )
        self.assert_content(self.get(d.url, as_tree=True), ["I am testuser1."])

    def test_macro_only_delimiter(self):
        self.login_test1()
        doc = self.try_create_doc(settings={"macro_delimiter": "%%"}).document
        self.new_par(
            doc,
            "{% set a = 123456+1 %}%%a%%",
            json_key="texts",
            expect_contains="123457",
        )

    def test_null_macros(self):
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
``` {plugin=showVideo}
```
"""
        )
        d.document.set_settings({"macros": None})
        r = self.get(d.url, as_tree=True).cssselect(".parContent tim-video")
        self.assertTrue(r)

    def test_invalid_macros(self):
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
``` {plugin=showVideo}
```
"""
        )
        d.document.set_settings({"macros": "invalid"})
        self.get(d.url)
        d.document.set_settings({"macros": {"a": {"b": "c"}}})
        self.get(d.url)

    def test_doc_macros(self):
        self.login_test1()
        d = self.try_create_doc()
        d.document.add_paragraph("%%docid%% %%docpath%%")
        e = self.get(d.url, as_tree=True)
        self.assert_content(e, [f"{d.id} {d.path}"])

    def test_host_macros(self):
        self.login_test1()
        d = self.try_create_doc(initial_par="%%host%%")
        e = self.get(d.url, as_tree=True)
        self.assert_content(e, [app.config["TIM_HOST"]])

    def assert_globalmacros_with_reference(self, addforevery_name: str):
        self.login_test1()
        current_user = self.current_user
        assert current_user is not None
        pp = current_user.get_personal_folder().path
        pp = f"{pp}/{addforevery_name.lower()}"
        d = self.try_create_doc(
            f"{pp}/a/b/d1",
            initial_par="""
this is a %%x()%%
#- {plugin=csPlugin}
type: cs
stem: this is a %%x()%%
                            """,
            settings={
                "globalmacros": {addforevery_name: "{% macro x() %}cat{% endmacro %}"}
            },
        )
        self.create_doc(
            f"{pp}/a/{TEMPLATE_FOLDER_NAME}/{PREAMBLE_FOLDER_NAME}/{DEFAULT_PREAMBLE_DOC}",
            settings={
                "globalmacros": {addforevery_name: "{% macro x() %}law{% endmacro %}"}
            },
        )
        d2 = self.try_create_doc(f"{pp}/a/c/d2", initial_par="""this is the %%x()%%""")
        p = d2.document.get_paragraphs()[0].create_reference(d.document)
        d.document.add_paragraph_obj(p)
        d.document.clear_mem_cache()
        tree = self.get(d.url, as_tree=True)
        pars = get_content(tree)
        self.assertEqual(
            ["", "this is a cat", "this is the law"], pars[:-2] + pars[-1::]
        )
        plugins = tree.cssselect("cs-runner")
        self.assertEqual("this is a cat", decode_csplugin(plugins[0])["stem"])

    def test_globalmacros_with_reference(self):
        self.assert_globalmacros_with_reference("ADDFOREVERY")

    def test_globalmacros_with_cached_and_reference(self):
        self.assert_globalmacros_with_reference("CADDFOREVERY")

    def test_cached_globalmacros_and_users(self):
        """The macros of CADDFOREVERY that depend on the user are not taken from
        an expansion for someone else or without a user in the same request."""
        source = """
{% set member = 'testuser1'|belongs %}
{% macro who() %}{% if member %}member{% else %}other{% endif %}{% endmacro %}
"""
        for name in ("ADDFOREVERY", "CADDFOREVERY"):
            self.login_test1()
            # The first block is expanded without a user, for the HTML cache.
            d = self.try_create_doc(
                initial_par="""
All: %%1+1%%

#- {nocache=true}
You: %%who()%% %%username%%""",
                settings={"globalmacros": {name: source}},
            )
            grant_access(UserGroup.get_logged_in_group(), d, AccessType.view)
            db.session.commit()
            self.assert_content(
                self.get(d.url, as_tree=True),
                ["", "All: 2", "You: member testuser1"],
            )
            self.login_test2()
            d.document.clear_mem_cache()
            for query in ({}, {"nocache": "true"}):
                self.assert_content(
                    self.get(d.url, as_tree=True, query_string=query),
                    ["", "All: 2", "You: other testuser2"],
                )

            settings = d.document.get_settings()
            texts = []
            with app.test_request_context("/"):
                for user in (None, self.test_user_1, self.test_user_2):
                    ctx = UserContext.from_one_user(user) if user else None
                    info = settings.get_macroinfo(default_view_ctx, ctx)
                    texts.append(
                        expand_macros(
                            "%%who()%%", info.get_macros(), settings, info.jinja_env
                        ).strip()
                    )
            self.assertEqual(["member", "other"], texts[1:])

    def test_usermacro_in_plugin(self):
        """User-specific macros in plugins."""
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
#- {plugin=csPlugin}
type: cs
stem: Hi, %%username%%!
        """
        )
        tree = self.get(d.url, as_tree=True)
        plugins = tree.cssselect("cs-runner")
        self.assertEqual("Hi, testuser1!", decode_csplugin(plugins[0])["stem"])

    def test_addforevery_only_settings(self):
        self.login_test1()
        x = self.try_create_doc(self.get_personal_item_path("x/y"))
        d = self.create_preamble_for(x)
        assert d is not None
        d.document.add_text(
            """
#- {settings=""}
#{%
globalmacros:
 ADDFOREVERY: hi
        """
        )
        r = self.get(d.url, as_tree=True)
        self.assert_content(r, ["#{%\nglobalmacros:\n ADDFOREVERY: hi"])

    def test_usermacros_no_xss(self):
        script = '<script>alert("hi")</script>'
        u, _ = User.create_with_group(
            UserInfo(
                username=script,
                full_name=script,
                email=script,
            )
        )
        db.session.commit()
        self.login(username=script)
        d = self.try_create_doc(
            initial_par="macros: %%username%% %%realname%% %%useremail%% %%doctitle%%",
            title=script,
        )
        r = self.get(d.url)
        self.assertNotIn(script, r)

    def test_fieldmacros(self):
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
#- {defaultplugin="textfield"}
{#field1 #}
""",
            settings={"fieldmacros": ["field1", "field1.points=f1p"]},
        )
        grant_access(UserGroup.get_anonymous_group(), d, AccessType.view)
        db.session.commit()
        # Automatic nocache for fields
        pars = d.document.add_text(
            """
#- { #fieldNoCache}
Field (nocache): %%field1%%
Field points (nocache): %%f1p%%

#- {nocache="false" #fieldWithCache}
Field: %%field1%%
Field points: %%f1p%%
"""
        )

        self.add_answer(d, "field1", "answer1", user=self.test_user_1)
        self.add_answer(d, "field1", "answer2", points=1, user=self.test_user_2)
        db.session.commit()

        r = self.get(d.url, as_tree=True)
        self.assertEqual(
            "Field (nocache): answer1 Field points (nocache): None",
            r.cssselect(f"#{pars[0].id} .parContent")[0].text_content().strip(),
            "Non-cached fieldmacros should fetch the latest answer with no points set",
        )
        self.assertEqual(
            "Field: Field points:",
            r.cssselect(f"#{pars[1].id} .parContent")[0].text_content().strip(),
            "Cached fieldmacros should not fetch any answers",
        )

        self.login_test2()
        r = self.get(d.url, as_tree=True)
        self.assertEqual(
            "Field (nocache): answer2 Field points (nocache): 1.0",
            r.cssselect(f"#{pars[0].id} .parContent")[0].text_content().strip(),
            "Non-cached fieldmacros should fetch the latest answer with the points as a float",
        )
        self.assertEqual(
            "Field: Field points:",
            r.cssselect(f"#{pars[1].id} .parContent")[0].text_content().strip(),
            "Cached fieldmacros should not fetch any answers",
        )

        self.logout()
        r = self.get(d.url, as_tree=True)
        self.assertEqual(
            "Field (nocache): Field points (nocache):",
            r.cssselect(f"#{pars[0].id} .parContent")[0].text_content().strip(),
            "Anonymous users should not see any answers",
        )
        self.assertEqual(
            "Field: Field points:",
            r.cssselect(f"#{pars[1].id} .parContent")[0].text_content().strip(),
            "Anonymous users should not see any answers",
        )

    def test_recursive_macros(self):
        self.login_test1()
        d = self.create_doc(
            title="d1",
            initial_par=r"""
``` {settings=""}
charmacros:
  §: "4"
macros:
  p: Cat
  color: red
```

``` {settings="rec"}
charmacros:
  W: t 
macros:
  first: §
  animal: %%p%%
```
``` {settings="rec"}
macros:
  What: %%animal%% 
  name: "doc: %%doctitle%%"
  smallAnimal: "small %%What%%"
  verySmallAnimal: "very %%smallAnimal%%"
  %%p%%: %%color%%
css: |!!
   .red { color: %%color%% !important; }
!!  
```
""",
        )
        if d is None:
            return
        settings = d.document.get_settings()
        self.assertEqual(
            {
                "charmacros": {"§": "4", "W": "t"},
                "macros": {
                    "p": "Cat",
                    "color": "red",
                    "first": 4,
                    "animal": "Cat",
                    "that": "Cat",
                    "name": "doc: d1",
                    "smallAnimal": "small Cat",
                    "verySmallAnimal": "very small Cat",
                    "Cat": "red",
                },
                "css": ".red { color: red !important; }\n",
            },
            settings.get_yaml_block(),
        )

    def test_recursive_macros_with_dynamic_values(self):
        """Tests chained recursive macros combined with urlmacros, fieldmacros, and LOCAL overrides."""
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
``` {settings=""}
urlmacros:
  vuosi: 2029
fieldmacros:
  - kentta
macros:
  b: "a"
  c: 1
  a1: "A Yksi"
```

``` {settings="rec"}
macros:
  hakemisto: "alku/%%vuosi%%/loppu"
  kenttapath: "polku/%%kentta%%/loppu"
  generoitu: "%% '%%' ~ b ~ c ~ '%%' %%"
  sisakkainen:
    arvo: "sub/%%vuosi%%"
```

#- {defaultplugin="textfield"}
{#kentta #}
"""
        )
        pars = d.document.add_text(
            """
#-
Default: %%hakemisto%% | %%kenttapath%% | %%generoitu%% | %%sisakkainen.arvo%%

#-
{!!!LOCAL
vuosi: 2028
!!!}
Local: %%hakemisto%% | %%sisakkainen.arvo%%
"""
        )
        # Ensure user input containing macro syntax is not evaluated as a macro
        self.add_answer(d, "kentta", "oma_%%vuosi%%", user=self.test_user_1)
        db.session.commit()

        tree = self.get(f"{d.url}?vuosi=2030", as_tree=True)
        self.assertEqual(
            "Default: alku/2030/loppu | polku/oma_/loppu | A Yksi | sub/2030",
            tree.cssselect(f"#{pars[0].id} .parContent")[0].text_content().strip(),
        )
        self.assertEqual(
            "Local: alku/2028/loppu | sub/2028",
            tree.cssselect(f"#{pars[1].id} .parContent")[0].text_content().strip(),
        )

    def test_recursive_settings_preview_error(self):
        """Tests that unquoted '%' values in recursive settings produce a clear preview error."""
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
``` {settings="rec"}
macros:
  a: "%%b%%"
  c: d
  b: "%%c%%"
```
"""
        )
        par_id = d.document.get_paragraphs()[0].id
        res = self.json_post(
            f"/preview/{d.id}",
            {
                "text": '``` {settings="rec"}\nmacros:\n  a: %%b%%\n  c: d\n  b: "%%c%%"\n```\n',
                "par": par_id,
                "preview": True,
            },
        )
        texts = res.get("texts", "")
        self.assertIn("Recursive calculation error", texts)
        self.assertIn("Hint: Values starting with '%'", html.unescape(texts))

    def test_recursive_macros_with_globalmacros(self):
        self.login_test1()
        d = self.create_doc(
            title="d1",
            initial_par=r"""
``` {settings=""}
charmacros:
  §: "4"
macros:
  p: Cat
  color: red
globalmacros: 
  g1: "{% macro g1(i) -%} g1%%i%% {%- endmacro %}"
  ADDFOREVERY: |!!
{% macro gm1(i) -%}
%%name%%%%i%%
{%- endmacro %}
!!
```

``` {settings="rec"}
charmacros:
  W: t 
macros:
  first: §
  animal: %%p%%
globalmacros: 
  g2: "{% macro g2(i) -%} g2%%i%% {%- endmacro %}"
  ADDFOREVERY: |!!
{% macro gm2(i) -%}
%%first%%%%i%%
{%- endmacro %}
!!
```

``` {settings="rec"}
macros:
  What: "%%animal%%" 
  name: "doc: %%doctitle%%"
  smallAnimal: "small %%What%%"
  verySmallAnimal: "very %%smallAnimal%%"
  "%%p%%": "%%color%%"
globalmacros: 
  g3: "{% macro g3(i) -%} g3%%i%% {%- endmacro %}"
  ADDFOREVERY: |!! 
{% macro gm3(i) -%}
%%smallAnimal%%%%i%%
{%- endmacro %}
!!
css: |!!
   .red { color: %%color%% !important; }
!!  
```

``` {settings=""}
globalmacros: 
  g4: "{% macro g4(i) -%} g4%%i%% {%- endmacro %}"
  ADDFOREVERY: |!! 
{% macro gm4(i) -%}
   gm4:%%i%%
{%- endmacro %}
!!
```
#-
```
%%g1%%
%%g2%%
%%g3%%
%%g4%%
- gm1: %%gm1(1)%%  %%g1(1)%%
- gm2: %%gm2(2)%%  %%g2(2)%%
- gm3: %%gm3(3)%%  %%g3(3)%%
- gm4: %%gm4(4)%%  %%g4(4)%%
```
""",
        )
        r = self.get(d.url, as_tree=True)
        code = r.cssselect("code")[0].text_content()
        self.assertEqual(
            """
- gm1: doc: d11  g11
- gm2: 42  g22
- gm3: small Cat3  g33
- gm4: gm4:4  g44
""".strip(),
            code.strip(),
        )

    def test_merge_hints_with_preamble(self):
        """The hints work when a document has several settings blocks."""
        self.login_test1()
        d = self.create_doc(
            self.get_personal_item_path("hints/d"),
            initial_par="""
``` {settings=""}
themes: [mine] #r
macros:
  old: 2 #r!
  missing: 2 #r!
  keep: 2 #r?
```

``` {settings=""}
macros:
  list: [2] #a
```
""",
        )
        p = self.create_preamble_for(d)
        p.document.add_text(
            """
``` {settings=""}
themes: [common]
macros:
  old: 1
  keep: 1
  list: [1]
```
"""
        )
        d = DocEntry.find_by_id(d.id)
        d.document.clear_mem_cache()
        values = d.document.get_settings().get_yaml_block().values
        self.assertEqual({"old": 2, "keep": 1, "list": [1, 2]}, values["macros"])
        self.assertEqual(["mine"], values["themes"])
