"""Tests for finding a document x.md with a URL that has only x."""

from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db


class MdUrlFallbackTest(TimRouteTest):
    """Tests the search order of DocEntry.find_by_url_path in the routes."""

    def make_doc(self, name: str, text: str = "teksti") -> DocInfo:
        """Creates a document to the personal folder of the current user.

        :param name: The path of the document in the personal folder.
        :param text: The text of the document.
        :return: The created document.
        """
        d = self.create_doc(self.get_personal_item_path(name), initial_par=text)
        assert d is not None
        return d

    def assert_url_finds(self, path: str, item_id: int) -> None:
        """Checks which item the path of a URL means.

        :param path: The path in the URL.
        :param item_id: The id of the expected document or folder.
        """
        self.assertEqual(item_id, self.get(f"/itemInfo/{path}")["id"])

    def test_routes(self):
        """The routes that show a document find it without .md."""
        self.login_test1()
        d = self.make_doc("mdroutes/x.md", "sisältö md-tiedostosta")
        short = d.path.removesuffix(".md")
        for route in ("view", "teacher", "answers"):
            with self.subTest(route=route):
                self.get(f"/{route}/{short}", expect_contains="md-tiedostosta")
        self.get(f"/manage/{short}", expect_contains=d.path)
        self.get(f"/download/{short}", expect_contains="md-tiedostosta")
        self.assertEqual([], self.get(f"/docUploads/{short}"))
        self.get(f"/read/stats/{short}")
        self.get(f"/docViewInfo/{short}")
        self.assert_url_finds(short, d.id)
        # The full name and the id work as before.
        self.assert_url_finds(d.path, d.id)
        self.assert_url_finds(str(d.id), d.id)
        self.get(f"/view/{short}-muu", expect_status=404)

    def test_print(self):
        """Printing finds the document without .md and also by id."""
        self.login_test1()
        d = self.make_doc("mdprint/x.md", "tulostettava")
        short = d.path.removesuffix(".md")
        for path in (short, d.path, d.id):
            with self.subTest(path=path):
                self.get(
                    f"/print/{path}",
                    query_string={"file_type": "plain"},
                    expect_contains="tulostettava",
                )

    def test_exact_document_wins(self):
        """A document x can be created beside x.md, and the URL x then means it."""
        self.login_test1()
        md = self.make_doc("mdexact/x.md")
        short = md.path.removesuffix(".md")
        self.create_translation(md)
        self.assert_url_finds(short, md.id)
        exact = self.make_doc("mdexact/x")
        self.assert_url_finds(short, exact.id)
        self.assert_url_finds(md.path, md.id)
        # x has no translation, and that of the other document is not shown.
        self.get(f"/view/{short}/en", expect_status=404)

    def test_folder_wins(self):
        """A folder is not hidden by a .md document of the same name."""
        self.login_test1()
        md = self.make_doc("mdfolder/x.md")
        self.create_translation(md, lang="en")
        folder = self.create_folder(self.get_personal_item_path("mdfolder/x"))
        self.assert_url_finds(folder["path"], folder["id"])
        self.get(f"/view/{folder['path']}/en", expect_status=404)

    def test_translation(self):
        """The path x/en means the document x/en.md or the translation x.md/en."""
        self.login_test1()
        md = self.make_doc("mdtr/x.md")
        short = md.path.removesuffix(".md")
        tr = self.create_translation(md, lang="en")
        assert tr is not None
        self.assert_url_finds(f"{short}/en", tr.id)
        self.assert_url_finds(f"{md.path}/en", tr.id)
        self.get(f"/view/{short}/sv", expect_status=404)
        # The folder x comes along with the document in it.
        in_folder = self.make_doc("mdtr/x/en.md")
        self.assert_url_finds(f"{short}/en", in_folder.id)

    def test_number_is_only_an_id(self):
        """A document 123.md is not found with the URL 123."""
        self.login_test1()
        d = self.make_doc("mdid/x")
        number = 987654321
        DocEntry.create(f"{d.id}.md")
        DocEntry.create(f"{number}.md")
        db.session.commit()
        self.assert_url_finds(str(d.id), d.id)
        self.assertIsNone(DocEntry.find_by_url_path(str(number)))

    def test_other_searches_need_the_exact_path(self):
        """Code that does not search with a URL does not find x.md with x."""
        self.login_test1()
        d = self.make_doc("mdplain/x.md")
        short = d.path.removesuffix(".md")
        self.assertIsNone(DocEntry.find_by_path(short))
        self.assertIsNone(DocEntry.find_by_path(short, fallback_to_id=True))

    def test_userselect_needs_the_exact_path(self):
        """UserSelect does not change the rights of x.md when it is told x."""
        self.login_test1()
        target = self.make_doc("mdrights/x.md")
        short = target.path.removesuffix(".md")
        plugin = self.create_doc(
            initial_par=f"""
``` {{#sel plugin="userSelect"}}
groups:
    - {self.current_group().name}
actions:
    addPermission:
        - doc_path: {short}
          type: view
          time:
            type: always
```
"""
        )
        assert plugin is not None
        self.json_post(
            "/userSelect/apply",
            {
                "par": {
                    "doc_id": plugin.id,
                    "par_id": plugin.document.get_paragraphs()[0].id,
                },
                "username": self.test_user_1.name,
            },
            expect_status=404,
            expect_contains=f"Can't find document {short}",
            json_key="error",
        )
