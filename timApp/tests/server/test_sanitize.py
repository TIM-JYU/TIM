"""Server tests for verifying the absence of XSS or other DOM sanitization issues in certain scenarios."""
from lxml import html

from timApp.document.docentry import DocEntry
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.user.usergroup import UserGroup


class SanitizeTest(TimRouteTest):
    def test_nocache_xss(self):
        self.login_test1()
        d = self.try_create_doc(
            initial_par='#- {nocache=true}\n<script class="evil">alert("hi")</script>'
        )
        r = self.get(d.url, as_tree=True)
        self.assertFalse(r.cssselect("script.evil"))

    def test_html_tag_sanitize(self):
        self.login_test1()
        d = self.try_create_doc(initial_par="<html></html>")
        self.get(d.url, as_tree=True)
        d.document.update("<html >Test</html >", d.document.export_markdown())
        self.get(d.url, as_tree=True)

    @staticmethod
    def create_empty_template() -> None:
        """Creates the printing template that has only the document, unless some test has created it."""
        path = "templates/printing/empty"
        if DocEntry.find_by_path(path):
            return
        DocEntry.create(
            path,
            UserGroup.get_anonymous_group(),
            initial_par="""
``` {.latex printing_template=""}
$body$
```""",
        )
        db.session.commit()

    def test_html_print_sanitize(self):
        self.create_empty_template()
        self.login_test1()
        d = self.try_create_doc(
            initial_par="<script>console.log(123)</script> <iframe src='https://www.google.com'></iframe> <p>Test</p>"
        )
        r: html.HtmlElement = self.get(
            f"{d.get_relative_url_for_view('print')}?file_type=html&template_doc_id=0",
            as_tree=True,
        )
        self.assert_elements_equal(
            r.find("body"),
            html.fromstring("<html><body><p>Test</p></body></html>").find("body"),
        )

    def test_textplain_sanitize(self):
        """With textplain: true an .html document is sanitized, with textplain: plain it is given as it is."""
        self.create_empty_template()
        self.login_test1()
        md = "<body>\n<script>console.log(123)</script>\n<p>Test</p>\n</body>"
        for textplain, mimetype in (True, "text/html"), ("plain", "text/plain"):
            with self.subTest(textplain=textplain):
                d = self.try_create_doc(
                    self.get_personal_item_path(f"textplain/{textplain}.html"),
                    initial_par="#-\n" + md,
                    settings={"textplain": textplain},
                )
                r = self.get(f"/print/{d.path}?template_doc_id=0", as_response=True)
                text = r.get_data(as_text=True)
                self.assertEqual(mimetype, r.mimetype)
                self.assertIn("<p>Test</p>", text)
                if textplain is True:
                    self.assertNotIn("<script", text)
                else:
                    self.assertEqual(md, text.strip())
