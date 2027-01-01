"""Server tests for the page of a document version and returning to a version."""

import os

from timApp.auth.accesstype import AccessType
from timApp.document.changelog import Changelog
from timApp.document.changelogentry import ChangelogEntry
from timApp.document.docinfo import DocInfo
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.document.version import Version
from timApp.document.version_page import diff_lines
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db


class VersionPageTest(TimRouteTest):
    def create_discussion(self) -> DocInfo:
        """
        Create a document with paragraphs of two users. The user 3 has manage access.

        :return: The document of the user 1.
        """
        self.login_test1()
        d = self.create_doc(initial_par="first")
        self.test_user_2.grant_access(d, AccessType.edit)
        self.test_user_3.grant_access(d, AccessType.manage)
        db.session.commit()
        self.login_test2()
        self.new_par(d.document, "second <script>x</script>")
        return d

    def replace_all(self, d: DocInfo, text: str) -> None:
        """
        Replace the whole document as on the manage page.

        :param d: The document.
        :param text: The new text.
        """
        self.json_post(
            f"/update/{d.id}",
            {"fulltext": text, "original": Document(d.id).export_markdown()},
        )

    def restore(
        self, d: DocInfo, version: Version, current: Version, **kwargs
    ) -> Document:
        """
        Return to a version as the form of the page does.

        :param d: The document.
        :param version: The version to return to.
        :param current: The version that the user saw as the current one.
        :param kwargs: The parameters for the request.
        :return: The document after that.
        """
        self.post(
            f"/version/{d.id}/{version[0]}/{version[1]}/restore",
            data={"current": f"{current[0]}.{current[1]}"},
            **{"expect_status": 302, **kwargs},
        )
        return Document(d.id)

    def authors(self, d: DocInfo) -> dict[str, set[str]]:
        """
        Get the authors of the paragraphs.

        :param d: The document.
        :return: The names of the authors by the text of the paragraph.
        """
        doc = Document(d.id)
        pars = doc.get_paragraphs()
        infos = doc.get_changelog(-1).get_authorinfo(pars)
        return {p.get_markdown(): set(infos[p.get_id()].usernames) for p in pars}

    def test_page(self):
        """The page shows the version and its differences to another version."""
        d = self.create_discussion()
        version = Document(d.id).get_version()
        url = f"/version/{d.id}/{version[0]}/{version[1]}"
        text = Document(d.id).export_markdown()
        self.replace_all(d, "only this")

        page = self.get(url, as_tree=True)
        # The HTML parser leaves the first line break of pre in the text.
        self.assertEqual(text, page.cssselect("#text")[0].text_content()[1:])
        self.get(f"/download/{url[9:]}", expect_content=text)
        self.assertEqual([], page.cssselect("#text script, #diff script"))
        self.assertRegex(
            page.cssselect("main > p")[0].text_content(),
            r"^\d\d\.\d\d\.\d{4} \d\d:\d\d:\d\d, testuser2$",
        )
        deleted = [e.text_content() for e in page.cssselect("#diff del")]
        added = [e.text_content() for e in page.cssselect("#diff ins")]
        self.assertIn("only this", deleted)
        self.assertIn("second <script>x</script>", added)
        self.assertEqual([], page.cssselect("#restore"), "only with manage access")
        page = self.get(
            url, query_string={"compare": f"{version[0]}.{version[1]}"}, as_tree=True
        )
        self.assertEqual([], page.cssselect("#diff"))

        self.login_test3()
        self.assertEqual(1, len(self.get(url, as_tree=True).cssselect("#restore")))
        current = Document(d.id).get_version()
        page = self.get(f"/version/{d.id}/{current[0]}/{current[1]}", as_tree=True)
        self.assertEqual([], page.cssselect("#restore"), "already current")
        for wrong in (
            f"/version/{d.id}/999/0",
            f"{url}?compare=x",
            f"{url}?compare=9.9",
        ):
            self.get(wrong, expect_status=404)
        self.logout()
        self.get(url, expect_status=403)
        self.login_test3()
        self.test_user_3.remove_access(d.id, "manage")
        self.test_user_3.grant_access(d, AccessType.view)
        db.session.commit()
        self.get(url, expect_status=403)

    def test_restore(self):
        """Returning makes one change, keeps the authors and can be undone."""
        d = self.create_discussion()
        doc = Document(d.id)
        version, text, authors = (
            doc.get_version(),
            doc.export_markdown(),
            self.authors(d),
        )
        self.assertEqual({"testuser1"}, authors["first"])
        self.login_test3()
        # One paragraph is changed, one is deleted and one is new.
        self.replace_all(
            d,
            "\n\n".join(
                [text.split("\n\n#-")[0].replace("first", "changed"), "#-\nnew"]
            ),
        )
        spoiled = Document(d.id)
        spoiled_text, spoiled_authors = spoiled.export_markdown(), self.authors(d)
        self.assertNotEqual(text, spoiled_text)
        changes = len(spoiled.get_changelog(-1).entries)

        doc = self.restore(d, version, spoiled.get_version())
        self.assertEqual(text, doc.export_markdown())
        self.assertEqual(authors, self.authors(d))
        entries = doc.get_changelog(-1).entries
        self.assertEqual(changes + 1, len(entries))
        newest = self.get(f"/changelog/{d.id}/1")["versions"][0]
        self.assertEqual("Restored", newest["op"])
        self.assertEqual("testuser3", newest["group"])
        self.assertEqual({"ver": list(version)}, newest["op_params"])
        # The newest text of a paragraph is now the returned one.
        for p in doc.get_paragraphs():
            latest = DocParagraph.get_latest(doc, p.get_id())
            self.assertEqual(p.get_hash(), latest.get_hash())
        self.get(d.url, expect_contains="first")

        # Edits after the return count as usual.
        self.post_par(doc, "edited", doc.get_paragraphs()[0].get_id())
        self.assertEqual({"testuser1", "testuser3"}, self.authors(d)["edited"])

        doc = self.restore(d, spoiled.get_version(), Document(d.id).get_version())
        self.assertEqual(spoiled_text, doc.export_markdown())
        self.assertEqual(spoiled_authors, self.authors(d))

        # Returning to the same text does nothing.
        current = doc.get_version()
        self.assertEqual(
            current, self.restore(d, spoiled.get_version(), current).get_version()
        )

    def test_restore_is_refused(self):
        """Returning needs manage access and the version that the user has seen."""
        d = self.create_discussion()
        version = Document(d.id).get_version()
        self.new_par(d.document, "third")
        seen = Document(d.id).get_version()
        self.restore(d, version, seen, expect_status=403)
        self.new_par(d.document, "fourth")
        current = Document(d.id).get_version()
        self.login_test3()
        self.assertEqual(current, self.restore(d, version, seen).get_version())
        page = self.get(
            f"/version/{d.id}/{version[0]}/{version[1]}",
            query_string={"changed": "true"},
            as_tree=True,
        )
        self.assertEqual(1, len(page.cssselect("[role=alert]")))
        self.restore(d, (999, 0), current, expect_status=400)
        with self.temp_config({"WTF_CSRF_METHODS": ["POST"]}):
            self.restore(d, version, current, expect_status=400)
        self.assertEqual(current, Document(d.id).get_version())

    def test_text_not_saved(self):
        """It is not possible to return to a version whose text is not saved."""
        d = self.create_discussion()
        doc = Document(d.id)
        version, par = doc.get_version(), doc.get_paragraphs()[0]
        self.login_test3()
        self.post_par(doc, "changed", par.get_id())
        os.remove(par.get_path())
        page = self.get(f"/version/{d.id}/{version[0]}/{version[1]}", as_tree=True)
        self.assertEqual([], page.cssselect("#restore"))
        self.assertEqual(1, len(page.cssselect("[role=alert]")))
        current = Document(d.id).get_version()
        self.restore(d, version, current, expect_status=400)
        self.assertEqual(current, Document(d.id).get_version())

    def test_authors_with_returns(self):
        """The changes that a return undid do not make anyone an author."""

        def authors(*entries: tuple[str, str, int, dict | None]) -> list[int]:
            """
            Get the authors of the paragraph x.

            :param entries: The paragraph, operation, user and parameters of each
                change from the oldest to the newest. The versions are (1, 0), (2, 0)...
            :return: The users of the changes that count, the newest first.
            """
            log = Changelog()
            for i, (par, op, user, params) in reversed(list(enumerate(entries, 1))):
                log.append(ChangelogEntry(par, (i, 0), op, "2027-01-01", user, params))
            return [e.group_id for e in log.authoring_entries({"x"})]

        add = ("x", "Added", 1, {"hash": "a"})
        modify = ("x", "Modified", 2, {"old_hash": "a", "new_hash": "b"})
        delete = ("x", "Deleted", 2, {"hash": "a"})
        self.assertEqual(
            [1], authors(add, modify, ("", "Restored", 3, {"ver": [1, 0]}))
        )
        self.assertEqual(
            [1], authors(add, delete, ("", "Restored", 3, {"ver": [1, 0]}))
        )
        # The return is undone by returning to the version before it.
        self.assertEqual(
            [2, 1],
            authors(
                add,
                modify,
                ("", "Restored", 3, {"ver": [1, 0]}),
                ("", "Restored", 3, {"ver": [2, 0]}),
            ),
        )
        # The returned version did not have x, and it was pasted back later.
        self.assertEqual(
            [3, 1],
            authors(
                ("y", "Added", 1, {"hash": "a"}),
                add,
                ("", "Restored", 3, {"ver": [1, 0]}),
                ("x", "Added", 3, {"hash": "a"}),
            ),
        )

    def test_diff_lines(self):
        """The differences show the changed lines and some lines around them."""
        old = [str(i) for i in range(20)]
        new = ["new", *old[1:19], "end"]
        kinds = [line.kind for line in diff_lines("\n".join(old), "\n".join(new))]
        self.assertEqual(
            ["deleted", "added", *["same"] * 3, "gap", *["same"] * 3]
            + ["deleted", "added"],
            kinds,
        )
        self.assertEqual([], list(diff_lines("a\nb", "a\nb")))
