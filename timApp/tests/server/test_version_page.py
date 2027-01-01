"""Server tests for the page of a document version and returning to a version."""

import json
import os
from time import perf_counter
from unittest.mock import patch

from timApp.auth.accesstype import AccessType
from timApp.document.changelog import Changelog
from timApp.document.changelogentry import ChangelogEntry
from timApp.document.docinfo import DocInfo
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import MAX_CHANGES_PER_SAVE, Document
from timApp.document.version import Version
from timApp.document.version_page import (
    ExcerptReader,
    ListedVersion,
    diff_lines,
    get_neighbours,
    get_restore_effects,
    get_undoing_return,
    get_version_text,
    group_by_save,
)
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.dbaccess import get_files_path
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

    def test_list_of_versions(self):
        """The list shows by save what was done to which paragraph."""
        d = self.create_discussion()
        first, second = Document(d.id).get_paragraphs()
        version = Document(d.id).get_version()
        self.post_par(d.document, "a  long\ntext " + "x" * 50, second.get_id())
        self.login_test3()
        settings = '``` {settings=""}\nshow_authors: true\n```'
        self.replace_all(d, settings)
        added = Document(d.id).get_paragraphs()[0]
        current = Document(d.id).get_version()

        def read_saves() -> list[tuple[str, list[str]]]:
            """
            Read the list from the page.

            :return: The user and the changes of each save.
            """
            page = self.get(f"/version/{d.id}/{version[0]}/{version[1]}", as_tree=True)
            return [
                (g.get("label").split(", ")[1], [o.text_content() for o in g])
                for g in page.cssselect("select[name=compare] optgroup")
            ]

        saves = read_saves()
        user, versions = saves[0]
        self.assertEqual("testuser3", user)
        self.assertEqual(
            [
                f"(current) Added {added.get_id()}: (settings) show_authors: true",
                f"Deleted {second.get_id()}: a long text " + "x" * 28 + "…",
                f"Deleted {first.get_id()}: first",
            ],
            [v.partition(" ")[2] for v in versions],
        )
        user, versions = saves[1]
        self.assertEqual("testuser2", user)
        self.assertEqual(
            [
                f"Modified {second.get_id()}: a long text " + "x" * 28 + "…",
                f"Added {second.get_id()}: second <script>x</script>",
            ],
            [v.partition(" ")[2] for v in versions],
        )
        # After returning only the changes up to the returned version are left.
        self.restore(d, version, current)
        saves = read_saves()
        self.assertEqual(
            [f"(current) Returned to version {version[0]}.{version[1]}"],
            [v.partition(" ")[2] for v in saves[0][1]],
        )
        self.assertEqual(
            [f"Added {second.get_id()}: second <script>x</script>"],
            [v.partition(" ")[2] for v in saves[1][1]],
        )
        self.assertEqual("testuser1", saves[2][0])

    def test_group_by_save(self):
        """A save ends when the user changes or there is a pause."""
        changes = [(1, "10:00:09"), (1, "10:00:07"), (1, "10:00:01"), (2, "10:00:00")]
        versions = [
            ListedVersion(
                ChangelogEntry("x", (1, 0), "Deleted", f"2027-01-01 {t}", user, None)
            )
            for user, t in changes
        ]
        self.assertEqual([2, 1, 1], [len(save) for save in group_by_save(versions)])

    def test_excerpt_for_old_change(self):
        """An old change without a hash shows the newest text of the paragraph."""
        d = self.create_discussion()
        doc = Document(d.id)
        par = doc.get_paragraphs()[0]
        reader = ExcerptReader(doc)

        def read(par_id: str, op: str, params: dict | None) -> str:
            """
            Read the beginning of the paragraph of a change.

            :param par_id: The id of the paragraph.
            :param op: The operation.
            :param params: The parameters of the operation.
            :return: The beginning.
            """
            entry = ChangelogEntry(par_id, (1, 0), op, "2027-01-01", 1, params)
            return reader.read(entry)

        self.assertEqual("first", read(par.get_id(), "Deleted", None))
        self.assertEqual("first", read(par.get_id(), "Added", {"hash": "gone"}))
        self.assertEqual("", read("missing", "Added", None))

    def test_diff_words(self):
        """The changed words of an edited line are marked."""
        old = "same\nI measure it twice.\nquite other"
        new = "same\nnew line\nI measure the qubit twice."
        lines = list(diff_lines(old, new))
        self.assertEqual(
            [
                ("same", 1, 1, ["same"]),
                ("added", None, 2, ["new line"]),
                ("deleted", 2, None, ["I measure ", "[it]", " twice."]),
                ("added", None, 3, ["I measure ", "[the qubit]", " twice."]),
                ("deleted", 3, None, ["quite other"]),
            ],
            [
                (
                    line.kind,
                    line.old_number,
                    line.new_number,
                    [f"[{p.text}]" if p.changed else p.text for p in line.parts],
                )
                for line in lines
            ],
        )

    def test_diff_of_replaced_document(self):
        """Comparing the words of long texts is limited, but no line is left out."""
        old = [f"old {i} " + "word " * 50 for i in range(2000)]
        new = [f"new {i} " + "other " * 50 for i in range(2000)]
        start = perf_counter()
        lines = list(diff_lines("\n".join(old), "\n".join(new)))
        list(diff_lines("\n".join(old), "\n".join(reversed(old))))
        list(diff_lines(" ".join(old), " ".join(new)))
        self.assertLess(perf_counter() - start, 10)  # usually 1-2 s
        self.assertEqual(old, [x.text for x in lines if x.kind == "deleted"])
        self.assertEqual(new, [x.text for x in lines if x.kind == "added"])

    def test_whole_text_in_differences(self):
        """The whole text can be shown with the differences."""
        self.login_test1()
        d = self.create_doc(
            initial_par="\n\n".join(f"#-\nthis is the paragraph {i}" for i in range(9))
        )
        version = Document(d.id).get_version()
        text = Document(d.id).export_markdown()
        last = Document(d.id).get_paragraphs()[-1]
        self.post_par(d.document, "this is the paragraph <b>x</b>", last.get_id())
        url = f"/version/{d.id}/{version[0]}/{version[1]}"
        page = self.get(url, as_tree=True)
        self.assertNotIn("paragraph 0", page.cssselect("#diff")[0].text_content())
        page = self.get(url, query_string={"whole": "true"}, as_tree=True)
        shown = [e.text_content() for e in page.cssselect("#diff > :not(del)")]
        self.assertEqual(text.splitlines(), shown)
        self.assertEqual(
            ["<b>x</b>"], [e.text_content() for e in page.cssselect("#diff del b")]
        )
        self.assertEqual("checked", page.cssselect("[name=whole]")[0].get("checked"))
        self.assertIn("whole=true", page.cssselect("[rel=prev]")[0].get("href"))
        # The same version has no differences, but the text can be shown.
        same = {"whole": "true", "compare": f"{version[0]}.{version[1]}"}
        page = self.get(url, query_string=same, as_tree=True)
        shown = [e.text_content() for e in page.cssselect("#diff > .same")]
        self.assertEqual(text.splitlines(), shown)

    def test_pick_versions(self):
        """Both the shown and the compared version can be picked from a list."""
        d = self.create_discussion()
        doc = Document(d.id)
        newest, older = [e.version for e in doc.get_changelog(-1).entries[:2]]
        names = [f"{v[0]}.{v[1]}" for v in (newest, older)]

        def picked(url: str, **params) -> list[str]:
            """
            Get the page and check that both lists have the same versions.

            :param url: The address of the page.
            :param params: The parameters of the address.
            :return: The picked versions of the lists.
            """
            page = self.get(url, query_string=params or None, as_tree=True)
            lists = [
                [o.get("value") for o in page.cssselect(f"select[name={name}] option")]
                for name in ("version", "compare")
            ]
            self.assertEqual(lists[0], lists[1])
            self.assertEqual(
                [f"/version/{d.id}"], [f.get("action") for f in page.cssselect("#pick")]
            )
            return [
                page.cssselect(f"select[name={name}] option[selected]")[0].get("value")
                for name in ("version", "compare")
            ]

        url = f"/version/{d.id}"
        self.assertEqual([names[0], names[0]], picked(url))
        self.assertEqual([names[1], names[0]], picked(url, version=names[1]))
        self.assertEqual(
            [names[0], names[1]], picked(url, version=names[0], compare=names[1])
        )
        self.assertEqual([names[1], names[0]], picked(f"{url}/{older[0]}/{older[1]}"))
        page = self.get(
            url, query_string={"version": names[0], "compare": names[1]}, as_tree=True
        )
        self.assertIn(
            f"compare={names[1]}", page.cssselect("[rel=prev]")[0].get("href")
        )
        # The links below the list change only the compared version. The oldest
        # one has only the next version and the newest only the previous one.
        (link,) = page.cssselect("#compared a")
        self.assertEqual([names[0], names[0]], picked(link.get("href")))
        page = self.get(f"{url}/{older[0]}/{older[1]}", as_tree=True)
        (link,) = page.cssselect("#compared a")
        self.assertEqual([names[1], names[1]], picked(link.get("href")))
        self.get(url, query_string={"version": "x"}, expect_status=404)
        # A version that is not in the changelog is shown as the picked one.
        log = doc.getlogfilename()
        lines = log.read_text().splitlines(keepends=True)
        log.write_text("".join(lines[:1] + lines[2:]))
        page = self.get(url, query_string={"version": names[1]}, as_tree=True)
        option = page.cssselect("select[name=version] option[selected]")
        self.assertEqual([names[1]], [o.text_content() for o in option])
        self.login_test3()
        self.test_user_3.remove_access(d.id, "manage")
        self.test_user_3.grant_access(d, AccessType.view)
        db.session.commit()
        self.get(url, expect_status=403)

    def test_confirmation(self):
        """The confirmation tells what returning would do to the current version."""
        d = self.create_discussion()
        doc = Document(d.id)
        version, text = doc.get_version(), doc.export_markdown()
        first, second = doc.get_paragraphs()
        self.login_test3()
        self.post_par(doc, "changed", first.get_id())
        self.delete_par(d, second.get_id())
        self.new_par(d.document, "new 1")
        self.new_par(d.document, "new 2")
        entries = Document(d.id).get_changelog(-1).entries
        effects = get_restore_effects(Document(d.id), version, entries)
        self.assertEqual(
            (1, 2, 1, 4),
            (effects.added, effects.deleted, effects.changed, effects.later_changes),
        )
        # The effects are for the current version also when another one is compared.
        page = self.get(
            f"/version/{d.id}/{version[0]}/{version[1]}",
            query_string={"compare": f"{version[0]}.{version[1]}"},
            as_tree=True,
        )
        shown = " ".join(page.cssselect("#confirm")[0].text_content().split())
        current = Document(d.id).get_version()
        for part in (
            f"Return to version {version[0]}.{version[1]}?",
            f", testuser2Added {second.get_id()}: second",
            f"In the current version {current[0]}.{current[1]}:",
            "come back: 1 blocks that disappear: 2 blocks whose text changes: 1",
            ": 4 (testuser3)",
        ):
            self.assertIn(part, shown)
        self.assertEqual(text, self.restore(d, version, current).export_markdown())

    def test_change_while_page_is_open(self):
        """The user is told of new changes also when another version is picked."""
        d = self.create_discussion()
        newest, older = [e.version for e in Document(d.id).get_changelog(-1).entries][
            :2
        ]
        self.login_test3()
        url = f"/version/{d.id}"
        page = self.get(f"{url}/{newest[0]}/{newest[1]}", as_tree=True)
        self.assertEqual([], page.cssselect("[role=alert]"))
        # The fields that the browser sends when the older version is picked.
        fields = {
            "version": f"{older[0]}.{older[1]}",
            "compare": f"{newest[0]}.{newest[1]}",
            "seen": page.cssselect("#pick [name=seen]")[0].get("value"),
        }
        previous = page.cssselect("[rel=prev]")[0].get("href")
        page = self.get(url, query_string=fields, as_tree=True)
        self.assertEqual([], page.cssselect("[role=alert]"))

        self.login_test2()
        self.new_par(d.document, "a new message")
        current = Document(d.id).get_version()
        self.login_test3()
        for page in (
            self.get(url, query_string=fields, as_tree=True),
            self.get(previous, as_tree=True),
        ):
            (alert,) = page.cssselect("[role=alert]")
            self.assertIn("testuser2: Added", alert.text_content())
            self.assertIn("a new message", alert.text_content())
            # The new current version is compared instead of the one that was current.
            deleted = [e.text_content() for e in page.cssselect("#diff del")]
            self.assertIn("a new message", deleted)
            # After this the user has seen it.
            seen = page.cssselect("#pick [name=seen]")[0].get("value")
            self.assertEqual(f"{current[0]}.{current[1]}", seen)

        # Also a refused return tells what was changed.
        self.post(
            f"{url}/{older[0]}/{older[1]}/restore",
            data={"current": fields["seen"]},
            expect_status=302,
        )
        self.assertEqual(current, Document(d.id).get_version())
        page = self.get(
            f"{url}/{older[0]}/{older[1]}",
            query_string={"changed": "true", "seen": fields["seen"]},
            as_tree=True,
        )
        (alert,) = page.cssselect("[role=alert]")
        self.assertIn("nothing was returned", alert.text_content())
        self.assertIn("a new message", alert.text_content())

    def write_changelog(self, d: DocInfo, changes: list[tuple]) -> None:
        """
        Replace the changelog of a document.

        :param d: The document.
        :param changes: The major version, the operation, the minute of the change and
            the version that was returned, if any, from the newest to the oldest.
        """
        doc = Document(d.id)
        par_id = doc.get_paragraphs()[0].get_id()
        group_id = self.test_user_1.get_personal_group().id
        lines = [
            json.dumps(
                {
                    "par_id": par_id,
                    "ver": [major, 0],
                    "op": op,
                    "time": f"2027-01-01 10:{minute:02}:00",
                    "group_id": group_id,
                    "op_params": {"ver": [returned, 0]} if returned else None,
                }
            )
            for major, op, minute, returned in changes
        ]
        doc.getlogfilename().write_text("\n".join(lines) + "\n")

    def test_undone_changes(self):
        """The undone changes are marked and do not use up the length of the history."""
        d = self.create_discussion()
        self.login_test1()
        # The version 90 returns to 2, and 50 was a return that was undone by it.
        undone = [(v, "Deleted", 30, None) for v in range(89, 50, -1)]
        undone += [(50, "Restored", 20, 40)]
        undone += [(v, "Added", 10, None) for v in range(49, 2, -1)]
        kept = [(2, "Added", 5, None), (1, "Added", 1, None)]
        self.write_changelog(
            d, [(91, "Added", 50, None), (90, "Restored", 40, 2)] + undone + kept
        )

        def read(length: int | str) -> tuple[list[dict], bool]:
            """
            Read the history as the manage page does.

            :param length: The number of saves or "complete".
            :return: The changes and whether there are older ones.
            """
            r = self.get(f"/changelog/{d.id}/{length}")
            return r["versions"], r["has_more"]

        versions, has_more = read(3)
        self.assertTrue(has_more)
        self.assertEqual(
            [91, 90, 2], [v["ver"][0] for v in versions if not v["undone"]]
        )
        self.assertEqual(
            [c[0] for c in undone], [v["ver"][0] for v in versions if v["undone"]]
        )
        # Each save begins with a change that does not belong to the previous one.
        self.assertEqual(
            [91, 90, 89, 50, 49, 2],
            [v["ver"][0] for v in versions if not v["same_save"]],
        )
        for length in (4, "complete"):
            versions, has_more = read(length)
            self.assertFalse(has_more)
            self.assertEqual(len(undone) + 4, len(versions))

        # The lists of the version page do not have the undone ones either.
        entries = Document(d.id).get_changelog(-1).entries
        self.assertEqual(((90, 0), None), get_neighbours(entries, (91, 0)))
        self.assertEqual(((2, 0), (91, 0)), get_neighbours(entries, (90, 0)))
        self.assertEqual(((1, 0), (90, 0)), get_neighbours(entries, (2, 0)))
        self.assertEqual(((59, 0), (61, 0)), get_neighbours(entries, (60, 0)))
        self.assertEqual((None, None), get_neighbours(entries, (99, 0)))

    def test_undone_right_after_returned(self):
        """The returned version is a row of its own also if it was changed at once."""
        d = self.create_discussion()
        self.login_test1()
        changes = [(4, "Restored", 1, 2), (3, "Deleted", 1, None)]
        self.write_changelog(
            d, changes + [(2, "Added", 1, None), (1, "Added", 1, None)]
        )
        versions = self.get(f"/changelog/{d.id}/100")["versions"]
        self.assertEqual(
            [(4, False, False), (3, True, False), (2, False, False), (1, False, True)],
            [(v["ver"][0], v["undone"], v["same_save"]) for v in versions],
        )

    def test_lists_without_undone(self):
        """The lists of the page leave out the undone versions but not a picked one."""
        d = self.create_discussion()
        version = Document(d.id).get_version()
        self.login_test3()
        self.new_par(d.document, "new")
        undone = Document(d.id).get_version()
        self.restore(d, version, undone)
        current = Document(d.id).get_version()
        for shown, is_listed in ((current, False), (undone, True)):
            page = self.get(f"/version/{d.id}/{shown[0]}/{shown[1]}", as_tree=True)
            options = [
                o.get("value") for o in page.cssselect("select[name=version] option")
            ]
            self.assertEqual(is_listed, f"{undone[0]}.{undone[1]}" in options)
            self.assertIn(f"{version[0]}.{version[1]}", options)

    def test_history_of_big_saves(self):
        """A big save is one row, and there is a limit for reading many of them."""
        d = self.create_discussion()
        self.login_test1()
        changes = [(v, "Deleted", 30, None) for v in range(300, 180, -1)]
        self.write_changelog(d, changes + [(1, "Added", 1, None)])
        versions = self.get(f"/changelog/{d.id}/100")["versions"]
        self.assertEqual(121, len(versions))
        r = self.get(f"/changelog/{d.id}/2")
        self.assertEqual(2 * MAX_CHANGES_PER_SAVE, len(r["versions"]))
        self.assertTrue(r["has_more"])

    def search(self, d: DocInfo, text: str, content: bool = False) -> dict:
        """
        Search the history of a document.

        :param d: The document.
        :param text: The text to search.
        :param content: Whether to search the contents too.
        :return: What was found.
        """
        return self.json_post(
            f"/changelog/{d.id}/search", {"text": text, "content": content}
        )

    def test_search_changes(self):
        """The changes are found by paragraph, user, event and version."""
        d = self.create_discussion()
        doc = Document(d.id)
        version = doc.get_version()
        first, second = [p.get_id() for p in doc.get_paragraphs()]
        self.login_test3()
        self.replace_all(d, "other")
        current = Document(d.id).get_version()
        self.restore(d, version, current)
        name = f"{version[0]}.{version[1]}"
        for text, expected in (
            (first, [("Restored", False), ("Deleted", True), ("Added", False)]),
            (
                f" {second.lower()} ",
                [("Restored", False), ("Deleted", True), ("Added", False)],
            ),
            ("testuser2", [("Added", False)]),
            ("RESTORED", [("Restored", False)]),
            (name, [("Restored", False), ("Added", False)]),
            ("no such", []),
            ("  ", []),
        ):
            with self.subTest(text=text):
                r = self.search(d, text)
                self.assertEqual(
                    expected,
                    [(c["change"]["op"], c["change"]["undone"]) for c in r["changes"]],
                )
                self.assertEqual([], r["texts"])
                self.assertFalse(r["has_more"])

    def test_search_previous_version(self):
        """A found change has the version before it for showing the differences."""
        d = self.create_discussion()
        entries = Document(d.id).get_changelog(-1).entries
        versions = [list(e.version) for e in entries]
        for version, previous in zip(versions, [*versions[1:], None]):
            (found,) = self.search(d, f"{version[0]}.{version[1]}")["changes"]
            self.assertEqual(previous, found["previous"])

    def test_search_returned_paragraph(self):
        """Searching a paragraph finds the returns that changed it."""
        d = self.create_discussion()
        first, second = [p.get_id() for p in Document(d.id).get_paragraphs()]
        original = Document(d.id).get_version()
        self.login_test3()
        self.post_par(d.document, "changed", first)
        changed = Document(d.id).get_version()
        self.new_par(d.document, "new")
        new = Document(d.id).get_paragraphs()[-1].get_id()
        latest = Document(d.id).get_version()
        returns = []
        for version in (original, latest):
            self.restore(d, version, Document(d.id).get_version())
            returns.append(list(Document(d.id).get_version()))

        def find_returns(par_id: str) -> list[tuple]:
            """
            Search a paragraph.

            :param par_id: The id of the paragraph.
            :return: The versions of the found returns and what they did to it.
            """
            return [
                (c["change"]["ver"], [(p["par_id"], p["op"]) for p in c["paragraphs"]])
                for c in self.search(d, par_id)["changes"]
                if c["change"]["op"] == "Restored"
            ]

        self.assertEqual(
            [(v, [(first, "Modified")]) for v in returns[::-1]], find_returns(first)
        )
        self.assertEqual([], find_returns(second))
        self.assertEqual(
            [(returns[1], [(new, "Added")]), (returns[0], [(new, "Deleted")])],
            find_returns(new),
        )

        # The page of an undone version tells what undid it.
        entries = Document(d.id).get_changelog(-1).entries
        self.assertIsNone(get_undoing_return(entries, changed))
        undone = (returns[0][0], returns[0][1])
        undoing = get_undoing_return(entries, undone)
        self.assertEqual(returns[1], list(undoing.version) if undoing else None)
        page = self.get(f"/version/{d.id}/{undone[0]}/{undone[1]}", as_tree=True)
        text = " ".join(page.cssselect("#undone")[0].text_content().split())
        self.assertIn(
            f"returning to version {latest[0]}.{latest[1]}: "
            f"{returns[1][0]}.{returns[1][1]},",
            text,
        )
        self.assertIn("testuser3", text)
        page = self.get(f"/version/{d.id}/{changed[0]}/{changed[1]}", as_tree=True)
        self.assertEqual([], page.cssselect("#undone"))

    def test_search_contents(self):
        """A removed text is found with the last version that had it."""
        d = self.create_discussion()
        doc = Document(d.id)
        first, second = doc.get_paragraphs()
        secret = "x" * 60 + " Kallen\npuhelin: 040 " + "y" * 60
        self.post_par(d.document, secret, first.get_id())
        added = Document(d.id).get_version()
        self.post_par(d.document, secret + " more", first.get_id())
        self.post_par(d.document, "between", second.get_id())
        last = Document(d.id).get_version()
        self.post_par(d.document, "nothing", first.get_id())
        removed = Document(d.id).get_version()
        self.new_par(d.document, "later")

        def find(text: str) -> list[tuple]:
            """
            Search the contents.

            :param text: The text to search.
            :return: The paragraph, the versions where it was added, removed and was
                the last time.
            """
            return [
                (
                    t["par_id"],
                    tuple(t["added"]["ver"]),
                    t["removed"] and tuple(t["removed"]["ver"]),
                    tuple(t["last_version"]),
                )
                for t in self.search(d, text, content=True)["texts"]
            ]

        self.assertEqual([(first.get_id(), added, removed, last)], find("PUHELIN:"))
        (found,) = self.search(d, "puhelin:", content=True)["texts"]
        self.assertTrue(found["excerpt"].startswith("…xxx"))
        self.assertIn("Kallen puhelin: 040 yyy", found["excerpt"])
        self.assertTrue(found["excerpt"].endswith("y…"))
        text, _ = get_version_text(Document(d.id), found["last_version"])
        self.assertIn("puhelin:", text)
        self.assertEqual([], self.search(d, "puhelin:")["texts"])

        # A return brings the text back, and deleting the paragraph removes it.
        self.login_test3()
        self.restore(d, last, Document(d.id).get_version())
        returned = Document(d.id).get_version()
        self.assertEqual([(first.get_id(), returned, None, returned)], find("puhelin:"))
        self.delete_par(d, first.get_id())
        deleted = Document(d.id).get_version()
        self.assertEqual(
            [(first.get_id(), returned, deleted, returned)], find("puhelin:")
        )

    def test_search_files(self):
        """Only administrators get the files whose text matches."""
        d = self.create_discussion()
        par = Document(d.id).get_paragraphs()[0]
        self.post_par(d.document, "Kallen puhelin", par.get_id())
        with_text = Document(d.id).get_paragraphs()[0]
        self.post_par(d.document, "removed", par.get_id())
        # There may be also copies that no version uses.
        path = with_text.get_path()
        with open(path, encoding="utf-8") as f, open(
            f"{path}.bak", "w", encoding="utf-8"
        ) as copy:
            copy.write(f.read())
        self.assertEqual([], self.search(d, "puhelin", content=True)["files"])

        self.make_admin(self.test_user_1)
        self.login_test1()
        name = f"pars/{d.id}/{par.get_id()}/{with_text.get_hash()}"
        r = self.search(d, "puhelin", content=True)
        self.assertEqual([name, f"{name}.bak"], r["files"])
        self.assertEqual([par.get_id()], [t["par_id"] for t in r["texts"]])
        for file in r["files"]:
            self.assertTrue((get_files_path() / file).is_file())
        self.assertEqual([], self.search(d, "puhelin")["files"])

    def test_search_rights(self):
        """The history can be searched only by those who can see it."""
        d = self.create_discussion()
        self.login_test3()
        self.test_user_3.remove_access(d.id, "manage")
        self.test_user_3.grant_access(d, AccessType.view)
        db.session.commit()
        self.json_post(
            f"/changelog/{d.id}/search",
            {"text": "first", "content": True},
            expect_status=403,
        )

    def test_search_options(self):
        """A regular expression can be searched, and the case may matter."""
        d = self.create_discussion()
        self.new_par(d.document, "Kallen puhelin: 040 123")
        found = ["Kallen puhelin: 040 123"]
        for text, options, expected in (
            (r"kallen.*\d{3}$", {"regexp": True}, found),
            (r"kallen.*\d{3}$", {"regexp": True, "ignore_case": False}, []),
            (r"Kallen.*\d{3}$", {"regexp": True, "ignore_case": False}, found),
            (r"kallen.*\d{3}$", {}, []),
            ("kallen", {"ignore_case": False}, []),
            ("Kallen", {"ignore_case": False}, found),
            # The expression can match nothing in the beginning.
            (r"(040)*", {"regexp": True}, found),
        ):
            with self.subTest(text=text, **options):
                r = self.json_post(
                    f"/changelog/{d.id}/search",
                    {"text": text, "content": True, **options},
                )
                self.assertEqual(expected, [t["excerpt"] for t in r["texts"]])

        version = Document(d.id).get_version()
        r = self.json_post(
            f"/changelog/{d.id}/search",
            {"text": rf"{version[0]}\.\d+", "regexp": True},
        )
        self.assertEqual([list(version)], [c["change"]["ver"] for c in r["changes"]])

    def test_search_bad_regexp(self):
        """An invalid or too slow regular expression gives an error."""
        d = self.create_discussion()
        self.new_par(d.document, "a" * 50 + "b")
        with patch("timApp.document.history_search.REGEXP_SECONDS", 1):
            for text, error in (("(", "Invalid regular"), ("(a+)+$", "too slow")):
                r = self.json_post(
                    f"/changelog/{d.id}/search",
                    {"text": text, "content": True, "regexp": True},
                    expect_status=400,
                )
                self.assertIn(error, r["error"])

    def test_version_by_path(self):
        """The page can be opened also with the path of the document."""
        d = self.create_discussion()
        version, older = [e.version for e in Document(d.id).get_changelog(-1).entries]
        for query, expected in (("", version), ("?version={}.{}", older)):
            page = self.get(f"/version/{d.path}{query.format(*older)}", as_tree=True)
            (picked,) = page.cssselect("select[name=version] option[selected]")
            self.assertEqual(f"{expected[0]}.{expected[1]}", picked.get("value"))
        self.get(f"/version/{d.path}-no", expect_status=404)
        self.login_test3()
        self.test_user_3.remove_access(d.id, "manage")
        db.session.commit()
        self.get(f"/version/{d.path}", expect_status=403)

    def test_change_with_same_text(self):
        """A change that did not change the text says so."""
        d = self.create_discussion()
        doc = Document(d.id)
        par = doc.get_paragraphs()[0]
        major, minor = doc.get_version()
        log = doc.getlogfilename()
        entry = json.loads(log.read_text().splitlines()[0])
        entry |= {
            "par_id": par.get_id(),
            "ver": [major, minor + 1],
            "op": "Modified",
            "op_params": {"old_hash": par.get_hash(), "new_hash": par.get_hash()},
        }
        log.write_text(json.dumps(entry) + "\n" + log.read_text())
        path = doc.get_version_path((major, minor))
        path.with_name(str(minor + 1)).write_text(path.read_text())
        url = f"/version/{d.id}/{major}/{minor + 1}?compare={major}.{minor}"
        text = self.get(url, as_tree=True).text_content()
        self.assertIn(f"Modified (same text) {par.get_id()}", text)
        self.assertIn("only updated the stored data", text)
        text = self.get(f"/version/{d.id}/{major}/{minor}", as_tree=True).text_content()
        self.assertNotIn("only updated the stored data", text)

    def test_block_text(self):
        """The text of a block can be read from each version that has it."""
        d = self.create_discussion()
        par_id = Document(d.id).get_paragraphs()[0].get_id()
        old = Document(d.id).get_version()
        self.post_par(d.document, '#- {.chat x="1"}\nchanged', par_id)
        new = Document(d.id).get_version()
        self.login_test3()
        self.delete_par(d, par_id)
        deleted = Document(d.id).get_version()

        def read(version: tuple[int, int], **kwargs) -> dict:
            """
            Read the text of the block.

            :param version: The version.
            :param kwargs: The other parameters of the request.
            :return: The response.
            """
            url = f"/changelog/{d.id}/block/{par_id}/{version[0]}/{version[1]}"
            return self.get(url, **kwargs)

        self.assertEqual(f'#- {{id="{par_id}"}}\nfirst', read(old)["text"].strip())
        text = read(new)["text"]
        self.assertIn("changed", text)
        for attribute in (".chat", 'x="1"', f'id="{par_id}"'):
            self.assertIn(attribute, text)
        read(deleted, expect_status=404)
        read((99, 0), expect_status=404)
        self.test_user_3.remove_access(d.id, "manage")
        self.test_user_3.grant_access(d, AccessType.view)
        db.session.commit()
        read(new, expect_status=403)

    def test_states_from_changelog(self):
        """The places of a text are the same without the hashes in the changelog."""
        d = self.create_discussion()
        doc = Document(d.id)
        first, second = [p.get_id() for p in doc.get_paragraphs()]
        original = doc.get_version()
        self.login_test3()
        self.post_par(d.document, "secret one", first)
        secret = Document(d.id).get_version()
        self.post_par(d.document, "other", first)
        self.new_par(d.document, "secret two")
        self.delete_par(d, second)
        self.restore(d, secret, Document(d.id).get_version())
        self.new_par(d.document, "secret three")
        self.restore(d, original, Document(d.id).get_version())
        self.new_par(d.document, "secret four")

        def find() -> list[tuple]:
            """
            Search the contents.

            :return: The places of the found paragraphs.
            """
            return [
                (t["par_id"], t["added"]["ver"], t["removed"] and t["removed"]["ver"])
                + (t["last_version"],)
                for text in ("secret", "first", "second", "other")
                for t in self.search(d, text, content=True)["texts"]
            ]

        found = find()
        self.assertEqual(7, len(found))
        with patch(
            "timApp.document.history_search.get_known_state",
            return_value=(False, None),
        ):
            self.assertEqual(found, find())
        log = Document(d.id).getlogfilename()
        entries = [json.loads(line) for line in log.read_text().splitlines()]
        for e in entries:
            if e["op"] in ("Added", "Inserted", "Deleted") and e["op_params"]:
                e["op_params"].pop("hash", None)
        log.write_text("".join(json.dumps(e) + "\n" for e in entries))
        self.assertEqual(found, find())
