"""Server tests for showing authors for paragraphs."""
from unittest.mock import patch

from sqlalchemy import event

from timApp.auth.accesstype import AccessType
from timApp.document.document import Document
from timApp.tests.server.timroutetest import TimRouteTest, get_content
from timApp.timdb.sqa import db


class AuthorsTest(TimRouteTest):
    def test_authors(self):
        self.login_test1()
        d = self.create_doc()
        url = d.url
        self.test_user_2.grant_access(d, AccessType.edit)
        self.test_user_3.grant_access(d, AccessType.edit)
        db.session.commit()
        # db.session.expire_all()
        self.new_par(d.document, "par 1")
        self.new_par(d.document, "par 2")
        self.new_par(d.document, "par 3")
        d.document.set_settings({"show_authors": True})
        pars = d.document.get_paragraphs()
        username_selector = ".authorinfo .username"
        authors = get_content(self.get(url, as_tree=True), username_selector)
        self.assertEqual(
            authors, ["user 1 Test", "user 1 Test", "user 1 Test", "user 1 Test"]
        )
        self.post_par(d.document, "edit", pars[1].get_id())
        authors = get_content(self.get(url, as_tree=True), username_selector)
        self.assertEqual(
            authors,
            ["user 1 Test", "user 1 Test (2 edits)", "user 1 Test", "user 1 Test"],
        )
        self.login_test2()
        self.post_par(d.document, "edit2", pars[1].get_id())
        authors = get_content(self.get(url, as_tree=True), username_selector)
        self.assertEqual(
            authors,
            [
                "user 1 Test",
                "user 2 Test; user 1 Test (2 edits)",
                "user 1 Test",
                "user 1 Test",
            ],
        )
        self.post_par(d.document, "edit3", pars[1].get_id())
        self.post_par(d.document, "edit3", pars[3].get_id())
        authors = get_content(self.get(url, as_tree=True), username_selector)
        self.assertEqual(
            authors,
            [
                "user 1 Test",
                "user 2 Test (2 edits); user 1 Test (2 edits)",
                "user 1 Test",
                "user 2 Test; user 1 Test",
            ],
        )
        d.document.set_settings({})
        authors = get_content(self.get(url, as_tree=True), username_selector)
        self.assertEqual(authors, [])

    def test_pencil_only_with_shown_authors(self):
        """The setting parAuthorOnlyEdit needs the authors, but does not show them."""
        self.login_test1()
        d = self.create_doc(initial_par="par 1")
        for settings, pencils in (
            ({"parAuthorOnlyEdit": True}, 0),
            ({"parAuthorOnlyEdit": True, "show_authors": True}, 2),
        ):
            with self.subTest(settings=settings):
                d.document.set_settings(settings)
                page = self.get(d.url, as_tree=True)
                infos = page.cssselect(".authorinfo")
                self.assertEqual(
                    ["testuser1"] * 2, [i.get("data-usernames") for i in infos]
                )
                self.assertEqual(
                    pencils, len(page.cssselect(".authorinfo .glyphicon-pencil"))
                )

    def test_chat_links_only_for_those_who_can_use_them(self):
        """The links of a chat message are hidden if they would do nothing."""
        self.login_test1()
        d = self.create_doc(
            settings={"show_authors": True},
            initial_par='#- {forceclass="chat"}\n[Add]{.addAbove}\n\n#-\nnormal',
        )
        self.test_user_2.grant_access(d, AccessType.edit)
        self.test_user_3.grant_access(d, AccessType.edit)
        db.session.commit()
        self.login_test2()
        self.new_par(d.document, "#- {.chat}\nmessage\n[Edit]{.editChat}")

        def hidden() -> list[set[str]]:
            """
            Get the page as the current user.

            :return: The hiding classes of the blocks after the settings.
            """
            pars = self.get(d.url, as_tree=True).cssselect("#pars .par[t]")[1:]
            names = {"hideEditChat", "hideAddChat"}
            return [names & set(p.get("class").split()) for p in pars]

        self.assertEqual([set(), set(), set()], hidden())
        self.login_test3()
        self.assertEqual([set(), set(), {"hideEditChat"}], hidden())
        self.test_user_3.grant_access(d, AccessType.teacher)
        db.session.commit()
        self.assertEqual([set(), set(), set()], hidden())
        self.test_user_3.remove_access(d.id, "teacher")
        self.test_user_3.remove_access(d.id, "edit")
        self.test_user_3.grant_access(d, AccessType.view)
        db.session.commit()
        self.assertEqual(
            [{"hideAddChat"}, set(), {"hideEditChat", "hideAddChat"}], hidden()
        )

    def test_chat_links_follow_right_to_edit(self):
        """The edit links are shown to those whose edit the server accepts."""
        for setting, right, attrs, shown in (
            (None, None, "", False),
            (None, AccessType.teacher, "", True),
            (None, None, " edit=testuser3", True),
            (None, AccessType.teacher, " edit=manage", False),
            (True, None, "", False),
            (True, AccessType.teacher, "", False),
            ("teacher", AccessType.teacher, "", True),
            ("teacher", None, "", False),
            ("teacher, testuser3", None, "", True),
        ):
            with self.subTest(setting=setting, right=right, attrs=attrs):
                self.login_test1()
                settings = {"show_authors": True}
                if setting is not None:
                    settings["parAuthorOnlyEdit"] = setting
                d = self.create_doc(settings=settings)
                self.new_par(d.document, "#- {.chat%s}\nmessage" % attrs)
                self.test_user_3.grant_access(d, AccessType.edit)
                if right:
                    self.test_user_3.grant_access(d, right)
                db.session.commit()
                self.login_test3()
                (par,) = self.get(d.url, as_tree=True).cssselect("#pars .par.chat")
                self.assertEqual(shown, "hideEditChat" not in par.get("class").split())
                if setting is not None or attrs:
                    # The links promise what the server allows.
                    self.post_par(
                        d.document,
                        "#- {.chat%s}\nchanged" % attrs,
                        par.get("id"),
                        expect_status=200 if shown else 403,
                    )

    def test_chat_links_checked_once_for_page(self):
        """More messages do not add queries or reads of the changelog to a page."""

        def view_cost(messages: int) -> tuple[int, int]:
            """
            View a discussion whose setting parAuthorOnlyEdit lists a group.

            :param messages: The number of the messages.
            :return: The numbers of the queries and the reads of the changelog.
            """
            self.login_test1()
            d = self.create_doc(
                settings={
                    "show_authors": True,
                    "parAuthorOnlyEdit": "teacher, testuser2",
                },
                initial_par="\n\n".join(["#- {.chat}\nmessage"] * messages),
            )
            self.test_user_2.grant_access(d, AccessType.edit)
            self.test_user_3.grant_access(d, AccessType.edit)
            db.session.commit()
            for login, shown in ((self.login_test2, True), (self.login_test3, False)):
                login()
                pars = self.get(d.url, as_tree=True).cssselect("#pars .par.chat")
                self.assertEqual(
                    [shown] * messages,
                    ["hideEditChat" not in p.get("class").split() for p in pars],
                )
            queries = []

            def on_query(_conn, _cursor, statement, *_args) -> None:
                """
                Collect a query.

                :param statement: The SQL of the query.
                """
                queries.append(statement)

            event.listen(db.engine, "before_cursor_execute", on_query)
            try:
                with patch.object(
                    Document,
                    "get_changelog",
                    autospec=True,
                    side_effect=Document.get_changelog,
                ) as read:
                    self.get(d.url)
            finally:
                event.remove(db.engine, "before_cursor_execute", on_query)
            return len(queries), read.call_count

        few, many = view_cost(2), view_cost(12)
        self.assertEqual(few, many)
        self.assertEqual(1, many[1])
