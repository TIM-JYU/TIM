"""Server tests for the setting edit_buttons."""

from datetime import timedelta
from unittest.mock import patch

from timApp.auth.accesstype import AccessType
from timApp.document.docinfo import DocInfo
from timApp.document.document import Document
from timApp.document.editing.block_buttons import DEFAULT_REMOVE_MINUTES
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.util.utils import get_current_time


class BlockButtonsTest(TimRouteTest):
    def create_chat(self, settings: dict | None = None) -> DocInfo:
        """
        Create a document where the users 2 and 3 can write, and log in the user 2.

        :param settings: The settings of the document.
        :return: The document.
        """
        self.login_test1()
        d = self.create_doc(settings=settings or {"show_authors": True})
        self.test_user_2.grant_access(d, AccessType.edit)
        self.test_user_3.grant_access(d, AccessType.edit)
        db.session.commit()
        self.login_test2()
        return d

    def add(self, d: DocInfo, classes: str, next_id: str | None = None) -> str:
        """
        Write a message as the current user.

        :param d: The document.
        :param classes: The classes of the message.
        :param next_id: The id of the block after the message, if not the last one.
        :return: The id of the message.
        """
        before = set(self.par_ids(d))
        self.new_par(d.document, f"#- {{{classes}}}\nmessage", next_id)
        (par_id,) = set(self.par_ids(d)) - before
        return par_id

    @staticmethod
    def par_ids(d: DocInfo) -> list[str]:
        """
        Get the blocks of a document.

        :param d: The document.
        :return: The ids of the blocks.
        """
        return [p.get_id() for p in Document(d.id).get_paragraphs()]

    def is_removed(self, d: DocInfo, par_id: str) -> bool:
        """
        Delete a message as the delete link does first.

        :param d: The document.
        :param par_id: The id of the message.
        :return: Whether the message was removed.
        """
        r = self.json_post(
            f"/deleteParagraph/{d.id}", {"par": par_id, "only_new_message": True}
        )
        removed = par_id not in self.par_ids(d)
        self.assertEqual(not removed, bool(r.get("kept")))
        return removed

    def test_new_message_is_removed(self):
        """An own message that was just sent is removed, also when corrected."""
        d = self.create_chat()
        par_id = self.add(d, ".chat")
        self.post_par(d.document, "#- {.chat}\ncorrected", par_id)
        self.add(d, ".chat")
        self.assertTrue(self.is_removed(d, par_id))

    def test_time_to_remove(self):
        """An older message is kept, so that it gets a mark."""
        for setting, minutes, removed in (
            (None, DEFAULT_REMOVE_MINUTES - 1, True),
            (None, DEFAULT_REMOVE_MINUTES + 1, False),
            ("wrong", DEFAULT_REMOVE_MINUTES + 1, False),
            (60, 59, True),
            (60, 61, False),
            (0, 0, False),
            (-1, 100000, True),
        ):
            with self.subTest(setting=setting, minutes=minutes):
                button = {"text": "Delete", "action": "delete"}
                if setting is not None:
                    button["remove_minutes"] = setting
                d = self.create_chat({"edit_buttons": {"chat": [button]}})
                par_id = self.add(d, ".chat")
                with patch(
                    "timApp.document.editing.block_buttons.get_current_time",
                    return_value=get_current_time() + timedelta(minutes=minutes),
                ):
                    self.assertEqual(removed, self.is_removed(d, par_id))

    def test_message_with_replies_is_kept_without_time_limit(self):
        """A reply prevents removing also when the time is not limited."""
        button = {"text": "Delete", "action": "delete", "remove_minutes": -1}
        d = self.create_chat({"edit_buttons": {"chat": [button]}})
        par_id = self.add(d, ".chat")
        self.add(d, ".chatReply1 .chatReply .chat")
        self.assertFalse(self.is_removed(d, par_id))

    def test_message_of_other_is_kept(self):
        """A message of another user is kept, also if the user has edited it."""
        d = self.create_chat()
        par_id = self.add(d, ".chat")
        self.login_test3()
        self.assertFalse(self.is_removed(d, par_id))
        self.post_par(d.document, "#- {.chat}\nedited", par_id)
        self.assertFalse(self.is_removed(d, par_id))
        self.login_test2()
        self.assertFalse(self.is_removed(d, par_id))

    def test_message_with_replies_is_kept(self):
        """A message with a reply is kept, but its last reply can be removed."""
        for level_class in (None, "answer"):
            with self.subTest(level_class=level_class):
                button = {"text": "Reply", "action": "add_below"}
                if level_class:
                    button["level_class"] = level_class
                name = level_class or "chatReply"
                d = self.create_chat({"edit_buttons": {"chat": [button]}})
                first = self.add(d, ".chat")
                reply = self.add(d, f".{name}1 .{name} .chat")
                nested = self.add(d, f".{name}2 .{name} .chat")
                self.add(d, f".{name}1 .{name} .chat")
                self.assertFalse(self.is_removed(d, first))
                self.assertFalse(self.is_removed(d, reply))
                self.assertTrue(self.is_removed(d, nested))
                self.assertTrue(self.is_removed(d, reply))

    def test_right_to_edit_is_checked(self):
        """The parameter does not give more rights."""
        d = self.create_chat({"parAuthorOnlyEdit": True})
        par_id = self.add(d, ".chat")
        self.login_test3()
        self.json_post(
            f"/deleteParagraph/{d.id}",
            {"par": par_id, "only_new_message": True},
            expect_status=403,
        )
        self.assertIn(par_id, self.par_ids(d))

    def test_errors_in_the_setting_are_told(self):
        """Those who can change the settings see what is wrong in edit_buttons."""
        button = {"text": "Edit", "action": "edit"}
        unknown = "a button of chat has an unknown action edit_chat"
        for setting, error in (
            ({"chat": [button]}, None),
            ([button], "edit_buttons must have the buttons under the class"),
            ({"chat": button}, "chat must have a list of buttons"),
            ({"chat": "default"}, None),
            ({"chat": [{"action": "edit"}]}, None),
            ({"chat": "usual"}, "chat must have a list of buttons or default"),
            ({"chat": ["Edit"]}, "a button of chat has an unknown action Edit"),
            ({"chat": [{**button, "action": "edit_chat"}]}, unknown),
        ):
            with self.subTest(setting=setting):
                d = self.create_chat({"edit_buttons": setting})
                self.add(d, ".chat")
                page = self.get(d.url)
                if error:
                    self.assertIn(error, page)
                else:
                    self.assertNotIn("edit_buttons must", page)
                    self.assertNotIn("edit_buttons: ", page)

    def test_errors_are_told_only_to_those_who_can_change(self):
        """Others can do nothing for the errors, so they are not told."""
        setting = {"edit_buttons": [], "parAuthorOnlyEdit": True}
        d = self.create_chat(setting)
        error = "edit_buttons must have"
        self.assertNotIn(error, self.get(d.url))
        self.login_test1()
        self.assertIn(error, self.get(d.url))
        self.test_user_2.remove_access(d.id, "edit")
        self.test_user_2.grant_access(d, AccessType.view)
        Document(d.id).set_settings({"edit_buttons": []})
        db.session.commit()
        self.login_test2()
        self.assertNotIn(error, self.get(d.url))

    def shown(self, d: DocInfo) -> list[tuple[str, list[str]]]:
        """
        Get the blocks of the page that are in a button group.

        :param d: The document.
        :return: The level of each block and the texts of its buttons.
        """
        page = self.get(d.url, as_tree=True)
        return [
            (
                block.get("style").removeprefix("--block-level: "),
                [b.text for b in block.cssselect(".blockButtons button")],
            )
            for block in page.cssselect("#pars .buttonGroup")
        ]

    def test_buttons_are_shown_by_class(self):
        """The page has the buttons for those who can use them, not the text."""
        settings = {"show_authors": True, "edit_buttons": {"chat": "default"}}
        d = self.create_chat(settings)
        self.add(d, ".chat")
        self.add(d, ".chatReply9 .chatReply .chat")
        self.add(d, ".chatReply1 .chat .deletedChat")
        self.add(d, ".other")
        everything = ["Reply", "Edit", "Delete"]
        self.assertEqual(
            [("0", everything), ("5", everything), ("1", [])], self.shown(d)
        )
        self.login_test3()
        others = [("0", ["Reply"]), ("5", ["Reply"]), ("1", [])]
        self.assertEqual(others, self.shown(d))
        self.test_user_3.remove_access(d.id, "edit")
        self.test_user_3.grant_access(d, AccessType.view)
        db.session.commit()
        self.assertEqual([("0", []), ("5", []), ("1", [])], self.shown(d))

    def deleted_marks(self, d: DocInfo) -> list[tuple[str, str, bool]]:
        """
        Get the marks of the deleted messages on the page.

        :param d: The document.
        :return: The name on the author's line, the text, and whether the author has
            the label of a teacher.
        """
        page = self.get(d.url, as_tree=True)
        return [
            (
                "".join(e.text_content() for e in mark.cssselect(".username")),
                " ".join(mark.cssselect(".parContent")[0].text_content().split()),
                bool(mark.cssselect(".teacher-status")),
            )
            for mark in page.cssselect("#pars .deletedBlock")
        ]

    def test_mark_tells_who_deleted(self):
        """The name is told only if somebody else than the writer deleted."""
        settings = {"show_authors": True, "edit_buttons": {"chat": "default"}}
        d = self.create_chat(settings)
        own, other, hidden, fixed = (self.add(d, ".chat") for _ in range(4))
        mark = "#- {.chat .deletedChat}\nDeleted"
        self.post_par(d.document, mark, own)
        self.login_test1()
        self.post_par(d.document, "#- {.chat}\nfixed", other)
        # The answer to the edit is drawn by the same template.
        r = self.post_par(d.document, mark, other)
        name = self.test_user_1.pretty_full_name
        self.assertIn(f"({name})", r["texts"])
        self.post_par(d.document, mark.replace(".chat ", ".chat .noauthor "), hidden)
        self.post_par(d.document, "#- {.chat}\nfixed", fixed)
        self.login_test2()
        self.post_par(d.document, mark, fixed)
        writer = self.test_user_2.pretty_full_name
        expected = [
            (writer, "Deleted", False),
            (writer, f"Deleted ({name})", False),
            (writer, "Deleted", False),
            (writer, "Deleted", False),
        ]
        self.assertEqual(expected, self.deleted_marks(d))
        # The teacher's own message that the teacher deleted.
        self.login_test1()
        teachers = self.add(d, ".chat")
        self.post_par(d.document, mark, teachers)
        self.assertEqual((name, "Deleted", True), self.deleted_marks(d)[-1])

    def test_mark_has_no_names_without_authors(self):
        """The one who deleted is not told if the authors are not shown."""
        settings = {"parAuthorOnlyEdit": "teacher", "edit_buttons": {"chat": "default"}}
        d = self.create_chat(settings)
        par_id = self.add(d, ".chat")
        self.login_test1()
        self.post_par(d.document, "#- {.chat .deletedChat}\nDeleted", par_id)
        self.assertEqual("Deleted", self.deleted_marks(d)[0][1])

    def test_buttons_follow_the_setting(self):
        """A change to the setting changes the buttons of all messages."""
        d = self.create_chat({"show_authors": True})
        self.add(d, ".chat")
        self.add(d, ".depth2 .idea")
        self.assertEqual([], self.shown(d))
        more = {"text": "More", "action": "add_below", "level_class": "depth"}
        Document(d.id).set_settings({"edit_buttons": {"idea": [more]}})
        self.assertEqual([("2", ["More"])], self.shown(d))

    def test_old_buttons_in_the_text_are_enough(self):
        """A message that has buttons in its text does not get them twice."""
        d = self.create_chat(
            {"show_authors": True, "edit_buttons": {"chat": "default"}}
        )
        self.new_par(d.document, "#- {.chat}\nold\n[Edit]{.timButton .editChat}")
        self.assertEqual([("0", [])], self.shown(d))

    def test_saved_message_has_buttons(self):
        """The answer of a save has the buttons, so the page need not be loaded."""
        d = self.create_chat(
            {"show_authors": True, "edit_buttons": {"chat": "default"}}
        )
        r = self.new_par(d.document, "#- {.chat}\nmessage", as_tree=False)
        self.assertIn('class="timButton editBlock"', str(r))
