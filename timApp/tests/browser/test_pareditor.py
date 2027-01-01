from collections.abc import Callable
from time import sleep

from selenium.webdriver import ActionChains
from selenium.webdriver.common.by import By
from selenium.webdriver.common.keys import Keys
from selenium.webdriver.remote.webelement import WebElement
from selenium.webdriver.support import expected_conditions as ec

from timApp.auth.accesstype import AccessType
from timApp.document import randutils
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.tests.browser.browsertest import BrowserTest, find_button_by_text
from timApp.timdb.sqa import db


def get_change_editor_button(pareditor) -> WebElement:
    change_editor_button = pareditor.find_elements(
        by=By.CSS_SELECTOR, value=".editorOptions label"
    )[1]
    return change_editor_button


def click_editor_option(pareditor, find: Callable[[], WebElement]) -> None:
    """Click an editor option, which is behind the options toggle.

    The options are closed again, as the browser remembers them, so that the
    screenshots of the editor do not depend on the order of the tests.
    """
    toggle = pareditor.find_element(by=By.CSS_SELECTOR, value=".editor-options-toggle")
    toggle.click()
    find().click()
    toggle.click()


def get_cancel_button(pareditor) -> WebElement:
    button = find_button_by_text(pareditor, "Cancel")
    return button


class ParEditorTest(BrowserTest):
    def wait_for_preview_to_finish(self):
        self.wait.until_not(
            ec.text_to_be_present_in_element((By.CSS_SELECTOR, ".previewDiv"), "...")
        )

    def test_add_bottom_focus_switch(self):
        """Ensures:

        * editor is opened from the "Add paragraph" button at the bottom
        * editor gets focus automatically on open
        * preview works
        * switching between plain text area and Ace works
        """
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc()
        self.goto_document(d)
        self.open_editor_from_bottom()
        pareditor = self.get_editor_element()
        ActionChains(self.drv).send_keys("# hello\n\nworld").perform()
        preview = self.find_element_avoid_staleness(".previewcontent", parent=pareditor)
        self.wait_for_preview_to_finish()
        ActionChains(self.drv).move_to_element(
            preview
        ).perform()  # avoids having mouse above a toolbar button
        self.assert_same_screenshot(
            pareditor,
            [
                "pareditor/ace_hello_world",
                "pareditor/ace_hello_world_2",
                "pareditor/ace_hello_world_3",
            ],
        )
        click_editor_option(pareditor, lambda: get_change_editor_button(pareditor))
        self.wait_for_editor_load()
        ActionChains(self.drv).send_keys("!").perform()
        preview.click()  # stop cursor blinking
        self.wait_for_preview_to_finish()
        self.assert_same_screenshot(
            pareditor, "pareditor/textarea_hello_world", move_to_element=True
        )
        click_editor_option(pareditor, lambda: get_change_editor_button(pareditor))
        self.wait_for_editor_load()
        self.wait_until_present_and_vis(".ace_content")
        # after deleting the '!', the screenshot should be the same
        ActionChains(self.drv).send_keys(Keys.PAGE_DOWN, Keys.BACKSPACE).perform()
        self.wait_for_preview_to_finish()
        ActionChains(self.drv).move_to_element(preview).perform()
        self.assert_same_screenshot(
            pareditor,
            [
                "pareditor/ace_hello_world",
                "pareditor/ace_hello_world_2",
                "pareditor/ace_hello_world_3",
            ],
        )

    def get_editor_element(self) -> WebElement:
        pareditor = self.drv.find_element(by=By.CSS_SELECTOR, value="pareditor")
        return pareditor

    def open_editor_from_bottom(self):
        sleep(0.1)
        self.find_element_avoid_staleness(".addBottom", click=True)
        self.wait_for_editor_load()
        self.wait_until_present_and_vis(".ace_content")

    def test_autocomplete(self):
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par="words in the document")
        prefs = self.current_user.get_prefs()
        prefs.use_document_word_list = True
        prefs.word_list = "\n".join(("cat", "dog", "mouse"))
        self.current_user.set_prefs(prefs)
        db.session.commit()
        self.goto_document(d)
        self.open_editor_from_bottom()
        pareditor = self.get_editor_element()
        click_editor_option(
            pareditor,
            lambda: self.find_element_by_text(
                "Autocomplete", "label", parent=pareditor
            ),
        )
        editor = self.find_element_and_move_to(".ace_editor")
        editor.click()
        ActionChains(self.drv).send_keys("d").perform()
        self.wait_for_preview_to_finish()
        # Only the editor, with the menu of the completions on it: the rest
        # of the editor is in the screenshots of test_add_bottom_focus_switch.
        editor_area = pareditor.find_element(
            by=By.CSS_SELECTOR, value=".editorContainer"
        )
        self.assert_same_screenshot(editor_area, "pareditor/autocomplete")
        prefs = self.current_user.get_prefs()
        prefs.use_document_word_list = False
        self.current_user.set_prefs(prefs)
        db.session.commit()
        get_cancel_button(pareditor).click()
        alert = self.drv.switch_to.alert
        alert.accept()
        self.goto_document(d)
        self.open_editor_from_bottom()
        pareditor = self.get_editor_element()
        ActionChains(self.drv).send_keys("d").perform()
        self.wait_for_preview_to_finish()
        self.assert_same_screenshot(
            pareditor,
            [
                "pareditor/autocomplete_no_document",
            ],
        )

    def test_edit_macro_source(self):
        """The source of a macro opens in the editor with the cursor on its line."""
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(
            initial_par='``` {settings=""}\nmacros:\n  a: 1\n  b: 2\n```\n\n#-\n%%b%%'
        )
        settings, par = (p.get_id() for p in d.document.get_paragraphs())
        self.goto_document(d, query={"editpar": par, "editline": "1"})
        self.wait_for_editor_load()
        self.wait_until_present_and_vis(".ace_content")
        self.wait.until(lambda drv: "editpar" not in drv.current_url)
        find_button_by_text(self.get_editor_element(), "Find macro").click()
        self.wait_until_present_and_vis("tim-macro-dialog a.edit")
        dialog = self.find_element("tim-macro-dialog")
        self.assertIn("b = 2", dialog.text)
        url = dialog.find_element(By.CSS_SELECTOR, "a.edit").get_attribute("href")
        self.assertTrue(
            url.endswith(f"/view/{d.path}?editpar={settings}&editline=4#{settings}")
        )
        self.goto_document(d, query={"editpar": settings, "editline": "4"})
        self.wait_for_editor_load()
        self.wait_until_present_and_vis(".ace_content")
        get_row = (
            "return document.querySelector('pareditor .ace_editor')"
            ".env.editor.getCursorPosition().row"
        )
        self.wait.until(lambda drv: drv.execute_script(get_row) == 3)

    def press_ctrl_e(self, par_id: str) -> None:
        """
        Press Ctrl+E on a block.

        :param par_id: The id of the block.
        """
        # The page adds this block when it starts to listen to the keys.
        self.wait_until_present("#HELP_PAR")
        content = self.find_element_avoid_staleness(f"[id='{par_id}'] .parContent")
        self.drv.execute_script("arguments[0].focus()", content)
        ActionChains(self.drv).key_down(Keys.CONTROL).send_keys("e").key_up(
            Keys.CONTROL
        ).perform()

    def test_ctrl_e_needs_right_to_block(self):
        """Ctrl+E opens the same blocks as Edit in the menu of a block."""
        self.login_test1()
        d = self.create_doc(
            initial_par="by the owner",
            settings={"parAuthorOnlyEdit": "teacher"},
        )
        self.test_user_2.grant_access(d, AccessType.edit)
        db.session.commit()
        self.login_test2()
        self.new_par(d.document, "by the editor")
        d.document.clear_mem_cache()
        by_owner, by_editor = [
            p.get_id() for p in d.document.get_paragraphs() if not p.is_setting()
        ]
        get_text = (
            "return document.querySelector('pareditor .ace_editor')"
            ".env.editor.getValue()"
        )
        self.login_browser_quick_test2()
        self.goto_document(d)
        self.press_ctrl_e(by_owner)
        # If the editor opened on the first block, it would not open on this one.
        self.press_ctrl_e(by_editor)
        self.wait_for_editor_load()
        self.wait_until_present_and_vis(".ace_content")
        self.assertIn("by the editor", self.drv.execute_script(get_text))
        # A teacher does not have the edit right of the document.
        self.test_user_2.remove_access(d.id, "edit")
        self.test_user_2.grant_access(d, AccessType.teacher)
        db.session.commit()
        self.login_browser_quick_test2()
        self.goto_document(d)
        self.press_ctrl_e(by_owner)
        self.wait_for_editor_load()
        self.wait_until_present_and_vis(".ace_content")
        self.assertIn("by the owner", self.drv.execute_script(get_text))

    def test_chat_edit_link_for_listed_group(self):
        """The edit link of a message works for a group that parAuthorOnlyEdit lists."""
        self.login_test1()
        d = self.create_doc(
            settings={
                "parAuthorOnlyEdit": "testuser2",
                "edit_buttons": {"chat": [{"text": "Edit", "action": "edit"}]},
            }
        )
        self.new_par(d.document, "#- {.chat}\nmessage\n[Edit]{.editChat}")
        self.test_user_2.grant_access(d, AccessType.edit)
        db.session.commit()
        self.login_browser_quick_test2()
        self.goto_document(d)
        self.wait_until_present("#HELP_PAR")
        self.find_element_avoid_staleness(".chat .editChat", click=True)
        self.wait_for_editor_load()

    def test_editor_opens_only_for_own_block(self):
        """The double click and the buttons do not open the blocks of others."""
        self.login_test1()
        d = self.create_doc(
            settings={"parAuthorOnlyEdit": True},
            initial_par="#- {.others}\nothers\n[Replace]{.replacePar}",
        )
        self.test_user_2.grant_access(d, AccessType.edit)
        db.session.commit()
        self.login_test2()
        self.new_par(d.document, "#- {.own}\nown")
        self.login_browser_quick_test2()
        self.goto_document(d)
        self.drv.execute_script(
            "localStorage.setItem('defAction', JSON.stringify('Edit'));"
        )
        self.goto_document(d)
        self.wait_until_present("#HELP_PAR")
        self.find_element_avoid_staleness(".others .replacePar", click=True)
        self.wait_until_present("tim-message-dialog button.timButton")
        self.find_element("tim-message-dialog button.timButton").click()
        self.wait_until_hidden("tim-message-dialog")
        for name in ("others", "own"):
            opened = "pareditor, tim-message-dialog"
            self.assertEqual([], self.drv.find_elements(By.CSS_SELECTOR, opened))
            content = self.find_element(f".{name} .parContent p")
            ActionChains(self.drv).double_click(content).perform()
            sleep(1)
        self.wait_for_editor_load()

    def test_chat_reply_place_and_delete(self):
        """A reply goes after the earlier ones, and a deleted message leaves a mark."""
        # The server was forked from this process, so it would draw the same ids.
        randutils._rng.seed()
        self.login_test1()
        reply_button = {"text": "Reply", "action": "add_below"}
        d = self.create_doc(
            settings={
                "edit_buttons": {
                    "chat": [
                        {
                            **reply_button,
                            "place": "level_last",
                            "classes": "bubble blue",
                        },
                        {"text": "Delete", "action": "delete", "deleteText": "gone"},
                    ]
                }
            }
        )
        for name, classes in (
            ("first", ".chat"),
            ("reply", ".chatReply1 .chatReply .chat"),
            ("nested", ".chatReply2 .chatReply .chat"),
            ("second", ".chat"),
        ):
            self.new_par(d.document, f"#- {{{classes} .{name}}}\n{name}")

        def texts() -> list[str]:
            """
            Get the messages of the document.

            :return: The first line of each message.
            """
            pars = Document(d.id).get_paragraphs()[1:]
            return [p.get_markdown().strip().split("\n")[0] for p in pars]

        def write_reply(selector: str, text: str) -> None:
            """
            Write a reply to a message.

            :param selector: The selector of the message.
            :param text: The text of the reply.
            """
            self.find_element_avoid_staleness(f"{selector} .addBelow", click=True)
            self.wait_for_editor_load()
            self.find_element_and_move_to(".ace_editor").click()
            ActionChains(self.drv).send_keys(text).perform()
            self.find_element("pareditor button.save").click()
            self.wait_until_hidden("pareditor")
            self.wait.until(lambda _: text in texts())

        self.login_browser_quick_test1()
        self.goto_document(d)
        self.wait_until_present("#HELP_PAR")
        write_reply(".first", "newest")
        self.assertEqual(["first", "reply", "nested", "newest", "second"], texts())
        newest = Document(d.id).get_paragraphs()[4]
        self.assertEqual(
            {"chatReply1", "chatReply", "chat", "bubble", "blue"}, set(newest.classes)
        )

        # A new message without replies is removed, others get a mark.
        for name in ("second", "first"):
            self.find_element_avoid_staleness(f".{name} .deleteBlock", click=True)
            self.drv.switch_to.alert.accept()
            self.wait.until(lambda _: name not in texts())
        self.assertEqual(["gone", "reply", "nested", "newest"], texts())
        self.wait_until_hidden(".second")
        self.wait_until_present(".deletedChat")
        mark = Document(d.id).get_paragraphs()[1]
        self.assertEqual({"chat", "first", "deletedChat"}, set(mark.classes))

        # Without the setting a reply goes right after the message.
        Document(d.id).set_settings({"edit_buttons": {"chat": [reply_button]}})
        self.goto_document(d)
        self.wait_until_present("#HELP_PAR")
        write_reply(".reply", "right after")
        self.assertEqual(["gone", "reply", "right after", "nested", "newest"], texts())

    def test_button_groups(self):
        """Each block has the buttons of its class, and other blocks have none."""
        # The server was forked from this process, so it would draw the same ids.
        randutils._rng.seed()
        self.login_test1()
        d = self.create_doc(
            settings={
                "edit_buttons": {
                    "chat": [
                        {"text": "Reply", "action": "add_below"},
                        {"text": "Change", "action": "edit"},
                    ],
                    "idea": [
                        {
                            "text": "More",
                            "action": "add_below",
                            "level_class": "depth",
                        }
                    ],
                }
            }
        )
        # The buttons of an old message, before the setting was changed.
        old = "[Vastaa]{.timButton .addBelow}\n[Muokkaa]{.timButton .editChat}\n"
        for attrs, text in (
            (".chat .old", f"old\n\\\n{old}"),
            (".idea .depth1", "[Add]{.addBelow}"),
            (".plain", "[Add]{.addBelow}"),
        ):
            self.new_par(d.document, f"#- {{{attrs}}}\n{text}")

        def write(button: str, text: str) -> DocParagraph:
            """
            Write with a button of a block.

            :param button: The selector of the button.
            :param text: The text to write.
            :return: The paragraph that has the text.
            """
            self.find_element_avoid_staleness(button, click=True)
            self.wait_for_editor_load()
            self.find_element_and_move_to(".ace_editor").click()
            self.assertNotIn(".timButton", self.find_element(".ace_content").text)
            ActionChains(self.drv).send_keys(text).perform()
            self.find_element("pareditor button.save").click()
            self.wait_until_hidden("pareditor")
            (par,) = (
                p for p in Document(d.id).get_paragraphs() if text in p.get_markdown()
            )
            return par

        self.login_browser_quick_test1()
        self.goto_document(d)
        self.wait_until_present("#HELP_PAR")
        idea = write(".idea .addBelow", "deeper")
        self.assertEqual({"depth2", "depth", "idea"}, set(idea.classes))
        self.assertEqual("deeper", idea.get_markdown().strip())
        self.wait_until_present(".depth2 .blockButtons .addBelow")
        plain = write(".plain .addBelow", "nothing added")
        self.assertIsNone(plain.classes)
        self.assertEqual("nothing added", plain.get_markdown().strip())
        changed = write(".old .editChat", "changed")
        self.assertEqual({"chat", "old"}, set(changed.classes))
        self.assertTrue(changed.get_markdown().strip().endswith("changed"))
        self.assertNotIn("Button", changed.get_markdown())
        self.wait_until_present(".old .blockButtons .editBlock")

    def test_default_buttons_and_styles(self):
        """The value default gives the buttons and the looks of a chat."""
        self.login_test1()
        d = self.create_doc(
            settings={"show_authors": True, "edit_buttons": {"chat": "default"}}
        )
        for name, classes in (
            ("first", ".chat"),
            ("reply", ".chatReply1 .chatReply .chat #anchor"),
            ("gone", ".chatReply2 .chatReply .chat .deletedChat"),
        ):
            self.new_par(d.document, f"#- {{{classes} .{name}}}\n{name}")
        self.login_browser_quick_test1()
        self.goto_document(d)
        self.wait_until_present("#HELP_PAR")
        first, reply, gone = (
            self.find_element(f".{name} .parContent")
            for name in ("first", "reply", "gone")
        )
        step = reply.location["x"] - first.location["x"]
        self.assertGreater(step, 10)
        self.assertAlmostEqual(2 * step, gone.location["x"] - first.location["x"], -1)
        self.assertEqual("1", first.value_of_css_property("opacity"))
        self.assertLess(float(gone.value_of_css_property("opacity")), 1)
        # The author is above the text and the buttons below it on the right.
        author = self.find_element(".first .authorinfo")
        buttons = self.find_element(".first .blockButtons")
        self.assertLess(author.location["y"], first.location["y"])
        text = self.find_element(".first .parContent p")
        gap = buttons.location["y"] - text.location["y"] - text.size["height"]
        self.assertGreater(gap, -8)
        self.assertLess(gap, 3)
        right, right_of_text = (
            e.location["x"] + e.size["width"] for e in (buttons, first)
        )
        self.assertAlmostEqual(right_of_text, right, delta=2)
        texts = [b.text for b in buttons.find_elements(By.TAG_NAME, "button")]
        self.assertEqual(["Reply", "Edit", "Delete"], texts)
        # The anchor is at the right end of the author's line and takes no space.
        anchor = self.find_element(".reply > .headerlink")
        author_of_reply = self.find_element(".reply .authorinfo")
        self.assertAlmostEqual(
            right_of_text, anchor.location["x"] + anchor.size["width"], delta=2
        )
        self.assertAlmostEqual(
            author_of_reply.location["y"], anchor.location["y"], delta=6
        )
        self.assertAlmostEqual(
            first.location["y"] - author.location["y"],
            reply.location["y"] - author_of_reply.location["y"],
            delta=2,
        )
        # The author fits on one line also without buttons.
        author_of_gone = self.find_element(".gone .authorinfo")
        self.assertEqual(author.size["height"], author_of_gone.size["height"])

    def test_message_with_code(self):
        """Code in a message is not taken as the text of the editor."""
        # The server was forked from this process, so it would draw the same ids.
        randutils._rng.seed()
        self.login_test1()
        d = self.create_doc(
            settings={"show_authors": True, "edit_buttons": {"chat": "default"}}
        )
        self.new_par(d.document, "#- {.chat .first}\nbefore\n\n    code\n\nafter")
        self.login_browser_quick_test1()
        self.goto_document(d)
        self.wait_until_present("#HELP_PAR")
        self.assertEqual("code", self.find_element(".first pre").text.strip())
        for button, text in ((".editBlock", "edited"), (".addBelow", "reply")):
            self.find_element_avoid_staleness(f".first {button}", click=True)
            self.wait_for_editor_load()
            self.find_element_and_move_to(".ace_editor").click()
            keys = ActionChains(self.drv).key_down(Keys.CONTROL).send_keys(Keys.END)
            keys.key_up(Keys.CONTROL).send_keys(text).perform()
            self.find_element("pareditor button.save").click()
            self.wait_until_hidden("pareditor")
        message, reply = Document(d.id).get_paragraphs()[1:]
        self.assertEqual(
            "before\n\n    code\n\nafter\nedited", message.get_markdown().strip()
        )
        self.assertEqual("reply", reply.get_markdown().strip())

    def test_blocks_added_to_a_message(self):
        """The blocks that are added to a message are on the level of the message."""
        # The server was forked from this process, so it would draw the same ids.
        randutils._rng.seed()
        self.login_test1()
        reply_button = {"action": "add_below", "classes": "bubble blue"}
        d = self.create_doc(
            settings={
                "show_authors": True,
                "edit_buttons": {"chat": [reply_button, {"action": "edit"}]},
            }
        )
        level_2 = {"chatReply2", "chatReply", "chat", "bubble"}
        for classes in ({"chat"}, level_2):
            self.new_par(d.document, f"#- {{.{' .'.join(classes)} .own}}\nmessage")
        self.login_browser_quick_test1()
        self.goto_document(d)
        self.wait_until_present("#HELP_PAR")
        for message in (".par.chat:not(.chatReply)", ".chatReply2"):
            self.find_element_avoid_staleness(f"{message} .editBlock", click=True)
            self.wait_for_editor_load()
            self.find_element_and_move_to(".ace_editor").click()
            keys = ActionChains(self.drv).key_down(Keys.CONTROL).send_keys(Keys.END)
            keys.key_up(Keys.CONTROL).send_keys("\n#-\nadded").perform()
            self.find_element("pareditor button.save").click()
            self.wait_until_hidden("pareditor")
        pars = Document(d.id).get_paragraphs()[1:]
        self.assertEqual(
            [{"chat", "own"}, {"chat"}, level_2 | {"own"}, level_2],
            [set(p.classes) for p in pars],
        )
