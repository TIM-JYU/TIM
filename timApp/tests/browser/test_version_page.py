"""Browser tests for the page of a document version."""

from selenium.webdriver.common.by import By
from selenium.webdriver.remote.webelement import WebElement

from timApp.document.document import Document
from timApp.tests.browser.browsertest import BrowserTest


class VersionPageTest(BrowserTest):
    def find_elements(self, selector: str) -> list[WebElement]:
        """
        Find all the elements of the page that match a selector.

        :param selector: The CSS selector.
        :return: The elements.
        """
        return self.drv.find_elements(By.CSS_SELECTOR, selector)

    def test_return_from_manage_page(self):
        """The date of the history opens the version, which can be returned."""
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par="first")
        text = Document(d.id).export_markdown()
        version = Document(d.id).get_version()
        self.json_post(f"/update/{d.id}", {"fulltext": "only this", "original": text})
        self.goto(f"/manage/{d.path}")
        # All the changes were made at the same time, so they are on one row.
        group = ".history-save button"
        self.wait_until_present(group)
        self.assertEqual(1, len(self.find_elements(".history-save")))
        self.assertEqual([], self.find_elements(".history-change"))
        self.find_element(group).click()
        link = f".history-change a[href='/version/{d.id}/{version[0]}/{version[1]}']"
        self.wait_until_present(link)
        self.find_element(link).click()
        self.drv.switch_to.window(self.drv.window_handles[-1])
        self.wait_until_present("#restore")
        deleted = self.find_elements("#diff del")
        self.assertIn("only this", [e.text for e in deleted])
        self.find_element("#copy").click()
        self.wait_until_present("#copied:not(:empty)")
        self.save_screenshot("version_page")
        self.find_element("#restore").click()
        self.wait_until_present("#confirm[open]")
        self.find_element("#confirm button[autofocus]").click()
        self.wait_until_present("#confirm:not([open])")
        self.assertNotEqual(text, Document(d.id).export_markdown())
        self.find_element("#restore").click()
        self.find_element("#confirm-restore").click()
        self.wait_until_present("#pars .par")
        self.assertEqual(text, Document(d.id).export_markdown())

        # The undone changes are hidden until they are opened.
        self.goto(f"/manage/{d.path}")
        self.wait_until_present(group)
        rows = [e.text for e in self.find_elements(".history-save")]
        self.assertEqual(2, len(rows))
        self.assertIn(f"Restored to {version[0]}.{version[1]}", rows[0])
        self.assertIn("undone changes", rows[0])
        self.assertTrue(rows[1].startswith(f"{version[0]}.{version[1]} "))
        self.find_element(group).click()
        self.wait_until_present(".history-save button[aria-expanded=true]")
        self.assertEqual(3, len(self.find_elements(".history-save")))
        self.save_screenshot("manage_history")

        # All can be opened, and a search finds the undone changes too.
        self.find_element("#history-open-all").click()
        self.wait_until_present(".history-change")
        first = Document(d.id).get_paragraphs()[0].get_id()
        field = self.find_element("#history-search")
        field.send_keys(first)
        field.submit()
        self.wait_until_present(".found-change")
        events = [e.text for e in self.find_elements(".found-change")]
        self.assertEqual(3, len(events))
        self.assertIn(f"{first} Added", events[0])
        self.assertIn(f"Restored to {version[0]}.{version[1]}", events[0])
        self.assertIn("Deleted (undone)", events[1])
        self.find_element(".found-change a[href*='?compare=']")
        # The magnifier of a found paragraph searches its changes.
        field.clear()
        # The id, the magnifier and the button of the text are on the same line.
        cell = self.find_element(".history-paragraph:has(> .history-lens)")
        places = [
            cell.find_element(By.CSS_SELECTOR, selector).rect
            for selector in ("a", ".history-lens", "summary")
        ]
        middles = [r["y"] + r["height"] / 2 for r in places]
        self.assertLess(max(middles) - min(middles), 8)
        self.find_element(".found-change .history-lens").click()
        self.wait.until(lambda _: field.get_attribute("value") == first)
        self.assertFalse(self.find_element("#history-open-all").is_displayed())
        field.clear()
        # A text is not found without searching the contents, which is told.
        field.send_keys("only this")
        field.submit()
        self.wait_until_present("#history-found p span")
        field.clear()
        field.send_keys(r"ONLY \w+is$")
        self.find_element("#history-regexp").click()
        self.find_element("#history-content").click()
        field.submit()
        self.wait_until_present(".found-text")
        self.assertIn("only this", self.find_element(".found-text").text)
        # The whole block can be opened, but it is not in the current text. It
        # opens over the table, so the row does not grow.
        height = self.find_element(".found-text").size["height"]
        self.find_element(".found-text summary").click()
        self.wait_until_present(".found-text pre")
        self.assertEqual(height, self.find_element(".found-text").size["height"])
        self.assertIn("only this", self.find_element(".found-text pre").text)
        self.assertIn("id=", self.find_element(".found-text pre").text)
        self.save_screenshot("manage_history_search")
        self.find_element(".found-text .history-show").click()
        self.wait_until_present("tim-message-dialog button.timButton")
        self.find_element("tim-message-dialog button.timButton").click()
        # A block that is in the current text is selected in the editor.
        field.clear()
        field.send_keys("first")
        field.submit()
        self.wait_until_present(f".found-text a[href$='#{first}']")
        self.find_element(".found-text summary").click()
        self.wait_until_present(".found-text .history-show")
        self.find_element(".found-text .history-show").click()
        selected = self.drv.execute_script(
            "const a = document.activeElement;"
            "return a.value.substring(a.selectionStart, a.selectionEnd);"
        )
        self.assertIn(f'id="{first}"', selected)
        self.find_element("#history-clear").click()
        self.wait_until_present(".history-save")
        self.assertEqual([], self.find_elements("#history-found"))
