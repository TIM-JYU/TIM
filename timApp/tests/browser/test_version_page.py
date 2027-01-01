"""Browser tests for the page of a document version."""

from selenium.webdriver.common.by import By

from timApp.document.document import Document
from timApp.tests.browser.browsertest import BrowserTest


class VersionPageTest(BrowserTest):
    def test_return_from_manage_page(self):
        """The date of the history opens the version, which can be returned."""
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par="first")
        text = Document(d.id).export_markdown()
        version = Document(d.id).get_version()
        self.json_post(f"/update/{d.id}", {"fulltext": "only this", "original": text})
        self.goto(f"/manage/{d.path}")
        link = f"a[href='/version/{d.id}/{version[0]}/{version[1]}']"
        self.wait_until_present(link)
        self.find_element(link).click()
        self.drv.switch_to.window(self.drv.window_handles[-1])
        self.wait_until_present("#restore")
        deleted = self.drv.find_elements(By.CSS_SELECTOR, "#diff del")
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
