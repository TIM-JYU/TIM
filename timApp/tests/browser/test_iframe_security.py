"""Tests that files shown in an iframe cannot reach the page of TIM.

The files are in timApp/static/example, where README.md tells more of them.
"""
from selenium.webdriver.common.by import By

from timApp.tests.browser.browsertest import BrowserTest


class IframeSecurityTest(BrowserTest):
    """Tests showPdf and showVideo with files that have the origin of TIM."""

    def open_file(self, plugin: str, file: str) -> None:
        """
        Opens a page that shows a file in a plugin.

        :param plugin: The name of the plugin.
        :param file: The name of the file in static/example.
        """
        d = self.create_doc(
            initial_par=f"""
``` {{#t plugin="{plugin}"}}
file: /static/example/{file}
iframe: true
open: true
```
"""
        )
        self.goto_document(d)
        self.wait_until_present("tim-video .pdfError, tim-video iframe")

    def test_iframe_security(self):
        """Only real PDF files are shown without a sandbox."""
        self.login_browser_quick_test1()
        self.login_test1()
        for plugin in "showPdf", "showVideo":
            for file in "valid.pdf", "valid-pdf-without-extension":
                with self.subTest(plugin=plugin, file=file):
                    self.open_file(plugin, file)
                    iframe = self.find_element("tim-video iframe")
                    self.assertTrue(iframe.get_attribute("src").startswith("blob:"))

        for file in "html-as-pdf.pdf", "iframe-security-test.html":
            with self.subTest(plugin="showPdf", file=file):
                self.open_file("showPdf", file)
                self.assertIn(
                    "File is not a valid PDF document.",
                    self.find_element("tim-video .pdfError").text,
                )
                self.assertEqual(
                    [], self.drv.find_elements(By.CSS_SELECTOR, "tim-video iframe")
                )

            with self.subTest(plugin="showVideo", file=file):
                self.open_file("showVideo", file)
                sandbox = self.find_element("tim-video iframe").get_attribute("sandbox")
                self.assertIn("allow-scripts", sandbox)
                self.assertNotIn("allow-same-origin", sandbox)

        # The last one is the web page, which tells itself what it can do.
        self.drv.switch_to.frame(self.find_element("tim-video iframe"))
        try:
            self.wait_until_text_present("#summary", "localStorage")
            summary = self.find_element("#summary").text
        finally:
            self.drv.switch_to.default_content()
        self.assertIn("Pääsivun DOM, evästeet ja localStorage: ESTETTY", summary)
        self.assertNotIn("KRIITTINEN", summary)
