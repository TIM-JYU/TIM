"""Browser tests for the list of the items of a folder."""
from selenium.webdriver.common.by import By

from timApp.tests.browser.browsertest import BrowserTest


class DirectoryListTest(BrowserTest):
    """Tests filtering and narrowing the columns of the list."""

    def names(self) -> list[str]:
        """
        Gets the items that the list shows.

        :return: The titles without the link to the parent folder.
        """
        links = self.drv.find_elements(
            By.CSS_SELECTOR, "tim-index tbody tr:not(:first-child) td:nth-child(2) a"
        )
        return [a.text for a in links]

    def wait_names(self, *expected: str) -> None:
        """
        Waits until the list shows the given items.

        :param expected: The titles of the items.
        """
        self.wait.until(lambda _: self.names() == list(expected))

    def test_filter(self):
        """The filters choose the rows, and a narrowed column is remembered."""
        self.login_browser_quick_test1()
        self.login_test1()
        folder = self.get_personal_item_path("dirlist")
        for name in ("sub/x", "apple", "banana"):
            self.create_doc(f"{folder}/{name}", title=name)
        self.goto(f"/view/{folder}")
        self.wait_until_present_and_vis("tim-index .filters-row input")
        self.wait_names("sub", "apple", "banana")

        name_filter = self.find_element("tim-index .filters-row input")
        name_filter.send_keys("^A")
        self.wait_names("apple")
        # An unfinished expression must not break the list.
        name_filter.send_keys("(")
        name_filter.send_keys("p)")
        self.wait_names("apple")
        self.find_element("tim-index .clear-filter").click()
        self.wait_names("sub", "apple", "banana")

        self.find_element("tim-index .item-type-filter option[value=folders]").click()
        self.wait_names("sub")
        self.find_element("tim-index th.count-cell").click()
        self.wait_names("sub", "apple", "banana")

        self.find_element("tim-index .minimize-toggle").click()
        self.wait_until_present("tim-index th.minimized")
        self.goto(f"/view/{folder}")
        self.wait_until_present("tim-index th.minimized")
