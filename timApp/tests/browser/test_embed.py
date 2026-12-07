"""Browser tests for the embed mode (?task=<name>&embed=true) shown in a real <iframe>."""
import json
from typing import Any

from selenium.webdriver import ActionChains, Keys

from timApp.document.docinfo import DocInfo
from timApp.tests.browser.browsertest import BrowserTest

SHORT_MESSAGE = "Give a year."
LONG_MESSAGE = (
    "This is not an allowed date. Give the date in the form dd.mm.yyyy, "
    "for example 7.12.2026, and check that the day is one of the allowed days."
)

FIELD_DOC = f"""
#- {{plugin=textfield #shortmsg}}
inputstem: "Year:"
validinput: "^[0-9]{{4}}$"
errormessage: "{SHORT_MESSAGE}"
#- {{plugin=textfield #longmsg}}
inputstem: "Date:"
validinput: "^[0-9]{{1,2}}[.][0-9]{{1,2}}[.][0-9]{{4}}$"
errormessage: "{LONG_MESSAGE}"
#- {{plugin=numericfield #savefail}}
inputstem: "Number:"
#- {{plugin=textfield #tallmsg}}
header: "Year of birth"
inputstem: "Year:"
validinput: "^[0-9]{{4}}$"
errormessage: "{SHORT_MESSAGE}"
"""

# The host page of the frame. Follows the host page example of the embed mode: the frame
# gets its height from the resize messages that the embedded page posts.
ADD_FRAME_JS = """
const [url, width] = arguments;
window.embedHeights = [];
const f = document.createElement("iframe");
f.id = "embedframe";
f.src = url;
f.height = "400";
f.style.width = width + "px";
f.style.border = "0";
window.addEventListener("message", (e) => {
    if (e.origin !== window.location.origin || !e.data || e.data.type !== "tim-embed") return;
    if (e.source !== f.contentWindow) return;
    if (e.data.event === "resize") {
        f.style.height = e.data.height + "px";
        window.embedHeights.push(e.data.height);
    }
});
document.body.appendChild(f);
"""

# Run inside the frame.
MEASURE_JS = """
const rect = (e) => {
    const r = e.getBoundingClientRect();
    const res = {};
    for (const k of ["top", "bottom", "left", "right", "width", "height"]) {
        res[k] = Math.round(r[k] * 100) / 100;
    }
    return res;
};
const tip = document.querySelector(arguments[0] + " bs-tooltip-container");
const root = document.documentElement;
return {
    tooltip: rect(tip),
    tooltipClass: tip.className,
    tooltipText: tip.textContent.trim(),
    input: rect(document.querySelector(arguments[0] + " input")),
    innerWidth: window.innerWidth,
    innerHeight: window.innerHeight,
    rootHeight: rect(root).height,
    scrollWidth: root.scrollWidth,
    scrollHeight: root.scrollHeight,
    scrollX: window.scrollX,
    scrollY: window.scrollY,
};
"""


class EmbedTooltipTest(BrowserTest):
    """The error tooltip of a field plugin must be fully visible in the frame of an embedded task.

    The tooltip (bs-tooltip-container) is positioned absolutely next to the field, so it does
    not make the page of the frame any taller.
    """

    def open_embedded_task(self, d: DocInfo, task: str, width: int):
        """Opens the task in an <iframe> of the given width and switches into the frame."""
        self.goto("/empty")
        self.drv.execute_script(
            ADD_FRAME_JS,
            f"{self.get_browser_url()}/view/{d.path}?task={task}&embed=true",
            width,
        )
        self.wait.until(lambda _: len(self.get_reported_heights()) > 0)
        self.switch_to_frame()
        self.wait_until_present_and_vis(f"#{task} input")

    def switch_to_frame(self):
        self.drv.switch_to.default_content()
        self.drv.switch_to.frame(self.find_element("#embedframe"))

    def get_reported_heights(self) -> list[int]:
        """Returns the heights that the embedded page has reported to the host page so far."""
        self.drv.switch_to.default_content()
        return self.drv.execute_script("return window.embedHeights;")

    def get_frame_height(self) -> str:
        self.drv.switch_to.default_content()
        return self.drv.execute_script(
            "return document.getElementById('embedframe').style.height;"
        )

    def measure_tooltip(self, task: str, heights_before: list[int]) -> dict[str, Any]:
        """Measures the open tooltip inside the frame after its position has settled."""
        self.switch_to_frame()
        self.wait_until_present_and_vis(f"#{task} bs-tooltip-container")
        prev = None

        def is_stable(_) -> bool:
            nonlocal prev
            curr = self.drv.execute_script(MEASURE_JS, f"#{task}")
            stable = curr == prev
            prev = curr
            return stable

        self.wait.until(is_stable)
        m = prev
        t = m["tooltip"]
        m["clipped"] = {
            "top": max(0, -t["top"]),
            "bottom": max(0, round(t["bottom"] - m["innerHeight"], 2)),
            "left": max(0, -t["left"]),
            "right": max(0, round(t["right"] - m["innerWidth"], 2)),
        }
        m["reportedHeightsBefore"] = heights_before
        m["reportedHeightsAfter"] = self.get_reported_heights()
        m["frameHeight"] = self.get_frame_height()
        print(f"\nembed tooltip {self.id().split('.')[-1]}: {json.dumps(m)}")
        return m

    def show_validinput_tooltip(self, task: str, value: str) -> dict[str, Any]:
        """Enters a value that does not pass validinput and hovers the field to show the tooltip."""
        heights_before = self.get_reported_heights()
        self.switch_to_frame()
        field = self.find_element(f"#{task} input")
        # Leaving the field triggers the autosave, which runs the validinput check.
        field.send_keys(value, Keys.TAB)
        self.wait_until_present_and_vis(f"#{task} input.alertFrame")
        ActionChains(self.drv).move_to_element(field).perform()
        return self.measure_tooltip(task, heights_before)

    def get_clip_problems(self, m: dict[str, Any]) -> list[str]:
        t = m["tooltip"]
        problems = []
        if not 0 <= t["top"]:
            problems.append(f"top {t['top']} < 0")
        if not t["bottom"] <= m["innerHeight"]:
            problems.append(f"bottom {t['bottom']} > innerHeight {m['innerHeight']}")
        if not 0 <= t["left"]:
            problems.append(f"left {t['left']} < 0")
        if not t["right"] <= m["innerWidth"]:
            problems.append(f"right {t['right']} > innerWidth {m['innerWidth']}")
        # The tooltip must not make the page of the frame scrollable either.
        if not m["scrollHeight"] <= m["innerHeight"]:
            problems.append(
                f"scrollHeight {m['scrollHeight']} > innerHeight {m['innerHeight']}"
            )
        if not m["scrollWidth"] <= m["innerWidth"]:
            problems.append(
                f"scrollWidth {m['scrollWidth']} > innerWidth {m['innerWidth']}"
            )
        return problems

    def assert_tooltip_inside_frame(self, m: dict[str, Any]):
        self.assertEqual(
            [],
            self.get_clip_problems(m),
            msg=f"The error tooltip is not fully inside the frame: {json.dumps(m)}",
        )

    def test_short_errormessage_fits_in_tall_frame(self):
        """Baseline: the task has a header, so the frame is tall enough for a short message."""
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=FIELD_DOC)
        self.open_embedded_task(d, "tallmsg", 640)
        m = self.show_validinput_tooltip("tallmsg", "abc")
        self.assertEqual(SHORT_MESSAGE, m["tooltipText"])
        self.assert_tooltip_inside_frame(m)

    def test_short_errormessage_fits(self):
        """A one-line field: the frame is only as tall as the field."""
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=FIELD_DOC)
        self.open_embedded_task(d, "shortmsg", 640)
        m = self.show_validinput_tooltip("shortmsg", "abc")
        self.assertEqual(SHORT_MESSAGE, m["tooltipText"])
        self.assert_tooltip_inside_frame(m)

    def test_long_errormessage_fits(self):
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=FIELD_DOC)
        self.open_embedded_task(d, "longmsg", 640)
        m = self.show_validinput_tooltip("longmsg", "abc")
        self.assertEqual(LONG_MESSAGE, m["tooltipText"])
        self.assert_tooltip_inside_frame(m)

    def test_long_errormessage_fits_in_narrow_frame(self):
        """The message is wider than the room beside the field."""
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=FIELD_DOC)
        self.open_embedded_task(d, "longmsg", 300)
        m = self.show_validinput_tooltip("longmsg", "abc")
        self.assertEqual(LONG_MESSAGE, m["tooltipText"])
        self.assert_tooltip_inside_frame(m)

    def test_short_errormessage_fits_in_narrow_frame(self):
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=FIELD_DOC)
        self.open_embedded_task(d, "shortmsg", 300)
        m = self.show_validinput_tooltip("shortmsg", "abc")
        self.assertEqual(SHORT_MESSAGE, m["tooltipText"])
        problems = self.get_clip_problems(m)
        t = m["tooltip"]
        i = m["input"]
        if (
            t["left"] < i["right"]
            and i["left"] < t["right"]
            and t["top"] < i["bottom"]
            and i["top"] < t["bottom"]
        ):
            problems.append("the tooltip covers the input field")
        self.assertEqual(
            [],
            problems,
            msg=f"The error tooltip is clipped or covers the field: {json.dumps(m)}",
        )

    def test_failed_save_tooltip_fits(self):
        """A failed save opens the tooltip by itself, without the mouse."""
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=FIELD_DOC)
        self.open_embedded_task(d, "savefail", 640)
        heights_before = self.get_reported_heights()
        self.switch_to_frame()
        self.set_network_state(False)
        self.find_element("#savefail input").send_keys("400", Keys.ENTER)
        m = self.measure_tooltip("savefail", heights_before)
        self.set_network_state(True)
        self.assert_tooltip_inside_frame(m)
