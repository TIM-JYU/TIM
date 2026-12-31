"""Browser tests for answer tracking:

- imagex `track`: drags recorded per session, unsaved moves survive a reload via
  localStorage, save markers, `init` positions.
- quantumCircuit `track`: the same for gates added, moved and removed on the board and
  for input values of qubits.
- csplugin `track`: typing / paste / run recorded in the log file and the answer summary,
  in both the textarea and the ACE editor; summaries of unsaved sessions survive a
  reload via localStorage and expire after 7 days.
"""

import json
import time
from pathlib import Path

from selenium.webdriver import ActionChains, Keys
from selenium.webdriver.common.by import By
from selenium.webdriver.remote.webelement import WebElement

from timApp.tests.browser.browsertest import BrowserTest

LOG_NAME = "test_edit_track_browser.log"

IMAGEX_DOC = """
``` {#t plugin="imagex"}
track: true
canvaswidth: 400
canvasheight: 300
objects:
  - id: apple
    type: rectangle
    position: [50, 50]
    size: [60, 60]
    color: red
targets:
  - id: box
    type: rectangle
    position: [300, 200]
    size: [80, 80]
    points:
      apple: 1
```
"""


class SavedAnswer:
    def __init__(self, a: dict):
        self.content_as_json = json.loads(a["content"])


class TrackingBrowserTestBase(BrowserTest):
    def wait_for_answers(
        self, task_id: str, count: int, timeout=15
    ) -> list[SavedAnswer]:
        """Polls the user's answers (newest first) through the browser.

        Reading them via the live server avoids querying the database from the test
        thread while the server thread is handling the save request.
        """
        end = time.time() + timeout
        while True:
            answers = self.drv.execute_async_script(
                """
                const done = arguments[arguments.length - 1];
                fetch('/getAnswers/' + arguments[0] + '/' + arguments[1])
                    .then(r => r.json()).then(done).catch(() => done([]));
                """,
                task_id,
                self.test_user_1_id,
            )
            if len(answers) >= count or time.time() > end:
                self.assertEqual(count, len(answers), "unexpected answer count")
                return [SavedAnswer(a) for a in answers]
            time.sleep(0.5)

    @property
    def test_user_1_id(self) -> int:
        return self.drv.execute_script("return current_user.id")

    def local_storage_keys(self, prefix: str) -> list[str]:
        return self.drv.execute_script(
            "return Object.keys(window.localStorage).filter(k => k.startsWith(arguments[0]));",
            prefix,
        )

    def clear_local_storage(self):
        self.drv.execute_script("window.localStorage.clear();")

    def set_local_storage(self, key: str, value: dict):
        self.drv.execute_script(
            "window.localStorage.setItem(arguments[0], arguments[1]);",
            key,
            json.dumps(value),
        )


class ImagexTrackingTest(TrackingBrowserTestBase):
    def canvas(self) -> WebElement:
        # Both canvases have the same size and position; events go to the topmost one.
        return self.find_element_avoid_staleness("imagex-runner canvas")

    def drag(self, from_xy: tuple[int, int], to_xy: tuple[int, int]):
        """Drags on the canvas between canvas coordinates (offsets are from the element center)."""
        c = self.canvas()
        w, h = c.size["width"], c.size["height"]
        ActionChains(self.drv).move_to_element_with_offset(
            c, from_xy[0] - w // 2, from_xy[1] - h // 2
        ).click_and_hold().move_by_offset(10, 10).move_to_element_with_offset(
            c, to_xy[0] - w // 2, to_xy[1] - h // 2
        ).release().perform()
        time.sleep(0.3)

    def click_save(self):
        self.find_element(
            xpath="//imagex-runner//button[normalize-space()='Save']"
        ).click()

    def test_imagex_track_reload_and_save(self):
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=IMAGEX_DOC)
        task_id = f"{d.id}.t"
        prefix = f"imagexTrack_{self.test_user_1.id}_{task_id}_"

        self.goto_document(d)
        self.canvas()
        self.clear_local_storage()
        self.refresh()
        self.canvas()
        time.sleep(1)

        # 1. Drag and save -> session 1 with one drag and a save marker
        self.drag((90, 90), (150, 100))
        self.assertEqual(1, len(self.local_storage_keys(prefix)))
        self.click_save()
        answers = self.wait_for_answers(task_id, 1)
        track = answers[0].content_as_json["track"]
        self.assertEqual(1, len(track))
        s1 = track[0]
        # init lists every object, also those at their markup default position
        self.assertEqual([["apple", 50, 50]], s1["init"])
        self.assertEqual(2, len(s1["e"]))
        drag1, save1 = s1["e"]
        self.assertEqual("apple", drag1[0])
        self.assertEqual({"type": "save"}, {"type": save1["type"]})
        saved_pos = (drag1[1], drag1[2])
        self.assertEqual([], self.local_storage_keys(prefix))

        # 2. Unsaved drag, then reload: the drag must survive via localStorage
        # The grabbed point follows the pointer, so (150, 100) is on the object.
        self.drag((150, 100), (250, 150))
        self.assertEqual(1, len(self.local_storage_keys(prefix)))
        # Unsaved data of task t_2 must not be saved with t or removed
        other = prefix + "2_abc123"
        event = ["pear", 1, 2, 3]
        self.set_local_storage(other, {"id": "abc123", "t": 1, "e": [event]})
        self.refresh()
        self.canvas()
        time.sleep(1)

        # 3. New page load: drag and save -> answer has both sessions
        self.drag((150, 100), (120, 220))
        self.click_save()
        answers = self.wait_for_answers(task_id, 2)
        track = answers[0].content_as_json["track"]
        self.assertEqual(2, len(track))
        s1, s2 = track  # sorted by start time
        self.assertNotEqual(s1["id"], s2["id"])
        # Session 1: drag, save, unsaved drag (recovered from localStorage)
        self.assertEqual(3, len(s1["e"]))
        self.assertEqual("apple", s1["e"][2][0])
        # Session 2 started from the saved board, not from the unsaved position
        self.assertEqual(1, len(s2["init"]))
        init_id, init_x, init_y = s2["init"][0]
        self.assertEqual("apple", init_id)
        self.assertAlmostEqual(saved_pos[0], init_x, delta=1)
        self.assertAlmostEqual(saved_pos[1], init_y, delta=1)
        self.assertEqual(2, len(s2["e"]))
        self.assertEqual("save", s2["e"][1]["type"])

        # Timing: dt values are non-negative numbers with 0.1 s precision
        for s in track:
            for e in s["e"]:
                dt = e[3] if isinstance(e, list) else e["dt"]
                self.assertGreaterEqual(dt, 0)
                self.assertAlmostEqual(dt * 10, round(dt * 10), places=6)

        self.assertEqual([other], self.local_storage_keys(prefix))

    def test_imagex_track_reset_is_mass_move(self):
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=IMAGEX_DOC)
        task_id = f"{d.id}.t"
        self.goto_document(d)
        self.canvas()
        time.sleep(1)
        self.drag((90, 90), (150, 100))
        self.find_element(xpath="//imagex-runner//a[normalize-space()='Reset']").click()
        time.sleep(0.3)
        self.click_save()
        answers = self.wait_for_answers(task_id, 1)
        events = answers[0].content_as_json["track"][0]["e"]
        self.assertEqual("apple", events[0][0])
        self.assertEqual("reset", events[1]["type"])
        self.assertEqual([["apple", 50, 50]], events[1]["moves"])
        self.assertEqual("save", events[2]["type"])

    def test_imagex_unchanged_save_creates_no_new_answer(self):
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=IMAGEX_DOC)
        task_id = f"{d.id}.t"
        prefix = f"imagexTrack_{self.test_user_1.id}_{task_id}_"
        self.goto_document(d)
        self.canvas()
        self.clear_local_storage()
        time.sleep(1)
        self.drag((90, 90), (150, 100))
        self.click_save()
        self.wait_for_answers(task_id, 1)
        # Save again without changes: no new answer, the save marker isn't kept
        self.click_save()
        time.sleep(2)
        answers = self.wait_for_answers(task_id, 1)
        self.assertEqual(
            ["apple", "save"],
            [
                e[0] if isinstance(e, list) else e["type"]
                for e in answers[0].content_as_json["track"][0]["e"]
            ],
        )
        # A real change is saved, with the log continuing from the first save
        self.drag((150, 100), (250, 150))
        self.click_save()
        answers = self.wait_for_answers(task_id, 2)
        self.assertEqual(
            ["apple", "save", "apple", "save"],
            [
                e[0] if isinstance(e, list) else e["type"]
                for e in answers[0].content_as_json["track"][0]["e"]
            ],
        )
        self.assertEqual([], self.local_storage_keys(prefix))

    def test_imagex_unchanged_save_leaves_no_empty_session(self):
        """Save on a freshly loaded, unchanged board: the removed save marker must not
        leave an empty session in localStorage or in a later answer."""
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=IMAGEX_DOC)
        task_id = f"{d.id}.t"
        prefix = f"imagexTrack_{self.test_user_1.id}_{task_id}_"
        self.goto_document(d)
        self.canvas()
        self.clear_local_storage()
        time.sleep(1)
        self.drag((90, 90), (150, 100))
        self.click_save()
        self.wait_for_answers(task_id, 1)
        self.refresh()
        self.canvas()
        time.sleep(1)
        self.click_save()  # new page load, nothing moved
        time.sleep(2)
        self.wait_for_answers(task_id, 1)
        self.assertEqual([], self.local_storage_keys(prefix))
        self.drag((150, 100), (250, 150))
        self.click_save()
        track = self.wait_for_answers(task_id, 2)[0].content_as_json["track"]
        self.assertEqual(2, len(track))
        for s in track:
            self.assertGreater(len(s["e"]), 0)

    def test_imagex_release_outside_canvas_is_tracked(self):
        """A drag that ends with the button released outside the canvas is recorded."""
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=IMAGEX_DOC)
        task_id = f"{d.id}.t"
        self.goto_document(d)
        c = self.canvas()
        self.clear_local_storage()
        time.sleep(1)
        w, h = c.size["width"], c.size["height"]
        ActionChains(self.drv).move_to_element_with_offset(
            c, 90 - w // 2, 90 - h // 2
        ).click_and_hold().move_by_offset(10, 10).move_to_element_with_offset(
            c, 200 - w // 2, 150 - h // 2
        ).move_to_element_with_offset(
            c, w // 2 + 60, 150 - h // 2  # outside the right edge
        ).release().perform()
        time.sleep(0.3)
        self.click_save()
        content = self.wait_for_answers(task_id, 1)[0].content_as_json
        events = content["track"][0]["e"]
        self.assertEqual(2, len(events))
        move, save = events
        self.assertEqual("apple", move[0])
        self.assertEqual("save", save["type"])
        # The logged position is where the object was saved.
        pos = content["userAnswer"]["drags"][0]["position"]
        self.assertEqual([round(pos[0]), round(pos[1])], move[1:3])

    def test_imagex_no_tracking_when_disabled(self):
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=IMAGEX_DOC.replace("track: true", ""))
        task_id = f"{d.id}.t"
        self.goto_document(d)
        self.canvas()
        time.sleep(1)
        self.drag((90, 90), (150, 100))
        self.assertEqual([], self.local_storage_keys("imagexTrack_"))
        self.click_save()
        answers = self.wait_for_answers(task_id, 1)
        self.assertNotIn("track", answers[0].content_as_json)


# The model circuit differs from all circuits in the tests, so every answer is wrong.
# Wrong answers are stored too, although the plugin returns an error for them.
QUANTUM_DOC = """
``` {#t plugin="quantumCircuit"}
track: true
lazy: false
nQubits: 2
nMoments: 4
qubits:
  - editable: true
  - value: 1
    editable: false
gates: ["H", "X", "control"]
initialCircuit:
  - name: H
    target: 0
    time: 0
modelCircuit:
  - name: X
    target: 0
    time: 0
  - name: X
    target: 1
    time: 0
```
"""


class QuantumCircuitTrackingTest(TrackingBrowserTestBase):
    def open_doc(self, markup: str = QUANTUM_DOC) -> str:
        """Opens a new document with the plugin and returns the task id."""
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=markup)
        self.goto_document(d)
        self.cell(0, 0)
        self.clear_local_storage()
        self.reload()
        return f"{d.id}.t"

    def reload(self):
        self.refresh()
        self.cell(0, 0)
        time.sleep(1)

    def cell(self, qubit: int, moment: int) -> WebElement:
        return self.find_element_avoid_staleness(
            f"tim-quantum-circuit g[data-target='{qubit}'][data-time='{moment}']",
            tries=3,
        )

    def add_gate(self, name: str, qubit: int, moment: int):
        """Drags a gate from the menu to the board (HTML drag and drop)."""
        self.drv.execute_script(
            """
            const [index, cell] = arguments;
            const gate = document.querySelectorAll("tim-quantum-gate-menu .svg-container")[index];
            const init = {dataTransfer: new DataTransfer(), bubbles: true, cancelable: true};
            gate.dispatchEvent(new DragEvent("dragstart", init));
            cell.dispatchEvent(new DragEvent("drop", init));
            """,
            ["H", "X", "control", "G3"].index(name),  # order in the menu
            self.cell(qubit, moment),
        )
        time.sleep(0.3)

    def move_gate(self, from_pos: tuple[int, int], to_pos: tuple[int, int]):
        ActionChains(self.drv).move_to_element(
            self.cell(*from_pos)
        ).click_and_hold().move_by_offset(5, 5).move_to_element(
            self.cell(*to_pos)
        ).release().perform()
        time.sleep(0.3)

    def toggle_qubit(self, qubit: int):
        self.drv.find_elements(By.CSS_SELECTOR, "button.qubit-toggle-button")[
            qubit
        ].click()
        time.sleep(0.3)

    def click_button(self, text: str):
        self.find_element(
            xpath=f"//tim-quantum-circuit//button[normalize-space()='{text}']"
        ).click()
        time.sleep(0.3)

    def events(self, session: dict) -> list[list | dict]:
        """Events of a session without times, which are checked here."""
        res = []
        for e in session["e"]:
            if isinstance(e, list):
                *event, dt = e
            else:
                event = {k: v for k, v in e.items() if k != "dt"}
                dt = e["dt"]
            self.assertGreaterEqual(dt, 0)
            self.assertAlmostEqual(dt * 10, round(dt * 10), places=6)
            res.append(event)
        return res

    def event_types(self, session: dict) -> list[str]:
        return [e[0] if isinstance(e, list) else e["type"] for e in session["e"]]

    def test_quantum_track_reload_and_save(self):
        task_id = self.open_doc()
        prefix = f"quantumCircuitTrack_{self.test_user_1_id}_{task_id}_"

        # 1. Unsaved changes, then reload: they must survive via localStorage
        self.add_gate("X", 1, 1)
        self.move_gate((0, 0), (0, 1))
        self.toggle_qubit(0)
        self.toggle_qubit(1)  # not editable: no change, not recorded
        self.assertEqual(1, len(self.local_storage_keys(prefix)))
        self.reload()

        # 2. New page load starts from the initial circuit again
        self.move_gate((0, 0), (0, 2))
        self.toggle_qubit(0)
        self.click_button("Save")
        answer = self.wait_for_answers(task_id, 1)[0].content_as_json
        self.assertEqual(
            [("H", 0, 2)],
            [(g["name"], g["target"], g["time"]) for g in answer["userCircuit"]],
        )
        self.assertEqual([1, 1], answer["userInput"])
        s1, s2 = answer["track"]  # sorted by start time
        init = {"cells": [[0, 0, "H"]], "qubits": [[0, 0], [1, 1]]}
        self.assertEqual(init, s1["init"])
        self.assertEqual(
            [
                ["add", "X", 1, 1],
                ["move", "H", 0, 0, 0, 1],
                ["toggle", 0, 1],
            ],
            self.events(s1),
        )
        self.assertEqual(init, s2["init"])
        self.assertEqual(["move", "toggle", "save"], self.event_types(s2))
        self.assertEqual([], self.local_storage_keys(prefix))

        # 3. Loading the saved answer: the session starts from the saved circuit
        self.reload()
        self.add_gate("control", 1, 2)
        self.add_gate("control", 1, 0)  # nothing to control: no change, not recorded
        # Dragging a gate off the board removes also its control
        ActionChains(self.drv).move_to_element(
            self.cell(0, 2)
        ).click_and_hold().move_by_offset(5, 5).move_by_offset(
            0, -200
        ).release().perform()
        time.sleep(0.3)
        self.click_button("Reset")
        self.click_button("Save")
        track = self.wait_for_answers(task_id, 2)[0].content_as_json["track"]
        self.assertEqual([s1, s2], track[:2])
        self.assertEqual(3, len(track))
        self.assertEqual(
            {"cells": [[0, 2, "H"]], "qubits": [[0, 1], [1, 1]]}, track[2]["init"]
        )
        self.assertEqual(
            [
                ["add", "control", 1, 2, [[1, 2, "control", 0]]],
                ["remove", "H", 0, 2, [[1, 2, None]]],
                {"type": "reset", "cells": [[0, 0, "H"]], "qubits": [[0, 0]]},
                {"type": "save"},
            ],
            self.events(track[2]),
        )
        self.assertEqual([], self.local_storage_keys(prefix))

    def test_quantum_unchanged_save_creates_no_new_answer(self):
        task_id = self.open_doc()
        prefix = f"quantumCircuitTrack_{self.test_user_1_id}_{task_id}_"
        self.move_gate((0, 0), (0, 1))
        self.click_button("Save")
        self.wait_for_answers(task_id, 1)
        self.reload()
        # Nothing moved: no new answer, and the save marker leaves no empty session
        self.click_button("Save")
        time.sleep(2)
        self.wait_for_answers(task_id, 1)
        self.assertEqual([], self.local_storage_keys(prefix))
        # Changing only an input value is a new answer
        self.toggle_qubit(0)
        self.click_button("Save")
        track = self.wait_for_answers(task_id, 2)[0].content_as_json["track"]
        self.assertEqual(
            [["move", "save"], ["toggle", "save"]],
            [self.event_types(s) for s in track],
        )

    def test_quantum_multi_qubit_gate(self):
        """Only the first qubit of a gate is logged, however the gate is dragged."""
        rows = [[int(i == j) for j in range(8)] for i in range(8)]
        settings = f"""  - value: 0
  - value: 0
customGates:
  - name: G3
    matrix: "{rows}"
    info: ""
gates:"""
        task_id = self.open_doc(
            QUANTUM_DOC.replace("nQubits: 2", "nQubits: 4")
            .replace("gates:", settings)
            .replace('"control"]', '"control", "G3"]')
        )
        self.add_gate("G3", 0, 1)
        self.move_gate((2, 1), (3, 2))
        self.add_gate("control", 0, 2)
        self.click_button("Save")
        self.wait_for_answers(task_id, 1)
        self.reload()
        self.add_gate("X", 2, 2)
        self.click_button("Save")
        s1, s2 = self.wait_for_answers(task_id, 2)[0].content_as_json["track"]
        self.assertEqual({"G3": 3}, s1["sizes"])
        self.assertEqual(
            [
                ["add", "G3", 0, 1],
                ["move", "G3", 0, 1, 1, 2],
                ["add", "control", 0, 2, [[0, 2, "control", 1]]],
                {"type": "save"},
            ],
            self.events(s1),
        )
        self.assertEqual({"G3": 3}, s2["sizes"])
        self.assertEqual(
            [[0, 0, "H"], [0, 2, "control", 1], [1, 2, "G3"]], s2["init"]["cells"]
        )
        self.assertEqual(
            ["add", "X", 2, 2, [[1, 2, None], [3, 2, None]]],
            self.events(s2)[0],
        )

    def test_quantum_no_tracking_when_disabled(self):
        task_id = self.open_doc(QUANTUM_DOC.replace("track: true\n", ""))
        self.move_gate((0, 0), (0, 1))
        self.assertEqual([], self.local_storage_keys("quantumCircuitTrack_"))
        self.click_button("Save")
        content = self.wait_for_answers(task_id, 1)[0].content_as_json
        self.assertEqual({"userCircuit", "userInput"}, set(content))


CS_DOC = """
``` {{#t plugin="csPlugin"}}
type: text
button: Save
track: true
editorMode: {mode}
editorModes: "01"
```
"""


class CsPluginTrackingTest(TrackingBrowserTestBase):
    def setUp(self):
        super().setUp()
        self.log_path = Path(self.app.config["FILES_PATH"]) / LOG_NAME
        self.log_path.unlink(missing_ok=True)

    def tearDown(self):
        self.log_path.unlink(missing_ok=True)
        super().tearDown()

    def read_log(self) -> list[dict]:
        if not self.log_path.exists():
            return []
        return [json.loads(l) for l in self.log_path.read_text().splitlines()]

    def wait_for_log_event(self, event_type: str, timeout=15) -> list[list]:
        end = time.time() + timeout
        while True:
            events = [e for line in self.read_log() for e in line["ev"]]
            if any(e[0] == event_type for e in events) or time.time() > end:
                self.assertIn(event_type, [e[0] for e in events])
                return events
            time.sleep(0.5)

    def dispatch_paste(self, selector: str, text: str):
        """Fires a paste event like the browser does (clipboard access isn't available in tests)."""
        self.drv.execute_script(
            """
            const el = document.querySelector(arguments[0]);
            const dt = new DataTransfer();
            dt.setData('text', arguments[1]);
            el.dispatchEvent(new ClipboardEvent('paste', {clipboardData: dt, bubbles: true}));
            """,
            selector,
            text,
        )

    def dispatch_clipboard(self, selector: str, event_type: str):
        """Fires a copy/cut event on the current selection, like Ctrl+C / Ctrl+X does."""
        self.drv.execute_script(
            """
            const el = document.querySelector(arguments[0]);
            el.dispatchEvent(new ClipboardEvent(arguments[1], {
                clipboardData: new DataTransfer(), bubbles: true, cancelable: true,
            }));
            """,
            selector,
            event_type,
        )

    def click_save(self):
        self.find_element(xpath="//cs-runner//button[normalize-space()='Save']").click()

    def own_paste_case(
        self, mode: int, editor_css: str, typing_css: str, event_type: str
    ):
        """Copies/cuts text in the editor and pastes it back, then pastes text from outside.

        Own pastes are counted only in ownPaste/ownPasteChars, outside pastes only in
        paste/pasteChars.
        """
        own = "moved text"
        outside = "text from elsewhere 123"
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            d, editor = self.open_doc(CS_DOC.format(mode=mode), editor_css)
            editor.click()
            ActionChains(self.drv).send_keys(own).perform()
            time.sleep(0.3)
            # Select all of the typed text and copy/cut it
            ActionChains(self.drv).key_down(Keys.CONTROL).send_keys("a").key_up(
                Keys.CONTROL
            ).perform()
            time.sleep(0.3)
            self.dispatch_clipboard(typing_css, event_type)
            time.sleep(0.3)
            # Paste the same text back twice, then something not copied from the editor
            self.dispatch_paste(typing_css, own)
            time.sleep(0.3)
            self.dispatch_paste(typing_css, own)
            time.sleep(0.3)
            self.dispatch_paste(typing_css, outside)
            time.sleep(0.3)
            self.click_save()

            s = next(
                iter(
                    self.wait_for_answers(f"{d.id}.t", 1)[0]
                    .content_as_json["trackSummary"]
                    .values()
                )
            )
            self.assertEqual(
                {
                    "ownPaste": 2,
                    "ownPasteChars": 2 * len(own),
                    "paste": 1,
                    "pasteChars": len(outside),
                },
                {k: s[k] for k in ("ownPaste", "ownPasteChars", "paste", "pasteChars")},
            )

            events = self.wait_for_log_event("run")
            code = {"copy": "c", "cut": "x"}[event_type]
            copies = [e for e in events if e[0] == code]
            self.assertEqual(1, len(copies))
            self.assertEqual(len(own), copies[0][2])
            # Every paste is still logged; own pastes share the hash of the copy
            pastes = [e for e in events if e[0] == "p"]
            self.assertEqual([len(own), len(own), len(outside)], [p[2] for p in pastes])
            self.assertEqual([copies[0][3]] * 2, [p[3] for p in pastes[:2]])
            self.assertNotEqual(copies[0][3], pastes[2][3])
            # The copied text itself is never logged
            self.assertNotIn(own, self.log_path.read_text())

    def test_textarea_own_paste_after_copy(self):
        self.own_paste_case(
            0, "cs-normal-editor textarea", "cs-normal-editor textarea", "copy"
        )

    def test_textarea_own_paste_after_cut(self):
        self.own_paste_case(
            0, "cs-normal-editor textarea", "cs-normal-editor textarea", "cut"
        )

    def test_ace_own_paste_after_copy(self):
        self.own_paste_case(
            1, "cs-ace-editor .ace_editor", "cs-ace-editor textarea", "copy"
        )

    def test_ace_own_paste_after_cut(self):
        self.own_paste_case(
            1, "cs-ace-editor .ace_editor", "cs-ace-editor textarea", "cut"
        )

    def run_case(self, mode: int, editor_css: str, typing_css: str):
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            self.login_browser_quick_test1()
            self.login_test1()
            d = self.create_doc(initial_par=CS_DOC.format(mode=mode))
            task_id = f"{d.id}.t"
            self.goto_document(d)
            editor = self.find_element_avoid_staleness(editor_css)
            time.sleep(1)

            # Typing (click to focus; ACE types through a hidden textarea)
            editor.click()
            ActionChains(self.drv).send_keys("hello world").perform()
            time.sleep(0.3)
            # Paste (event only; the paste listener records it before the browser inserts text)
            self.dispatch_paste(typing_css, "pasted text 123")
            # Leave and come back to the page
            self.drv.execute_script(
                "window.dispatchEvent(new Event('blur')); window.dispatchEvent(new Event('focus'));"
            )
            self.click_save()

            answers = self.wait_for_answers(task_id, 1)
            summaries = answers[0].content_as_json["trackSummary"]
            self.assertEqual(1, len(summaries))
            s = next(iter(summaries.values()))
            self.assertGreaterEqual(s["typed"], len("hello world"))
            self.assertEqual(1, s["paste"])
            self.assertEqual(len("pasted text 123"), s["pasteChars"])
            self.assertEqual((0, 0), (s["ownPaste"], s["ownPasteChars"]))
            self.assertEqual(1, s["away"])
            self.assertIsNotNone(s.get("firstEdit"))

            events = self.wait_for_log_event("run")
            types = [e[0] for e in events]
            self.assertEqual("init", types[0])
            self.assertIn("k", types)
            self.assertIn("p", types)
            self.assertIn("away", types)
            self.assertIn("back", types)
            typed = sum(e[2] for e in events if e[0] == "k") + sum(
                e[2] for e in events if e[0] == "big"
            )
            self.assertGreaterEqual(typed, len("hello world"))
            # The pasted text itself is never logged
            self.assertNotIn("pasted text 123", self.log_path.read_text())
            lines = self.read_log()
            self.assertEqual(task_id, lines[0]["task"])
            self.assertEqual(list(range(len(lines))), sorted(l["seq"] for l in lines))
            return editor

    def test_textarea_tracking(self):
        self.run_case(0, "cs-normal-editor textarea", "cs-normal-editor textarea")

    def test_ace_tracking(self):
        self.run_case(1, "cs-ace-editor .ace_editor", "cs-ace-editor textarea")

    def test_unsaved_summary_survives_reload(self):
        """The summary of a session reloaded without saving is sent with the next answer."""
        editor_css = "cs-normal-editor textarea"
        d, editor = self.open_doc(CS_DOC.format(mode=0), editor_css)
        task_id = f"{d.id}.t"
        prefix = f"csTrack_{self.test_user_1.id}_{task_id}_"
        self.clear_local_storage()
        self.refresh()
        editor = self.find_element_avoid_staleness(editor_css)
        time.sleep(1)

        # 1. Type without saving; leaving the page backs up the summary
        editor.click()
        ActionChains(self.drv).send_keys("lost text").perform()
        time.sleep(0.3)
        self.drv.execute_script("window.dispatchEvent(new Event('blur'));")
        self.assertEqual(1, len(self.local_storage_keys(prefix)))
        # Unsaved data of task t_2 must not be saved with t or removed
        other = prefix + "2_abc123"
        self.set_local_storage(
            other, {"exp": 10**13, "s": {"t": 1, "n": 1, "typed": 1}}
        )
        self.refresh()
        editor = self.find_element_avoid_staleness(editor_css)
        time.sleep(1)

        # 2. New page load: type and save -> answer has both sessions
        editor.click()
        ActionChains(self.drv).send_keys("saved").perform()
        time.sleep(0.3)
        self.click_save()
        answers = self.wait_for_answers(task_id, 1)
        summaries = answers[0].content_as_json["trackSummary"]
        self.assertEqual(2, len(summaries))
        s1, s2 = sorted(summaries.values(), key=lambda s: s["t"])
        self.assertGreaterEqual(s1["typed"], len("lost text"))
        self.assertGreaterEqual(s2["typed"], len("saved"))
        self.assertEqual([other], self.local_storage_keys(prefix))

    def test_expired_summaries_removed(self):
        """Expired summaries of any task are removed when a tracked task loads;
        a new summary expires STORAGE_MAX_AGE_MS (7 days) after its last update."""
        editor_css = "cs-normal-editor textarea"
        d, _ = self.open_doc(CS_DOC.format(mode=0), editor_css)
        uid = self.test_user_1.id
        prefix = f"csTrack_{uid}_{d.id}.t_"
        other_prefix = f"csTrack_{uid}_{d.id}.other_"
        self.clear_local_storage()
        self.drv.execute_script(
            """
            const s = {t: 1, n: 3, typed: 5};
            const now = Date.now();
            localStorage.setItem(arguments[0] + 'old', JSON.stringify({exp: now - 1000, s: s}));
            localStorage.setItem(arguments[0] + 'new', JSON.stringify({exp: now + 3600000, s: s}));
            localStorage.setItem(arguments[0] + 'bad', JSON.stringify(s));
            """,
            other_prefix,
        )
        self.refresh()
        editor = self.find_element_avoid_staleness(editor_css)
        time.sleep(1)
        self.assertEqual([other_prefix + "new"], self.local_storage_keys(other_prefix))

        editor.click()
        ActionChains(self.drv).send_keys("abc").perform()
        time.sleep(0.3)
        self.drv.execute_script("window.dispatchEvent(new Event('blur'));")
        keys = self.local_storage_keys(prefix)
        self.assertEqual(1, len(keys))
        left_ms = self.drv.execute_script(
            "return JSON.parse(localStorage.getItem(arguments[0])).exp - Date.now();",
            keys[0],
        )
        day_ms = 24 * 3600 * 1000
        self.assertAlmostEqual(7 * day_ms, left_ms, delta=60 * 1000)

    def test_saved_session_not_stored_again(self):
        """A saved session is backed up to localStorage again only after new edits."""
        editor_css = "cs-normal-editor textarea"
        d, editor = self.open_doc(CS_DOC.format(mode=0), editor_css)
        prefix = f"csTrack_{self.test_user_1.id}_{d.id}.t_"
        self.clear_local_storage()
        self.refresh()
        editor = self.find_element_avoid_staleness(editor_css)
        time.sleep(1)

        editor.click()
        ActionChains(self.drv).send_keys("saved").perform()
        time.sleep(0.3)
        self.click_save()
        self.wait_for_answers(f"{d.id}.t", 1)
        time.sleep(0.5)
        # Leaving the page flushes, but the session has no unsaved edits
        self.drv.execute_script(
            "window.dispatchEvent(new Event('blur')); window.dispatchEvent(new Event('focus'));"
        )
        self.assertEqual([], self.local_storage_keys(prefix))

        editor.click()
        ActionChains(self.drv).send_keys(" more").perform()
        time.sleep(0.3)
        self.drv.execute_script("window.dispatchEvent(new Event('blur'));")
        self.assertEqual(1, len(self.local_storage_keys(prefix)))

    def test_session_without_edits_not_stored(self):
        editor_css = "cs-normal-editor textarea"
        d, _ = self.open_doc(CS_DOC.format(mode=0), editor_css)
        prefix = f"csTrack_{self.test_user_1.id}_{d.id}.t_"
        self.clear_local_storage()
        self.drv.execute_script(
            "window.dispatchEvent(new Event('blur')); window.dispatchEvent(new Event('focus'));"
        )
        self.assertEqual([], self.local_storage_keys(prefix))

    def test_reset_and_load_not_counted_as_typing(self):
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            self.login_browser_quick_test1()
            self.login_test1()
            d = self.create_doc(
                initial_par=CS_DOC.format(mode=1).replace(
                    "track: true", "track: true\nbyCode: |!!\nsome initial code\n!!"
                )
            )
            self.goto_document(d)
            self.find_element_avoid_staleness("cs-ace-editor .ace_editor")
            time.sleep(1)
            self.click_save()
            events = self.wait_for_log_event("run")
            self.assertNotIn("k", [e[0] for e in events])
            self.assertNotIn("big", [e[0] for e in events])
            init = events[0]
            self.assertEqual("init", init[0])
            self.assertEqual(len("some initial code\n"), init[2])

    def open_doc(self, markup: str, editor_css: str):
        self.login_browser_quick_test1()
        self.login_test1()
        d = self.create_doc(initial_par=markup)
        self.goto_document(d)
        editor = self.find_element_avoid_staleness(editor_css)
        time.sleep(1)
        return d, editor

    def test_ace_paste_with_crlf_counted_once(self):
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            _, editor = self.open_doc(
                CS_DOC.format(mode=1), "cs-ace-editor .ace_editor"
            )
            editor.click()
            text = "def f(x):\r\n    return x * 2\r\nprint(f(21))"
            self.dispatch_paste("cs-ace-editor textarea", text)
            time.sleep(0.3)
            self.click_save()
            events = self.wait_for_log_event("run")
            pastes = [e for e in events if e[0] == "p"]
            self.assertEqual(1, len(pastes))
            self.assertEqual(len(text.replace("\r\n", "\n")), pastes[0][2])
            self.assertNotIn("big", [e[0] for e in events])

    def test_ace_undo_redo_not_counted_as_typing(self):
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            d, editor = self.open_doc(
                CS_DOC.format(mode=1), "cs-ace-editor .ace_editor"
            )
            editor.click()
            pasted = "a pasted line that is long enough"
            self.dispatch_paste("cs-ace-editor textarea", pasted)
            time.sleep(0.3)
            undo = (
                ActionChains(self.drv)
                .key_down(Keys.CONTROL)
                .send_keys("z")
                .key_up(Keys.CONTROL)
            )
            undo.perform()
            time.sleep(0.3)
            ActionChains(self.drv).key_down(Keys.CONTROL).key_down(
                Keys.SHIFT
            ).send_keys("z").key_up(Keys.SHIFT).key_up(Keys.CONTROL).perform()
            time.sleep(0.3)
            self.click_save()
            events = self.wait_for_log_event("run")
            types = [e[0] for e in events]
            self.assertEqual(["init", "p", "u", "r", "run"], types)
            self.assertEqual([0, len(pasted)], events[2][2:])
            self.assertEqual([len(pasted), 0], events[3][2:])
            s = next(
                iter(
                    self.wait_for_answers(f"{d.id}.t", 1)[0]
                    .content_as_json["trackSummary"]
                    .values()
                )
            )
            self.assertEqual(
                (0, 0, 0, 2), (s["typed"], s["deleted"], s["big"], s["undo"])
            )

    def test_undo_link_is_tracked(self):
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            markup = CS_DOC.format(mode=0).replace(
                "track: true", "track: true\nundo:\n  button: Undo"
            )
            d, editor = self.open_doc(markup, "cs-normal-editor textarea")
            editor.send_keys("abc")
            self.click_save()
            self.wait_for_answers(f"{d.id}.t", 1)
            editor.send_keys("defgh")
            time.sleep(0.3)
            self.find_element(xpath="//cs-runner//a[contains(., 'Undo')]").click()
            time.sleep(0.3)
            self.assertEqual("abc", editor.get_attribute("value"))
            editor.send_keys("x")
            self.click_save()
            answers = self.wait_for_answers(f"{d.id}.t", 2)
            reverts = [e for e in self.wait_for_log_event("revert") if e[0] == "revert"]
            self.assertEqual([[len("abcdefgh"), len("abc")]], [e[2:] for e in reverts])
            s = next(iter(answers[0].content_as_json["trackSummary"].values()))
            self.assertEqual(1, s["undo"])

    def test_no_tracking_when_disabled(self):
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            self.login_browser_quick_test1()
            self.login_test1()
            d = self.create_doc(
                initial_par=CS_DOC.format(mode=0).replace("track: true", "")
            )
            task_id = f"{d.id}.t"
            self.goto_document(d)
            self.find_element_avoid_staleness("cs-normal-editor textarea").send_keys(
                "abc"
            )
            self.click_save()
            answers = self.wait_for_answers(task_id, 1)
            self.assertNotIn("trackSummary", answers[0].content_as_json)
            time.sleep(2)
            self.assertEqual([], self.read_log())
