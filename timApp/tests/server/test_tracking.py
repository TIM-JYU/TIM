"""Server tests for answer tracking:

- /saveEditSteps route (csplugin edit tracking log file)
- imagex markup option `track` (drag tracking sessions stored in the answer)
- quantumCircuit markup option `track` (circuit tracking sessions stored in the answer)
- csplugin markup option `track` (edit tracking summary stored in the answer)
"""

import json
from pathlib import Path

from timApp.auth.accesstype import AccessType
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.tim_app import app

LOG_NAME = "test_edit_track.log"


def session(sid: str, t: float, n_events: int, init=None) -> dict:
    return {
        "id": sid,
        "t": t,
        "init": init or [],
        "e": [["a", 10 + i, 10, 1.0] for i in range(n_events)],
    }


class TrackEventsRouteTest(TimRouteTest):
    def setUp(self):
        super().setUp()
        self.log_path = Path(app.config["FILES_PATH"]) / LOG_NAME
        self.log_path.unlink(missing_ok=True)

    def tearDown(self):
        self.log_path.unlink(missing_ok=True)
        super().tearDown()

    def post_events(self, ev: list, **kwargs):
        return self.json_post(
            "/saveEditSteps",
            {"task": "1.t", "sid": "abc123", "seq": 0, "t0": 1762700000.3, "ev": ev}
            | kwargs,
        )

    def read_log(self) -> list[dict]:
        if not self.log_path.exists():
            return []
        return [json.loads(l) for l in self.log_path.read_text().splitlines()]

    def test_disabled_by_default(self):
        self.login_test1()
        with self.temp_config({"EDIT_TRACK_LOG_FILE": None}):
            self.post_events([["k", 1.0, 5, 0]])
        self.assertEqual([], self.read_log())

    def test_logs_batch(self):
        self.login_test1()
        ev = [
            ["init", 0, 0, "811c9dc5"],
            ["k", 2.5, 12, 1],
            ["p", 0.4, 30, "deadbeef"],
            ["away", 3.0],
        ]
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            self.post_events(ev)
            self.post_events([["back", 20.1]], seq=1)
        lines = self.read_log()
        self.assertEqual(2, len(lines))
        first = lines[0]
        self.assertEqual(self.test_user_1.name, first["user"])
        self.assertEqual(self.test_user_1.id, first["uid"])
        self.assertEqual("1.t", first["task"])
        self.assertEqual("abc123", first["sid"])
        self.assertEqual(0, first["seq"])
        self.assertEqual(1762700000.3, first["t0"])
        self.assertEqual(ev, first["ev"])
        self.assertIn("time", first)
        self.assertEqual(1, lines[1]["seq"])

    def test_seq_is_optional(self):
        self.login_test1()
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            self.json_post(
                "/saveEditSteps",
                {"task": "1.t", "sid": "s", "t0": 1, "ev": [["u", 0.1]]},
            )
        self.assertEqual(0, self.read_log()[0]["seq"])

    def test_anonymous_not_logged(self):
        self.logout()
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            self.post_events([["k", 1.0, 5, 0]])
        self.assertEqual([], self.read_log())

    def test_too_many_events_ignored(self):
        self.login_test1()
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            self.post_events([["k", 0.1, 1, 0]] * 2001)
            self.post_events([["k", 0.1, 1, 0]] * 2000)
        lines = self.read_log()
        self.assertEqual(1, len(lines))
        self.assertEqual(2000, len(lines[0]["ev"]))

    def test_missing_fields_rejected(self):
        self.login_test1()
        with self.temp_config({"EDIT_TRACK_LOG_FILE": LOG_NAME}):
            self.json_post(
                "/saveEditSteps", {"task": "1.t", "ev": []}, expect_status=422
            )
        self.assertEqual([], self.read_log())


class ImagexTrackTest(TimRouteTest):
    MARKUP = """
``` {{#t plugin="imagex"}}
track: {track}
objects:
  - id: apple
    type: rectangle
    position: [10, 10]
    size: [20, 20]
targets:
  - id: box
    type: rectangle
    position: [100, 100]
    size: [50, 50]
    points:
      apple: 1
```"""

    def setUp(self):
        super().setUp()
        self.wait_for_url("http://imagex:5000/reqs")
        self.login_test1()

    def answer(self, d, track=None, x=10, y=10):
        inp = {"drags": [{"did": "obj1", "id": "apple", "position": [x, y]}]}
        if track is not None:
            inp["track"] = track
        return self.post_answer("imagex", f"{d.id}.t", user_input=inp)

    def latest(self, d) -> dict:
        return (
            self.test_user_1.get_answers_for_task(f"{d.id}.t").first().content_as_json
        )

    def test_track_saved_and_merged(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))

        s1 = session("s1", 100, 2)
        self.answer(d, [s1], x=11)
        self.assertEqual([s1], self.latest(d)["track"])

        # Second window saves: knows only its own session -> union with previous answer
        s2 = session("s2", 50, 1, init=[["apple", 11, 10]])
        self.answer(d, [s2], x=12)
        self.assertEqual([s2, s1], self.latest(d)["track"])  # sorted by t

        # First window saves again with more events in s1 and a stale copy of nothing else
        s1_longer = session("s1", 100, 5)
        self.answer(d, [s1_longer], x=13)
        self.assertEqual([s2, s1_longer], self.latest(d)["track"])

        # A stale, shorter copy never overwrites a longer one
        self.answer(d, [session("s1", 100, 1)], x=14)
        self.assertEqual([s2, s1_longer], self.latest(d)["track"])

    def test_stale_window_keeps_sessions_saved_by_another_window(self):
        """A window that still has an older answer selected (answer_id) must not drop
        what another window saved after it was loaded."""
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        task = f"{d.id}.t"

        def answer_from(answer_id: int, track: list, x: int):
            inp = {
                "drags": [{"did": "obj1", "id": "apple", "position": [x, 10]}],
                "track": track,
            }
            return self.post_answer("imagex", task, user_input=inp, answer_id=answer_id)

        s1 = session("s1", 100, 2)
        first = self.answer(d, [s1], x=11)["savedNew"]
        # Window 2 (loaded with the first answer) saves its own session.
        s2 = session("s2", 200, 3)
        answer_from(first, [s1, s2], x=12)
        self.assertEqual([s1, s2], self.latest(d)["track"])
        # Window 1 still has the first answer selected and knows nothing about s2.
        s1_longer = session("s1", 100, 5)
        answer_from(first, [s1_longer], x=13)
        self.assertEqual([s1_longer, s2], self.latest(d)["track"])
        # A stale window whose board equals the answer it has selected, but not the
        # newest answer, creates a new answer and its log is kept.
        s3 = session("s3", 300, 1)
        r = answer_from(first, [s1, s3], x=11)
        self.assertIsNotNone(r["savedNew"])
        self.assertEqual([s1_longer, s2, s3], self.latest(d)["track"])

    def answer_from_selected(self, d, answer_id: int, x=10, **kwargs):
        return self.post_answer(
            "imagex",
            f"{d.id}.t",
            user_input={"drags": [{"did": "obj1", "id": "apple", "position": [x, 10]}]},
            answer_id=answer_id,
            **kwargs,
        )

    def test_other_users_answer_rejected(self):
        """Selecting another user's answer (abData.answer_id) would merge their drag log
        into this user's new answer, so it is rejected."""
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        self.test_user_2.grant_access(d, AccessType.view)
        db.session.commit()
        victim = session("victim", 100, 2, init=[["apple", 10, 10]])
        victim_id = self.answer(d, [victim], x=77)["savedNew"]
        victim_content = self.test_user_1.get_answers_for_task(f"{d.id}.t").first()
        victim_content = victim_content.content

        self.login_test2()
        own = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        for doc in (d, own):  # the same task, and the user's own task elsewhere
            self.answer_from_selected(
                doc,
                victim_id,
                expect_status=400,
                expect_content="The selected answer is not your answer to this task.",
            )
            self.assertEqual(
                0, self.test_user_2.get_answers_for_task(f"{doc.id}.t").count()
            )
        self.assertEqual(
            victim_content,
            self.test_user_1.get_answers_for_task(f"{d.id}.t").first().content,
        )

    def test_own_answer_to_other_task_rejected(self):
        d1 = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        d2 = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        a1 = self.answer(d1, [session("s1", 100, 2)], x=11)["savedNew"]
        self.answer_from_selected(d2, a1, expect_status=400)
        self.assertEqual(0, self.test_user_1.get_answers_for_task(f"{d2.id}.t").count())

    def test_group_answer_accepted(self):
        """A group member may continue from an answer saved for the whole group."""
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        self.test_user_2.grant_access(d, AccessType.view)
        db.session.commit()
        self.login_test2(add=True)  # test1 and test2 answer together
        s1 = session("s1", 100, 2)
        group_id = self.answer(d, [s1], x=11)["savedNew"]
        self.login_test2(force=True)
        self.answer_from_selected(d, group_id, x=12)
        latest = self.test_user_2.get_answers_for_task(f"{d.id}.t").first()
        self.assertEqual([s1], latest.content_as_json["track"])

    def test_other_users_answer_allowed_without_track(self):
        """Other imagex tasks keep their old behaviour (for now)."""
        d = self.create_doc(initial_par=self.MARKUP.format(track="false"))
        other_id = self.answer(d, x=11)["savedNew"]
        self.test_user_2.grant_access(d, AccessType.view)
        db.session.commit()
        self.login_test2()
        self.answer_from_selected(d, other_id, x=12)
        self.assertEqual(1, self.test_user_2.get_answers_for_task(f"{d.id}.t").count())

    def test_unchanged_board_creates_no_new_answer(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        s1 = session("s1", 100, 2)
        self.answer(d, [s1], x=11)
        # Same board, longer log (e.g. another save marker) -> redundant, log not updated
        r = self.answer(d, [session("s1", 100, 3)], x=11)
        self.assertIsNone(r["savedNew"])
        answers = self.test_user_1.get_answers_for_task(f"{d.id}.t").all()
        self.assertEqual(1, len(answers))
        self.assertEqual([s1], answers[0].content_as_json["track"])
        # Changed board -> new answer with the longer log
        s1_longer = session("s1", 100, 4)
        r = self.answer(d, [s1_longer], x=12)
        self.assertIsNotNone(r["savedNew"])
        self.assertEqual([s1_longer], self.latest(d)["track"])

    def test_track_kept_when_input_missing(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        s1 = session("s1", 100, 2)
        self.answer(d, [s1], x=11)
        self.answer(d, None, x=12)
        self.assertEqual([s1], self.latest(d)["track"])

    def test_invalid_track_entries_dropped(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        s1 = session("s1", 100, 1)
        self.answer(d, [s1, "x", {"id": 5}, ["a", 1, 2, 3]], x=11)
        self.assertEqual([s1], self.latest(d)["track"])
        self.answer(d, "not a list", x=12)
        self.assertEqual([s1], self.latest(d)["track"])

    def test_track_disabled(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="false"))
        self.answer(d, [session("s1", 100, 2)])
        self.assertNotIn("track", self.latest(d))

    def test_track_missing_from_markup(self):
        d = self.create_doc(
            initial_par=self.MARKUP.format(track="true").replace("track: true\n", "")
        )
        self.answer(d, [session("s1", 100, 2)])
        self.assertNotIn("track", self.latest(d))

    def test_points_unaffected(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        r = self.answer(d, [session("s1", 100, 1)], x=110, y=110)
        self.assertEqual(
            1, self.test_user_1.get_answers_for_task(f"{d.id}.t").first().points
        )
        self.assertEqual("saved", r["web"]["result"])


def gate_session(sid: str, t: float, n_events: int) -> dict:
    return {
        "id": sid,
        "t": t,
        "init": {"cells": [[0, 0, "H"]], "qubits": [[0, 0], [1, 0]]},
        "e": [["add", "X", 1, i % 5, i / 10] for i in range(n_events)],
    }


class QuantumCircuitTrackTest(TimRouteTest):
    MARKUP = """
``` {{#t plugin="quantumCircuit"}}
track: {track}
nQubits: 2
nMoments: 5
modelCircuit:
  - name: X
    target: 0
    time: 0
```"""

    def setUp(self):
        super().setUp()
        self.login_test1()

    def answer(self, d, track=None, time=0, name="H", user_input=(0, 0), **kwargs):
        """Answers with a circuit that has one gate at the given time."""
        gate = {
            "name": name,
            "target": 0,
            "time": time,
            "editable": True,
            "controls": [],
            "antiControls": [],
        }
        inp = {
            "userCircuit": [gate],
            "userInput": list(user_input),
            "customGates": [],
            "measurements": 0,
        }
        if track is not None:
            inp["track"] = track
        return self.post_answer("quantumCircuit", f"{d.id}.t", user_input=inp, **kwargs)

    def answers(self, d, user=None) -> list:
        user = user or self.test_user_1
        return user.get_answers_for_task(f"{d.id}.t").all()

    def latest(self, d) -> dict:
        return self.answers(d)[0].content_as_json

    def test_track_saved_and_merged(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        # The answer is wrong (web.error is set), but it is stored with its log.
        s1 = gate_session("s1", 100, 2)
        r = self.answer(d, [s1], time=1)
        self.assertIn("answer-incorrect", r["web"]["error"])
        self.assertIsNotNone(r["savedNew"])
        self.assertEqual([s1], self.latest(d)["track"])

        # Another window knows only its own session, and s1 is not overwritten
        # by a shorter copy.
        s2 = gate_session("s2", 50, 1)
        self.answer(d, [s2, gate_session("s1", 100, 1)], time=2)
        self.assertEqual([s2, s1], self.latest(d)["track"])  # sorted by t

        # Log missing or partly invalid
        self.answer(d, time=3)
        self.assertEqual([s2, s1], self.latest(d)["track"])
        self.answer(d, ["x", {"id": 5}, None], time=4)
        self.assertEqual([s2, s1], self.latest(d)["track"])

    def test_stale_window_keeps_sessions_saved_by_another_window(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        s1 = gate_session("s1", 100, 2)
        first = self.answer(d, [s1], time=1)["savedNew"]
        s2 = gate_session("s2", 200, 3)
        self.answer(d, [s1, s2], time=2, answer_id=first)
        # This window still has the first answer selected and knows nothing about s2.
        s1_longer = gate_session("s1", 100, 5)
        self.answer(d, [s1_longer], time=3, answer_id=first)
        self.assertEqual([s1_longer, s2], self.latest(d)["track"])

    def test_unchanged_circuit_creates_no_new_answer(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        s1 = gate_session("s1", 100, 2)
        self.answer(d, [s1], time=1)
        s1_longer = gate_session("s1", 100, 3)
        self.assertIsNone(self.answer(d, [s1_longer], time=1)["savedNew"])
        self.assertEqual(1, len(self.answers(d)))
        self.assertEqual([s1], self.latest(d)["track"])
        # A change in only the input values is a change too
        r = self.answer(d, [s1_longer], time=1, user_input=(0, 1))
        self.assertIsNotNone(r["savedNew"])
        self.assertEqual([s1_longer], self.latest(d)["track"])

    def test_other_users_answer_rejected(self):
        """Another user's gate log must not be merged into this user's answer."""
        # quantumCircuit accepts also a quoted "true".
        for track in ("true", '"true"'):
            with self.subTest(track=track):
                self.login_test1()
                d = self.create_doc(initial_par=self.MARKUP.format(track=track))
                self.test_user_2.grant_access(d, AccessType.view)
                db.session.commit()
                other_id = self.answer(d, [gate_session("s1", 100, 2)])["savedNew"]
                self.assertIn("track", self.latest(d))
                self.login_test2()
                self.answer(
                    d,
                    time=1,
                    answer_id=other_id,
                    expect_status=400,
                    expect_content="The selected answer is not your answer to this task.",
                )
                self.assertEqual([], self.answers(d, self.test_user_2))

    def test_track_disabled(self):
        for markup in (
            self.MARKUP.format(track="false"),
            self.MARKUP.format(track="true").replace("track: true\n", ""),
        ):
            d = self.create_doc(initial_par=markup)
            self.answer(d, [gate_session("s1", 100, 2)])
            self.assertEqual({"userCircuit", "userInput"}, set(self.latest(d)))

    def test_points_unaffected(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        r = self.answer(d, [gate_session("s1", 100, 1)], name="X")
        self.assertEqual("correct", r["web"]["result"])
        self.assertEqual(1, self.answers(d)[0].points)

    def test_too_large_log_is_trimmed(self):
        """One long session is continued over several answers."""
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        max_size = 1500
        counts = [20, 40, 60, 80, 100]
        with self.temp_config({"MAX_ANSWER_CONTENT_SIZE": max_size}):
            for i, n in enumerate(counts):
                r = self.answer(d, [gate_session("s1", 100, n)], time=i)
                self.assertIsNotNone(r["savedNew"])
            # Saving the same circuit again doesn't create a new answer.
            r = self.answer(d, [gate_session("s1", 100, 101)], time=len(counts) - 1)
            self.assertIsNone(r["savedNew"])

        answers = list(reversed(self.answers(d)))
        self.assertEqual(len(counts), len(answers))
        # The answers together have all events: each event is either in the answer
        # or in an earlier one, at the same index of the session.
        combined = {}
        for a, n in zip(answers, counts):
            self.assertLessEqual(len(a.content), max_size)
            [s] = a.content_as_json["track"]
            first = s.get("dropped", 0)
            self.assertEqual(n, first + len(s["e"]))
            for i, e in enumerate(s["e"], start=first):
                # dt of the first remaining event is counted from session start.
                if i > first or first == 0:
                    combined[i] = e
        self.assertGreater(first, 0)
        self.assertEqual(
            gate_session("s1", 100, 100)["e"], [e for _, e in sorted(combined.items())]
        )


class CsPluginTrackTest(TimRouteTest):
    MARKUP = """
``` {{#t plugin="csPlugin"}}
type: text
track: {track}
```"""

    def setUp(self):
        super().setUp()
        self.wait_for_url("http://csplugin:5000/cs/reqs")
        self.login_test1()

    def answer(self, d, code: str, summary=None):
        inp = {"usercode": code, "type": "text"}
        if summary is not None:
            inp["trackSummary"] = summary
        return self.post_answer("csPlugin", f"{d.id}.t", user_input=inp)

    def answers(self, d):
        return self.test_user_1.get_answers_for_task(f"{d.id}.t").all()

    def test_summary_saved_and_merged(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        a = {"s1": {"t": 100, "n": 3, "typed": 5, "paste": 0}}
        self.answer(d, "hello", a)
        self.assertEqual(a, self.answers(d)[0].content_as_json["trackSummary"])

        # New session from another page load + longer copy of s1
        b = {
            "s1": {"t": 100, "n": 6, "typed": 9, "paste": 1},
            "s2": {"t": 200, "n": 2, "typed": 3, "paste": 0},
        }
        self.answer(d, "hello world", b)
        self.assertEqual(b, self.answers(d)[0].content_as_json["trackSummary"])

        # A window that only knows s2 doesn't drop s1
        self.answer(d, "hello world!", {"s2": {"t": 200, "n": 4, "typed": 4}})
        merged = self.answers(d)[0].content_as_json["trackSummary"]
        self.assertEqual(b["s1"], merged["s1"])
        self.assertEqual(4, merged["s2"]["n"])

    def test_stale_window_keeps_summaries_saved_by_another_window(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        task = f"{d.id}.t"

        def answer_from(answer_id: int, code: str, summary: dict):
            inp = {"usercode": code, "type": "text", "trackSummary": summary}
            return self.post_answer(
                "csPlugin", task, user_input=inp, answer_id=answer_id
            )

        s1 = {"t": 100, "n": 3, "typed": 5}
        first = self.answer(d, "a", {"s1": s1})["savedNew"]
        s2 = {"t": 200, "n": 2, "typed": 3}
        answer_from(first, "ab", {"s2": s2})
        # The first window still has the first answer selected and doesn't know s2.
        s1_longer = {"t": 100, "n": 7, "typed": 9}
        answer_from(first, "abc", {"s1": s1_longer})
        self.assertEqual(
            {"s1": s1_longer, "s2": s2},
            self.answers(d)[0].content_as_json["trackSummary"],
        )

    def test_unchanged_code_creates_no_new_answer(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        a = {"s1": {"t": 100, "n": 3, "typed": 5}}
        self.answer(d, "hello", a)
        self.assertEqual(1, len(self.answers(d)))
        # Same code, newer summary -> summary not updated, answer is redundant
        self.answer(d, "hello", {"s1": {"t": 100, "n": 9, "typed": 5, "away": 2}})
        answers = self.answers(d)
        self.assertEqual(1, len(answers))
        self.assertEqual(a, answers[0].content_as_json["trackSummary"])
        # Changed code -> new answer with the newer summary
        self.answer(d, "hello2", {"s1": {"t": 100, "n": 10, "typed": 6}})
        answers = self.answers(d)
        self.assertEqual(2, len(answers))
        self.assertEqual(10, answers[0].content_as_json["trackSummary"]["s1"]["n"])

    def test_summary_kept_when_input_missing(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        a = {"s1": {"t": 100, "n": 3}}
        self.answer(d, "one", a)
        self.answer(d, "two")
        self.assertEqual(a, self.answers(d)[0].content_as_json["trackSummary"])

    def test_track_disabled(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="false"))
        self.answer(d, "hello", {"s1": {"t": 100, "n": 3}})
        self.assertNotIn("trackSummary", self.answers(d)[0].content_as_json)

    def test_invalid_summary_ignored(self):
        d = self.create_doc(initial_par=self.MARKUP.format(track="true"))
        self.answer(d, "hello", "garbage")
        self.assertNotIn("trackSummary", self.answers(d)[0].content_as_json)
        self.answer(d, "hello2", {"s1": "x", "s2": {"t": 1, "n": 1}})
        self.assertEqual(
            {"s2": {"t": 1, "n": 1}},
            self.answers(d)[0].content_as_json["trackSummary"],
        )
