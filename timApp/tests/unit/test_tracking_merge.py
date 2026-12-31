"""Unit tests for merging and trimming tracking data (markup option `track`)."""

import json
import random
from copy import deepcopy
from unittest import TestCase

from timApp.modules.cs.cs_utils import merge_track_summaries
from timApp.modules.imagex.track_utils import event_count, merge_track_sessions
from timApp.plugin.quantum_circuit.track_log import trim_track_log


def session(sid: str, t: float, n_events: int, init=None) -> dict:
    return {
        "id": sid,
        "t": t,
        "init": init or [],
        "e": [["apple", i, i, 1.0] for i in range(n_events)],
    }


class TestMergeTrackSessions(TestCase):
    def test_empty_and_missing(self):
        self.assertEqual([], merge_track_sessions())
        self.assertEqual([], merge_track_sessions(None, None))
        self.assertEqual([], merge_track_sessions([], []))
        self.assertEqual([], merge_track_sessions("garbage", {"a": 1}, 5))

    def test_single_log_passes_through(self):
        log = [session("a", 100, 2)]
        self.assertEqual(log, merge_track_sessions(log))

    def test_union_of_different_sessions(self):
        a = session("a", 100, 2)
        b = session("b", 200, 3)
        self.assertEqual([a, b], merge_track_sessions([a], [b]))

    def test_sorted_by_start_time(self):
        a = session("a", 300, 1)
        b = session("b", 100, 1)
        c = session("c", 200.5, 1)
        merged = merge_track_sessions([a, b], [c])
        self.assertEqual(["b", "c", "a"], [s["id"] for s in merged])

    def test_duplicate_keeps_longer(self):
        short = session("a", 100, 2)
        long = session("a", 100, 5)
        self.assertEqual([long], merge_track_sessions([short], [long]))
        self.assertEqual([long], merge_track_sessions([long], [short]))

    def test_duplicate_equal_length_keeps_first(self):
        first = session("a", 100, 2, init=[["x", 1, 1]])
        second = session("a", 100, 2, init=[["y", 2, 2]])
        self.assertEqual([first], merge_track_sessions([first], [second]))

    def test_two_windows_saved_in_turn(self):
        """Window B saves first, then window A saves without knowing B's later moves."""
        prev_answer = [session("old", 50, 4), session("B", 200, 3)]
        from_window_a = [
            session("old", 50, 4),
            session("A", 190, 6),
            session("B", 200, 1),
        ]
        merged = merge_track_sessions(prev_answer, from_window_a)
        self.assertEqual(["old", "A", "B"], [s["id"] for s in merged])
        self.assertEqual(3, len(merged[2]["e"]))  # B's longer copy kept

    def test_invalid_entries_dropped(self):
        good = session("a", 100, 1)
        bad = [
            "x",
            None,
            {"id": 1, "t": 1, "e": []},  # id not a string
            {"id": "b", "t": "1", "e": []},  # t not a number
            {"id": "c", "t": True, "e": []},  # bool is not a time
            {"id": "d", "t": 1, "e": "nope"},  # e not a list
            {"id": "e", "t": 1},  # e missing
            ["a", 1, 2, 3],  # old flat format entry
        ]
        self.assertEqual([good], merge_track_sessions([good, *bad]))

    def test_dropped_events_are_counted(self):
        """A trimmed copy has fewer events left, but it must win an older full copy."""
        old = session("a", 100, 5)
        trimmed = session("a", 100, 3) | {"dropped": 7}
        self.assertEqual([trimmed], merge_track_sessions([old], [trimmed]))
        self.assertEqual([trimmed], merge_track_sessions([trimmed], [old]))
        # The same events: the copy with more of them left is kept
        full = session("a", 100, 10)
        self.assertEqual([full], merge_track_sessions([trimmed], [full]))
        self.assertEqual([full], merge_track_sessions([full], [trimmed]))


def quantum_session(rnd: random.Random, sid: str, t: float, n: int) -> dict:
    """Random session in the format of quantumCircuit."""

    def cell() -> list:
        gate = rnd.choice(["H", "X", "G2", "G3", None])
        return [rnd.randrange(5), rnd.randrange(4), gate]

    def event() -> list | dict:
        dt = rnd.randrange(50) / 10
        # Changes in other cells are listed only if there are any.
        others = rnd.choice([[], [[cell()]], [[cell(), cell()]]])
        qubit = [rnd.randrange(3), rnd.randrange(2)]
        gate = rnd.choice(["X", "G2", "G3"])
        match rnd.randrange(6):
            case 0:
                return {"type": "save", "dt": dt}
            case 1:
                return {"type": "reset", "dt": dt, "cells": [cell()], "qubits": [qubit]}
            case 2:
                return ["toggle", *qubit, dt]
            case 3:
                return ["add", gate, *cell()[:2], *others, dt]
            case 4:
                return ["remove", gate, *cell()[:2], *others, dt]
        return ["move", gate, *cell()[:2], *cell()[:2], *others, dt]

    init = {
        "cells": [[0, 0, "H"], [1, 1, "G3"]],
        "qubits": [[0, 0], [1, 0], [2, 1]],
    }
    sizes = {"G2": 2, "G3": 3}
    events = [event() for _ in range(n)]
    return {"id": sid, "t": t, "init": init, "sizes": sizes, "e": events}


def replay(s: dict) -> list[tuple[float, dict]]:
    """Time and state after each event of a session. Independent of track_log.py."""
    state: dict = {}

    sizes = s["sizes"]

    def set_cells(cells: list):
        for q, t, *content in cells:
            state[(q, t)] = None if content == [None] else content
            if len(content) == 1:
                for i in range(1, sizes.get(content[0], 1)):
                    state[(q + i, t)] = [content[0], q]

    def set_qubits(qubits: list):
        for q, value in qubits:
            state[q] = value

    set_cells(s["init"]["cells"])
    set_qubits(s["init"]["qubits"])
    time = s["t"]
    res = []
    for e in s["e"]:
        if isinstance(e, dict):
            time += e["dt"]
            set_cells(e.get("cells", []))
            set_qubits(e.get("qubits", []))
        elif e[0] == "toggle":
            time += e[-1]
            set_qubits([e[1:3]])
        else:
            action, gate, *pos, dt = e
            time += dt
            others = pos.pop() if isinstance(pos[-1], list) else []
            if action != "add":
                for i in range(sizes.get(gate, 1)):
                    state[(pos[0] + i, pos[1])] = None
            if action != "remove":
                set_cells([[*pos[-2:], gate]])
            set_cells(others)
        res.append((round(time, 1), {k: v for k, v in state.items() if v is not None}))
    return res


class TestTrimTrackLog(TestCase):
    def test_not_trimmed_if_fits(self):
        answer = {"x": 1, "track": [session("a", 100, 5)]}
        original = deepcopy(answer)
        self.assertEqual(0, trim_track_log(answer, len(json.dumps(answer))))
        self.assertEqual(original, answer)
        no_log = {"x": "a" * 100}
        self.assertEqual(0, trim_track_log(no_log, 10))
        self.assertEqual({"x": "a" * 100}, no_log)

    def test_trimmed_log_is_the_end_of_the_full_log(self):
        """The newest events of all sessions remain, with their times and states."""
        rnd = random.Random(1)
        for _ in range(100):
            # Sessions overlap in time, as when several windows are open.
            log = [
                quantum_session(rnd, sid, 100.0 + rnd.randrange(300) / 10, 40)
                for sid in ("s1", "s2", "s3")
            ]
            full = {s["id"]: replay(s) for s in log}
            answer = {"x": 1, "track": deepcopy(log)}
            max_len = rnd.randrange(1500, len(json.dumps(answer)))
            dropped = trim_track_log(answer, max_len)

            self.assertLessEqual(len(json.dumps(answer)), max_len)
            self.assertEqual(3, len(answer["track"]))
            self.assertEqual(
                dropped,
                sum(s["dropped"] for s in answer["track"] if "dropped" in s),
            )
            kept_times, dropped_times = [], []
            for s in answer["track"]:
                self.assertEqual(40, event_count(s))
                n = s.get("dropped", 0)
                dropped_times += [time for time, _ in full[s["id"]][:n]]
                if not s["e"]:
                    self.assertNotIn("init", s)
                    continue
                self.assertEqual(full[s["id"]][n:], replay(s))
                kept_times += [time for time, _ in full[s["id"]][n:]]
            self.assertLessEqual(max(dropped_times), min(kept_times) + 0.05)

            # An already trimmed log can be trimmed again.
            if trim_track_log(answer, max_len - 100):
                for s in answer["track"]:
                    self.assertEqual(40, event_count(s))
                    if s["e"]:
                        n = s.get("dropped", 0)
                        self.assertEqual(full[s["id"]][n:], replay(s))

    def test_answer_too_large_without_log(self):
        answer = {"x": "a" * 1000, "track": [session("a", 100, 5)]}
        self.assertEqual(5, trim_track_log(answer, 1000))
        self.assertEqual({"x": "a" * 1000}, answer)

    def test_invalid_data_does_not_prevent_trimming(self):
        junk = [None, 5, "x", [], [[1], 2, 3, 4], ["a", 1, 2, "x"], {"dt": None}]
        junk += [{"cells": 5, "qubits": [None, [[]]], "dt": "x"}]
        junk += [
            ["add"],
            ["add", [], {}, None, 1],
            ["move", "H", 0, 0, 1],
            ["toggle", [], 1, 1],
        ]
        junk += [["remove", "H", 0, 0, "x", 1], ["add", "H", 0, 0, [None, [[]]], 1]]
        for init in (
            None,
            5,
            [None, ["a"]],
            {},
            {"cells": [None, [0, 0]], "qubits": 1},
        ):
            for size in range(0, 400, 10):
                sizes = [None, 5, {"H": 10**9, "a": "x"}, {"H": [], "add": -1}]
                s = {"id": "a", "t": 1, "init": init, "e": junk * 3}
                s["sizes"] = sizes[size // 10 % 4]
                answer = {"track": [s]}
                trim_track_log(answer, size)
                self.assertLessEqual(len(json.dumps(answer)), max(size, 2))


class TestMergeTrackSummaries(TestCase):
    def test_empty_and_missing(self):
        self.assertEqual({}, merge_track_summaries())
        self.assertEqual({}, merge_track_summaries(None, None))
        self.assertEqual({}, merge_track_summaries({}, "x", [1, 2]))

    def test_union(self):
        a = {"s1": {"t": 1, "n": 3, "paste": 1}}
        b = {"s2": {"t": 2, "n": 5, "paste": 0}}
        self.assertEqual({**a, **b}, merge_track_summaries(a, b))

    def test_duplicate_keeps_more_events(self):
        old = {"s1": {"t": 1, "n": 3, "typed": 10}}
        new = {"s1": {"t": 1, "n": 7, "typed": 40}}
        self.assertEqual(new, merge_track_summaries(old, new))
        self.assertEqual(new, merge_track_summaries(new, old))

    def test_previous_kept_when_no_new(self):
        old = {"s1": {"t": 1, "n": 3}}
        self.assertEqual(old, merge_track_summaries(old, None))

    def test_invalid_entries_dropped(self):
        good = {"s1": {"t": 1, "n": 2}}
        bad = {"s2": "x", "s3": None, "s4": {"t": 1, "n": "many"}}
        self.assertEqual(good, merge_track_summaries({**good, **bad}))
