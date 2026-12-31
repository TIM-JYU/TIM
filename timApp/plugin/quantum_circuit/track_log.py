"""Trimming of the circuit tracking log of quantumCircuit (markup option "track").

The log is saved with the answer. It is a list of sessions, one per page load; see
quantum-tracker.ts for the format.
"""

import json
from typing import Any

from timApp.modules.imagex.track_utils import event_count, merge_track_sessions

# The log comes from the browser, so don't trust the sizes of gates in it.
MAX_GATE_SIZE = 20


def trim_track_log(answer: dict, max_len: int) -> int:
    """Makes an answer fit in max_len by dropping the oldest events of its log (answer["track"]).

    The oldest events are chosen by time over all sessions. In each trimmed session:
      - "dropped" is the number of events dropped from its beginning
      - "init" is the state after the dropped events, so that the rest can be replayed
      - dt of the first remaining event is counted from session start, as always, so that
        the times of the events don't change
    A session that lost all its events is kept without its state, to show that it existed.

    The dropped events are still in the earlier answers of the user, except those that had
    not been saved in any answer yet.

    :param answer: Answer content. Its log is replaced if it has to be trimmed.
    :param max_len: Maximum length of the answer content as JSON.
    :return: Number of events dropped.
    """
    excess = len(json.dumps(answer)) - max_len
    if excess <= 0 or "track" not in answer:
        return 0
    log = merge_track_sessions(answer["track"])
    events = []  # (time, index of session, length as JSON)
    for i, s in enumerate(log):
        time = s["t"]
        for e in s["e"]:
            time += max(_get_dt(e), 0)
            events.append((time, i, len(json.dumps(e)) + 2))
    # The sort is stable, so events of a session stay in order also when times are equal.
    events.sort(key=lambda ev: ev[0])

    drop_counts = [0] * len(log)
    n = 0
    # The first round can be a bit short because trimming also adds data to the sessions.
    while excess > 0 and n < len(events):
        while excess > 0 and n < len(events):
            _, i, length = events[n]
            drop_counts[i] += 1
            excess -= length
            n += 1
        answer["track"] = [
            _drop_first_events(s, count) if count else s
            for s, count in zip(log, drop_counts)
        ]
        excess = len(json.dumps(answer)) - max_len
    if excess > 0:
        del answer["track"]
    return n


def _drop_first_events(session: dict, count: int) -> dict:
    dropped, rest = session["e"][:count], session["e"][count:]
    res = {
        **session,
        "dropped": event_count(session) - len(rest),
        "e": rest,
    }
    init = res.pop("init", None)
    sizes = res.pop("sizes", None)
    if rest:
        dt = round(sum(_get_dt(e) for e in session["e"][: count + 1]), 1)
        first = rest[0]
        if isinstance(first, list) and len(first) > 3:
            rest[0] = [*first[:-1], dt]
        elif isinstance(first, dict):
            rest[0] = {**first, "dt": dt}
        res["init"] = _apply_events(init, dropped, sizes)
        if sizes is not None:
            res["sizes"] = sizes
    # Keys are in the same order as in the JSON that plugins return. Otherwise an unchanged
    # answer would differ from the saved one and would be saved again.
    return dict(sorted(res.items()))


def _get_dt(event: Any) -> float:
    dt = None
    if isinstance(event, list) and len(event) > 3:
        dt = event[-1]
    elif isinstance(event, dict):
        dt = event.get("dt")
    return dt if isinstance(dt, (int, float)) else 0


def _apply_events(init: Any, events: list, sizes: Any) -> dict:
    """Returns the state after the events, in the same format as init."""
    if not isinstance(init, dict):
        init = {}
    cells = _fill_gates(init.get("cells"), sizes)
    qubits = init.get("qubits")
    qubits = list(qubits) if isinstance(qubits, list) else []
    for e in events:
        cells += _get_cell_changes(e, sizes)
        qubits += _get_qubit_changes(e)
    return {
        "cells": _pack_gates(_keep_latest(cells, 2), sizes),
        "qubits": _keep_latest(qubits, 1),
    }


def _keep_latest(items: list, key_len: int) -> list:
    """Keeps only the last one of the items that have the same key.

    :param key_len: How many of the first values in an item are its key.
    """
    latest = {}
    for item in items:
        # The log comes from the browser, so skip anything that is not valid.
        if (
            isinstance(item, list)
            and len(item) > key_len
            and all(isinstance(k, int) for k in item[:key_len])
        ):
            latest[tuple(item[:key_len])] = item
    return list(latest.values())


def _get_size(gate: Any, sizes: Any) -> int:
    """Number of qubits in a gate."""
    size = sizes.get(gate) if isinstance(gate, str) and isinstance(sizes, dict) else 1
    return size if isinstance(size, int) and 1 <= size <= MAX_GATE_SIZE else 1


def _get_other_qubits(cell: Any, sizes: Any) -> list:
    """The rest of the cells of a multi-qubit gate that is in the log as [qubit, time, gate]."""
    match cell:
        case [int(q), t, str(gate)]:
            return [[q + i, t, gate, q] for i in range(1, _get_size(gate, sizes))]
    return []


def _fill_gates(cells: Any, sizes: Any) -> list:
    """Adds the rest of the cells of multi-qubit gates."""
    if not isinstance(cells, list):
        return []
    return [f for c in cells for f in (c, *_get_other_qubits(c, sizes))]


def _pack_gates(cells: list, sizes: Any) -> list:
    """Leaves out empty cells and those that _fill_gates adds."""
    res = []
    filled: dict[tuple, list] = {}
    # The first qubit of a gate comes before the others.
    for c in sorted(cells, key=lambda cell: cell[:2]):
        if c != filled.get((c[0], c[1]), [*c[:2], None]):
            res.append(c)
            for other in _get_other_qubits(c, sizes):
                filled[(other[0], other[1])] = other
    return res


def _get_cell_changes(event: Any, sizes: Any) -> list:
    """Changes of cells in an event, see TrackChange in quantum-tracker.ts."""

    def empty(gate: Any, q: int, t: Any) -> list:
        return [[q + i, t, None] for i in range(_get_size(gate, sizes))]

    match event:
        case ["add", gate, q, t, *others, _]:
            changes = [[q, t, gate]]
        case ["move", gate, int(q1), t1, q2, t2, *others, _]:
            changes = [*empty(gate, q1, t1), [q2, t2, gate]]
        case ["remove", gate, int(q), t, *others, _]:
            changes = empty(gate, q, t)
        case {"cells": cells}:
            return _fill_gates(cells, sizes)
        case _:
            return []
    if others and isinstance(others[0], list):
        changes += others[0]
    return _fill_gates(changes, sizes)


def _get_qubit_changes(event: Any) -> list:
    """Changes of input values in an event as [qubit, value]."""
    match event:
        case ["toggle", q, value, _]:
            return [[q, value]]
        case {"qubits": list(qubits)}:
            return qubits
    return []
