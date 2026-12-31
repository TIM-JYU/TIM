"""Helpers for tracking logs that are saved with answers (markup option "track").

Used for the drag tracking of imagex and the circuit tracking of quantumCircuit. A log is a list
of sessions, one per page load; see imagextypes.ts and quantum-tracker.ts for the formats.
Kept free of plugin server dependencies so that it can be unit tested.
"""


def event_count(session: dict) -> int:
    """Number of events recorded in the session, including dropped ones.

    Only the logs of quantumCircuit can have dropped events, see trim_track_log.
    """
    dropped = session.get("dropped")
    return len(session["e"]) + (dropped if isinstance(dropped, int) else 0)


def merge_track_sessions(*logs) -> list:
    """Merges tracking logs (lists of sessions) by session id.

    For a session present in several logs, the copy with more recorded events is kept.
    If there are equally many, the copy with fewer dropped events is kept.
    Entries that are not valid sessions are dropped. Result is sorted by session start time.
    """
    by_id = {}
    for log in logs:
        if not isinstance(log, list):
            continue
        for s in log:
            if not (
                isinstance(s, dict)
                and isinstance(s.get("id"), str)
                and isinstance(s.get("t"), (int, float))
                and not isinstance(s.get("t"), bool)
                and isinstance(s.get("e"), list)
            ):
                continue
            prev = by_id.get(s["id"])
            if prev is None or (event_count(s), len(s["e"])) > (
                event_count(prev),
                len(prev["e"]),
            ):
                by_id[s["id"]] = s
    return sorted(by_id.values(), key=lambda s: s["t"])
