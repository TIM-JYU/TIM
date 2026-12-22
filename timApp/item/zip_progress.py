"""Progress of a long ZIP transfer, for the user who waits for it.

The client gives a transfer a random progress id. The server writes what it
is doing under the id in the shared cache, so that any worker can answer
the client's progress queries while the transfer goes on. The progress of
a user is kept under the user's id, so others cannot read it.
"""

import re
import time
from typing import Any

from flask import g, has_request_context

from timApp.util.flask.cache import cache

PROGRESS_ID_RE = re.compile(r"[A-Za-z0-9_-]{8,64}")
# A transfer may take minutes; its progress is kept a while after it.
PROGRESS_TIMEOUT = 3600
# Counts, such as documents imported, are written at most this often.
COUNT_INTERVAL = 1.0


def progress_key(user_id: int, progress_id: str) -> str:
    """Return the cache key of the progress of a transfer.

    :param user_id: The user who transfers.
    :param progress_id: The id that the client gave.
    :return: The key.
    """
    return f"zip-progress:{user_id}:{progress_id}"


def valid_progress_id(value: Any) -> str | None:
    """Return a progress id that the client gave, if it is valid.

    :param value: The value of the request.
    :return: The id, or None.
    """
    if isinstance(value, str) and PROGRESS_ID_RE.fullmatch(value):
        return value
    return None


def start_progress(user_id: int, progress_id: str | None) -> None:
    """Start to write the progress of the transfer of this request.

    :param user_id: The user who transfers.
    :param progress_id: The id that the client gave, or None for no progress.
    """
    if progress_id is None:
        return
    g.zip_progress_key = progress_key(user_id, progress_id)
    g.zip_progress_counted = 0.0
    report_progress("")


def report_progress(text: str, count: bool = False) -> None:
    """Tell what the transfer of this request is doing.

    :param text: What is done, for the user, such as "Importing documents
        120/551".
    :param count: Whether the text only counts the items of a step; such a
        text is written at most every COUNT_INTERVAL seconds.
    """
    if not has_request_context():
        return
    key = g.get("zip_progress_key")
    if key is None:
        return
    now = time.monotonic()
    if count and now - g.get("zip_progress_counted", 0.0) < COUNT_INTERVAL:
        return
    g.zip_progress_counted = now
    cache.set(key, {"text": text, "at": time.time()}, timeout=PROGRESS_TIMEOUT)


def read_progress(user_id: int, progress_id: str) -> dict[str, Any] | None:
    """Return the progress of a transfer of a user.

    :param user_id: The user who transfers.
    :param progress_id: The id that the client gave.
    :return: The text and the time of the last report, or None if there is
        none yet.
    """
    value = cache.get(progress_key(user_id, progress_id))
    return value if isinstance(value, dict) else None
