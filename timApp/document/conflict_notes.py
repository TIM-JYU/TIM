"""Conflict notes inside a block.

A real line conflict of a merge is shown inside the conflicting block, so
that resolving it never changes the block ID. The block keeps the lines of
the saved side, gets the class CONFLICT_CLASS, and has notes such as::

    {!conflict< CONFLICT: below is the version of the saved document conflict!}
    - a changed here
    {!conflict| CONFLICT: the version of your editor of the lines above:
    - a changed there
    Keep the lines you want or combine them, and delete these conflict notes.
    [both_changed base=MHg2YjJl lines=1]
    conflict!}

The last line before the end names the merge base and tells how many lines
above the note its other version replaces; a note at the start of a block
has no note before its lines, so that a heading stays the first line.

The notes are removed before the block is rendered or its macros are
expanded, and the parser does not split a block inside a note, so the other
version may contain headings and code fences. A save drops the class when
no note is left.

This module has no TIM dependencies, so that the parser can use it.
"""

import re

CONFLICT_CLASS = "tim-conflict"
NOTE_START = "{!conflict"
NOTE_END = "conflict!}"
START_NOTE = NOTE_START + "<"
OTHER_NOTE = NOTE_START + "|"

# A note from its start at the beginning of a line to the first end after it.
_NOTE_RE = re.compile(
    r"^" + re.escape(NOTE_START) + r"[<|].*?" + re.escape(NOTE_END) + r"[ \t]*(\n|$)",
    re.DOTALL | re.MULTILINE,
)


def has_conflict_notes(md: str) -> bool:
    """Return whether a block text has conflict notes.

    :param md: Markdown of a block.
    :return: True if a note starts in it.
    """
    return _NOTE_RE.search(md) is not None


def strip_conflict_notes(md: str) -> str:
    """Remove the conflict notes from a block text.

    :param md: Markdown of a block.
    :return: The text without its notes; a note without an end is kept.
    """
    return _NOTE_RE.sub("", md).rstrip("\n")


def note_end_line(lines: list[str], start: int) -> int | None:
    """Return the index of the line that ends a note starting at lines[start].

    :param lines: Lines of a text.
    :param start: Index of a line.
    :return: Index of the line with NOTE_END, or None if lines[start] does not
        start a note or the note has no end.
    """
    line = lines[start]
    if not (line.startswith(START_NOTE) or line.startswith(OTHER_NOTE)):
        return None
    for i in range(start, len(lines)):
        if NOTE_END in lines[i][len(NOTE_START) if i == start else 0 :]:
            return i
    return None
