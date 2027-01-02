"""Conflict notes inside a block.

A real line conflict of a merge is shown inside the conflicting block, so
that resolving it never changes the block ID. The block gets the class
CONFLICT_CLASS and Git's conflict markers around the conflicting lines, as in
the example in the comment below.

The lines after ||||||| are the original text, the common base of the
versions, as Git shows them with merge.conflictStyle=diff3; the part may be
missing. Text editors such as VS Code recognize the markers and offer to
keep one side. The tags [conflict] and [conflict base=...] tell the markers
of TIM from markers that a text has itself, for example in a guide to Git.
The line ======= must be alone on its line, because editors recognize only it.

The lines between the start and ||||||| or ======= are the version in force;
the notes are replaced by them before the block is rendered or its macros
are expanded. The parser does not split a block inside a note, so the versions
may contain headings and code fences. A save drops the class when no note
is left. Tagged lines outside a complete note are broken notes, which are
not saved.

A conflict that a merge returns to an editor has the class
NEW_CONFLICT_CLASS instead, and it cannot be saved: a person resolves it
first. Changing the class to CONFLICT_CLASS saves the conflict as it is,
to be resolved later. Classes that start with CONFLICT_CLASS and a hyphen
are kinds of conflicts.

This module has no TIM dependencies, so that the parser can use it.
"""

# An example of a block with a conflict note:
#
#     #- {id="..." .tim-conflict}
#     <<<<<<< [conflict] CONFLICT: the lines up to ||||||| are the version of ...
#     - a changed here
#     ||||||| [conflict] original:
#     - a
#     =======
#     - a changed there
#     >>>>>>> [conflict base=MHg2YjJl] your editor

import re
from dataclasses import dataclass

CONFLICT_CLASS = "tim-conflict"
NEW_CONFLICT_CLASS = "tim-conflict-new"
# A note of a merge that is a block of its own, about a conflict or a
# missing block. It is no conflict class, which a save drops from a block
# without notes.
MERGE_NOTE_CLASS = "tim-merge-note"
START_MARKER = "<<<<<<< [conflict]"
BASE_MARKER = "||||||| [conflict]"
SPLITTER = "======="
END_MARKER = ">>>>>>> [conflict"
_START_RE = re.compile(r"^<<<<<<< \[conflict]")
_END_RE = re.compile(r"^>>>>>>> \[conflict(?: [^]]*)?]")
# Lines that Git or a text editor could take as conflict markers.
_MARKER_LIKE_RE = re.compile(r"^(<<<<<<<|>>>>>>>|\|\|\|\|\|\|\||=======$)")


def is_conflict_class(name: str) -> bool:
    """Return whether a class marks a conflict of any kind."""
    return name == CONFLICT_CLASS or name.startswith(CONFLICT_CLASS + "-")


def has_conflict_class(classes: list[str] | None) -> bool:
    """Return whether classes mark a conflict of any kind."""
    return any(is_conflict_class(c) for c in classes or [])


@dataclass(frozen=True, slots=True)
class ConflictNote:
    """Line indexes of a complete note; base is None without a base part."""

    start: int
    base: int | None
    splitter: int
    end: int

    @property
    def current_end(self) -> int:
        """Index of the line after the version in force."""
        return self.splitter if self.base is None else self.base


def is_marker_like(line: str) -> bool:
    """Return whether a line could be read as a conflict marker."""
    return _MARKER_LIKE_RE.match(line) is not None


def is_note_line(line: str) -> bool:
    """Return whether a line is a tagged start or end of a note."""
    return _START_RE.match(line) is not None or _END_RE.match(line) is not None


def _is_base_line(line: str) -> bool:
    return line.startswith(BASE_MARKER)


def find_conflict_notes(lines: list[str]) -> tuple[list[ConflictNote], list[int]]:
    """Find the notes of a text.

    :param lines: Lines of a text.
    :return: The complete notes, and the indexes of tagged lines that are not
        part of a complete note.
    """
    notes: list[ConflictNote] = []
    broken: list[int] = []
    i = 0
    while i < len(lines):
        if _START_RE.match(lines[i]):
            end: int = next(
                (j for j in range(i + 1, len(lines)) if is_note_line(lines[j])),
                -1,
            )
            inner = range(i + 1, end if end >= 0 else len(lines))
            splitters = [j for j in inner if lines[j] == SPLITTER]
            bases = [j for j in inner if _is_base_line(lines[j])]
            if (
                end >= 0
                and _END_RE.match(lines[end])
                and len(splitters) == 1
                and len(bases) <= 1
                and all(b < splitters[0] for b in bases)
            ):
                notes.append(
                    ConflictNote(i, bases[0] if bases else None, splitters[0], end)
                )
                i = end + 1
                continue
            broken.append(i)
        elif _END_RE.match(lines[i]) or _is_base_line(lines[i]):
            broken.append(i)
        i += 1
    return notes, broken


def has_conflict_notes(md: str) -> bool:
    """Return whether a block text has conflict notes, complete or broken.

    :param md: Markdown of a block.
    :return: True if a tagged line is in it.
    """
    return any(is_note_line(line) or _is_base_line(line) for line in md.split("\n"))


def broken_conflict_lines(md: str) -> list[str]:
    """Return the tagged lines of a text that are not part of a complete note.

    :param md: Markdown of a block.
    :return: The broken lines.
    """
    lines = md.split("\n")
    return [lines[i] for i in find_conflict_notes(lines)[1]]


def strip_conflict_notes(md: str) -> str:
    """Replace the conflict notes of a text with the version in force.

    :param md: Markdown of a block.
    :return: The text without its notes; broken notes are kept as they are.
    """
    lines = md.split("\n")
    notes, _broken = find_conflict_notes(lines)
    if not notes:
        return md
    result: list[str] = []
    previous = 0
    for note in notes:
        result.extend(lines[previous : note.start])
        result.extend(lines[note.start + 1 : note.current_end])
        previous = note.end + 1
    result.extend(lines[previous:])
    return "\n".join(result)


def note_end_line(lines: list[str], start: int) -> int | None:
    """Return the index of the end of a complete note starting at lines[start].

    :param lines: Lines of a text.
    :param start: Index of a line.
    :return: Index of the end line, or None if no complete note starts there.
    """
    if not _START_RE.match(lines[start]):
        return None
    notes, _broken = find_conflict_notes(lines[start:])
    if notes and notes[0].start == 0:
        return start + notes[0].end
    return None
