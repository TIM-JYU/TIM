"""Mark real line conflicts of a merge inside the conflicting block.

See conflict_notes for the form of the notes. A block whose lines conflict
gets notes instead of a separate marker block when its text can hold them:
not references, whose text is in another document, and not when the
attributes conflict too or a version has lines that could be read as
conflict markers, as a guide to Git may have. Plugins and settings are
YAML, which is read without the notes, as Markdown is rendered.
"""

from collections.abc import Collection
from typing import Any

from timApp.document.block_merge_warnings import (
    MergeSides,
    _t,
    content_conflict_type,
)
from timApp.document.conflict_notes import (
    CONFLICT_CLASS,
    NEW_CONFLICT_CLASS,
    END_MARKER,
    BASE_MARKER,
    SPLITTER,
    START_MARKER,
    broken_conflict_lines,
    has_conflict_class,
    has_conflict_notes,
    is_conflict_class,
    is_marker_like,
    strip_conflict_notes,
)
from timApp.document.line_merge import merge3_attrs, merge3_lines

try:
    from flask_babel import gettext as _
except ImportError:  # pragma: no cover
    from gettext import gettext as _

Block = dict[str, Any]

# Attributes of references, whose text is in another document.
_REFERENCE_ATTRS = ("rd", "ra")


def without_conflict_class(attrs: dict[str, Any]) -> dict[str, Any]:
    """Return attributes without the conflict classes."""
    classes = [c for c in attrs.get("classes") or [] if not is_conflict_class(c)]
    result = {k: v for k, v in attrs.items() if k != "classes"}
    if classes:
        result["classes"] = classes
    return result


def _with_class(attrs: dict[str, Any], sides: MergeSides) -> dict[str, Any]:
    """Return attributes with the conflict class and the source class.

    The source class tells where the conflict came from. The classes of
    other sources, from earlier conflicts, stay.

    :param attrs: Attributes of a block.
    :param sides: Names of the sides of the merge.
    :return: The attributes with the classes.
    """
    source = sides.source_class()
    # In the same order on every merge, so that marking a conflict again
    # changes nothing.
    classes = [
        c
        for c in attrs.get("classes") or []
        if c not in (CONFLICT_CLASS, NEW_CONFLICT_CLASS, source)
    ]
    classes.append(CONFLICT_CLASS)
    if source:
        classes.append(source)
    return {**attrs, "classes": classes}


def _notes_text(
    base: Block, tim: Block, incoming: Block, sides: MergeSides
) -> str | None:
    """Return the TIM text of a block with notes on its conflicting lines.

    :return: The text, or None if the lines do not conflict or a version
        has lines that could be read as conflict markers.
    """
    base_lines = str(base.get("md") or "").split("\n")
    tim_lines = strip_conflict_notes(str(tim.get("md") or "")).split("\n")
    incoming_lines = str(incoming.get("md") or "").split("\n")
    if any(is_marker_like(line) for line in (*base_lines, *tim_lines, *incoming_lines)):
        return None
    lines = merge3_lines(base_lines, tim_lines, incoming_lines)
    if not any(c.conflict for c in lines):
        return None
    first, second = sides.here_name(), sides.there_name()
    if sides.there_first:
        first, second = second, first
    start = f"{START_MARKER} " + _t(
        _(
            "CONFLICT: the lines up to ||||||| are the version of %(here)s, the "
            "lines after ======= the version of %(there)s, and the lines between "
            "them the original text. Keep the lines you "
            "want or combine them, and delete the conflict lines."
        ),
        here=first,
        there=second,
    )
    base_line = f"{BASE_MARKER} " + _("original:")
    end = f"{END_MARKER} base={base.get('t') or ''}] {second}"
    result: list[str] = []
    for chunk in lines:
        if not chunk.conflict:
            result.extend(chunk.lines)
            continue
        current, other = tuple(chunk.lines), chunk.incoming
        if sides.there_first:
            current, other = other, current
        result.extend([start, *current, base_line, *chunk.base, SPLITTER, *other, end])
    return "\n".join(result)


def _notes_key(md: str) -> list[str]:
    """Return the lines of a noted text without the translated texts.

    Notes made in another language are then the same notes.
    """

    def key(line: str) -> str:
        for marker in (START_MARKER, BASE_MARKER):
            if line.startswith(marker):
                return marker
        if line.startswith(END_MARKER):
            return line.split("]", 1)[0]
        return line

    return [key(line) for line in md.split("\n")]


def apply_in_block_conflicts(
    entries: list[dict[str, Any]], chosen: dict[str, Block], sides: MergeSides
) -> set[str]:
    """Put notes inside the blocks whose lines conflict, where possible.

    :param entries: Entries from BlockMergeResult.entries.
    :param chosen: Merged blocks by ID; blocks given notes are replaced.
    :param sides: Names of the sides.
    :return: IDs of the blocks given notes; they need no marker blocks.
    """
    handled: set[str] = set()
    for entry in entries:
        if content_conflict_type(entry) != "both_changed":
            continue
        versions = entry.get("blocks") or {}
        block_id = str(entry["id"])
        base: dict[str, Any] | None = versions.get("base")
        tim: dict[str, Any] | None = versions.get("tim")
        incoming: dict[str, Any] | None = versions.get("incoming")
        if base is None or tim is None or incoming is None:
            continue
        if block_id not in chosen:
            continue
        all_attrs = [
            without_conflict_class(b.get("attrs") or {}) for b in (base, tim, incoming)
        ]
        if any(a.get(k) for a in all_attrs for k in _REFERENCE_ATTRS):
            continue
        attrs = merge3_attrs(*all_attrs)
        if attrs is None:
            continue
        text = _notes_text(base, tim, incoming, sides)
        if text is None:
            continue
        tim_md = str(tim.get("md") or "")
        if has_conflict_notes(tim_md) and _notes_key(tim_md) == _notes_key(text):
            # The same conflict is already marked.
            text = tim_md
        block = {k: v for k, v in tim.items() if k != "t"}
        block["md"] = text
        block["attrs"] = _with_class(attrs, sides)
        chosen[block_id] = block
        handled.add(block_id)
    return handled


def broken_notes_error(blocks_md: list[str]) -> str | None:
    """Return why texts cannot be saved because of broken conflict lines.

    :param blocks_md: Markdown of the blocks to save.
    :return: The translated message, or None if no conflict lines are broken.
    """
    for md in blocks_md:
        broken = broken_conflict_lines(md)
        if broken:
            return _t(
                _(
                    "The conflict lines are incomplete at \u201c%(line)s\u201d. A "
                    "conflict needs its start line, one ======= line and its end "
                    "line: keep them together or delete them all."
                ),
                line=broken[0][:60],
            )
    return None


def drop_resolved_conflict_classes(
    doc: Any, pars: list[Any] | None = None, skip: Collection[str] = ()
) -> int:
    """Remove the conflict class from blocks that no longer have notes.

    Resolving a conflict then needs only deleting its notes.

    :param doc: Document whose saved blocks are checked, or None to change
        only pars.
    :param pars: Unsaved DocParagraphs to change in place instead, or None.
    :param skip: Ids of blocks that are left alone, as the user cannot edit them.
    :return: Number of blocks changed.
    """
    changed = 0
    for par in pars if pars is not None else doc.get_paragraphs():
        if not has_conflict_class(par.classes) or has_conflict_notes(par.md):
            continue
        if par.get_id() in skip:
            continue
        attrs = without_conflict_class(dict(par.get_attrs()))
        if pars is not None:
            par.classes = attrs.get("classes")
            # The class setter keeps the old hash, which would make the next
            # rendering save the block again as nobody. DocParagraph has no
            # public way to refresh the hash.
            # noinspection PyProtectedMember
            par._compute_hash()
        else:
            doc.modify_paragraph(par.get_id(), par.md, attrs)
        changed += 1
    return changed
