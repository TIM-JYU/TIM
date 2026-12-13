"""Mark real line conflicts of a merge inside the conflicting block.

See conflict_notes for the form of the notes. A block whose lines conflict
gets notes instead of a separate marker block when its text can hold them:
not plugins, settings or references, whose text is not plain Markdown, and
not when the attributes conflict too or a version already contains note
delimiters.
"""

from typing import Any

from timApp.document.block_merge_warnings import (
    MergeSides,
    _t,
    content_conflict_type,
)
from timApp.document.conflict_notes import (
    CONFLICT_CLASS,
    NOTE_END,
    NOTE_START,
    OTHER_NOTE,
    START_NOTE,
    has_conflict_notes,
    strip_conflict_notes,
)
from timApp.document.documentwriter import DocumentWriter
from timApp.document.line_merge import merge3_attrs, merge3_lines

try:
    from flask_babel import gettext as _
except ImportError:  # pragma: no cover
    from gettext import gettext as _

Block = dict[str, Any]

# Attributes of blocks whose text is not plain Markdown.
_NOT_MARKDOWN_ATTRS = ("plugin", "settings", "rd", "ra")


def without_conflict_class(attrs: dict[str, Any]) -> dict[str, Any]:
    """Return attributes without the conflict class."""
    classes = [c for c in attrs.get("classes") or [] if c != CONFLICT_CLASS]
    result = {k: v for k, v in attrs.items() if k != "classes"}
    if classes:
        result["classes"] = classes
    return result


def _with_class(attrs: dict[str, Any]) -> dict[str, Any]:
    """Return attributes with the conflict class."""
    return {**attrs, "classes": [*(attrs.get("classes") or []), CONFLICT_CLASS]}


def _heading_with_attrs(line: str, block_id: str | None, attrs: dict[str, Any]) -> str:
    """Add a block's ID and attributes to a heading line, as TIM writes them.

    Keeping the other version's first line then keeps the block's ID.
    """
    attrs_str = DocumentWriter([]).attrs_to_str(  # type: ignore[no-untyped-call]
        {**({"id": block_id} if block_id else {}), **attrs}
    )
    return f"{line} {{{attrs_str}}}" if attrs_str else line


def _notes_text(
    base: Block, tim: Block, incoming: Block, attrs: dict[str, Any], sides: MergeSides
) -> str | None:
    """Return the TIM text of a block with notes on its conflicting lines.

    :return: The text, or None if the lines do not conflict or a version
        contains note delimiters.
    """
    lines = merge3_lines(
        str(base.get("md") or "").split("\n"),
        strip_conflict_notes(str(tim.get("md") or "")).split("\n"),
        str(incoming.get("md") or "").split("\n"),
    )
    if not any(c.conflict for c in lines):
        return None
    for chunk in lines:
        for line in (*chunk.lines, *chunk.incoming):
            if NOTE_START in line or NOTE_END in line:
                return None
    here, there = sides.here_name(), sides.there_name()
    base_hash = str(base.get("t") or "")
    hidden = sides.hidden_id is not None and sides.hidden_id == tim.get("id")
    result: list[str] = []
    for chunk in lines:
        if not chunk.conflict:
            result.extend(chunk.lines)
            continue
        at_start = not result
        if not at_start:
            result.append(
                f"{START_NOTE} "
                + _t(_("CONFLICT: below is the version of %(here)s"), here=here)
                + f" {NOTE_END}"
            )
        result.extend(chunk.lines)
        other = list(chunk.incoming)
        if at_start and other and other[0].startswith("#"):
            other[0] = _heading_with_attrs(
                other[0], None if hidden else str(tim.get("id") or ""), attrs
            )
        if at_start:
            # No note before the lines, so this one names both sides.
            title = _t(
                _(
                    "CONFLICT: the lines above, from the start of the block, are "
                    "the version of %(here)s. The version of %(there)s:"
                ),
                here=here,
                there=there,
            )
        else:
            title = _t(
                _("CONFLICT: the version of %(there)s of the lines above:"),
                there=there,
            )
        result.append(f"{OTHER_NOTE} {title}")
        result.extend(other or [_t(_("(%(there)s has no lines here.)"), there=there)])
        result.append(
            _(
                "Keep the lines you want or combine them, and delete these conflict notes."
            )
        )
        # The number of the lines above lets the editor show the other
        # version even without a note before them.
        result.append(f"[both_changed base={base_hash} lines={len(chunk.lines)}]")
        result.append(NOTE_END)
    return "\n".join(result)


def _notes_key(md: str) -> list[str]:
    """Return the lines of a noted text without the translated note texts.

    Notes made in another language, or by an older version of the texts,
    are then the same notes.
    """
    lines = md.split("\n")
    key: list[str] = []
    in_note = False
    for i, line in enumerate(lines):
        if line.startswith(START_NOTE):
            continue
        if line.startswith(OTHER_NOTE):
            in_note = True
            key.append(OTHER_NOTE)
            continue
        if in_note and i + 1 < len(lines) and lines[i + 1].startswith("[both_changed"):
            continue
        if line == NOTE_END:
            in_note = False
        key.append(line)
    return key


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
        base, tim, incoming = (versions.get(k) for k in ("base", "tim", "incoming"))
        block_id = str(entry["id"])
        if base is None or tim is None or incoming is None or block_id not in chosen:
            continue
        all_attrs = [
            without_conflict_class(b.get("attrs") or {}) for b in (base, tim, incoming)
        ]
        if any(a.get(k) for a in all_attrs for k in _NOT_MARKDOWN_ATTRS):
            continue
        attrs = merge3_attrs(*all_attrs)
        if attrs is None:
            continue
        text = _notes_text(base, tim, incoming, attrs, sides)
        if text is None:
            continue
        tim_md = str(tim.get("md") or "")
        if has_conflict_notes(tim_md) and _notes_key(tim_md) == _notes_key(text):
            # The same conflict is already marked.
            text = tim_md
        block = {k: v for k, v in tim.items() if k != "t"}
        block["md"] = text
        block["attrs"] = _with_class(attrs)
        chosen[block_id] = block
        handled.add(block_id)
    return handled


def drop_resolved_conflict_classes(doc: Any, pars: list[Any] | None = None) -> int:
    """Remove the conflict class from blocks that no longer have notes.

    Resolving a conflict then needs only deleting its notes.

    :param doc: Document whose saved blocks are checked, or None to change
        only pars.
    :param pars: Unsaved DocParagraphs to change in place instead, or None.
    :return: Number of blocks changed.
    """
    changed = 0
    for par in pars if pars is not None else doc.get_paragraphs():
        if not par.has_class(CONFLICT_CLASS) or has_conflict_notes(par.md):
            continue
        attrs = without_conflict_class(dict(par.get_attrs()))
        if pars is not None:
            par.classes = attrs.get("classes")
        else:
            doc.modify_paragraph(par.get_id(), par.md, attrs)
        changed += 1
    return changed
