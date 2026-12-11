"""Red TODO marker blocks for conflicts found while merging ZIP content into TIM.

A marker is a separate block placed right after the block it concerns. It
has the attributes zip_conflict=<block id> and zip_conflict_type=<type>;
order markers also have zip_conflict_after=<id of the block before it in the
ZIP>. The merged blocks themselves are never modified.
"""

from __future__ import annotations

import re
from typing import Any

from timApp.document.documentwriter import DocumentWriter
from timApp.document.randutils import random_id

_BACKTICKS_RE = re.compile(r"`{3,}")
_MD_PUNCTUATION_RE = re.compile(r"""([!"#$%&'()*+,\-./:;<=>?@\[\\\]^_`{|}~])""")
SNIPPET_LENGTH = 60

CONFLICT_ATTR = "zip_conflict"
CONFLICT_TYPE_ATTR = "zip_conflict_type"
CONFLICT_AFTER_ATTR = "zip_conflict_after"

CONTENT_CONFLICT_MESSAGES = {
    "both_changed": (
        "TODO: Conflict: the block above was changed both in TIM and in the ZIP. "
        "The block above is the TIM version and the ZIP version is shown below. "
        "Combine the changes and delete this block."
    ),
    "deleted_in_tim": (
        "TODO: Conflict: the block above was deleted in TIM but changed in the ZIP, "
        "so the ZIP version was restored. Delete it and this block if the removal "
        "was intended."
    ),
    "deleted_in_zip": (
        "TODO: Conflict: the block above was deleted in the ZIP but changed in TIM, "
        "so the TIM version was kept. Delete it and this block if the removal "
        "was intended."
    ),
}

ORDER_CONFLICT_MESSAGE = (
    "TODO: Conflict: the block above was moved both in TIM and in the ZIP. "
    "The TIM position was kept; in the ZIP it was {position}. "
    "Move the block if needed and delete this block."
)


def _fence(text: str) -> str:
    """Wrap text in a code fence longer than any backtick fence inside it."""
    longest = max((len(m) for m in _BACKTICKS_RE.findall(text)), default=0)
    ticks = "`" * max(3, longest + 1)
    return f"{ticks}\n{text}\n{ticks}"


def _marker(
    block_id: str, conflict_type: str, md: str, **extra_attrs: str
) -> dict[str, Any]:
    """Build a marker block with a new ID and conflict attributes."""
    return {
        "id": random_id(),
        "md": md,
        "attrs": {
            CONFLICT_ATTR: block_id,
            CONFLICT_TYPE_ATTR: conflict_type,
            **extra_attrs,
        },
    }


def _escape_md(text: str) -> str:
    """Escape Markdown punctuation so that text is shown literally."""
    return _MD_PUNCTUATION_RE.sub(r"\\\1", text)


def describe_block(block: dict[str, Any] | None, block_id: str) -> str:
    """Return a short, Markdown-safe description of a block for marker texts.

    Plugins are described by their plugin name and task ID, because their
    first line rarely tells much. Other blocks are described by their first
    non-empty line without heading marks, shortened to SNIPPET_LENGTH.

    :param block: Block dictionary, or None if unknown.
    :param block_id: ID used when the block has no usable text.
    :return: Description, already escaped for Markdown.
    """
    attrs = (block or {}).get("attrs")
    attrs = attrs if isinstance(attrs, dict) else {}
    if attrs.get("plugin"):
        text = f"plugin {attrs['plugin']}"
        if attrs.get("taskId"):
            text += f", task {attrs['taskId']}"
        return _escape_md(text)
    if "settings" in attrs:
        return "settings"
    md = str((block or {}).get("md") or "")
    line = next((row.strip() for row in md.splitlines() if row.strip()), "")
    line = line.lstrip("#").strip()
    if not line:
        return _escape_md(block_id)
    if len(line) > SNIPPET_LENGTH:
        line = line[: SNIPPET_LENGTH - 1].rstrip() + "\u2026"
    return f"\u201c{_escape_md(line)}\u201d"


def build_content_conflict_block(
    conflict_type: str,
    block_id: str,
    incoming: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Build a red TODO block that is placed after a block with a content conflict.

    :param conflict_type: Key of CONTENT_CONFLICT_MESSAGES.
    :param block_id: ID of the block the conflict concerns.
    :param incoming: Incoming block whose Markdown and attributes are shown, if any.
    :return: Block dictionary with a new ID and conflict marker attributes.
    """
    md = f"[{CONTENT_CONFLICT_MESSAGES[conflict_type]}]{{.red}}"
    if incoming is not None:
        source = DocumentWriter([incoming], export_ids=False).get_text()  # type: ignore[no-untyped-call]
        md += "\n\n" + _fence(source.strip("\n"))
    return _marker(block_id, conflict_type, md)


def build_order_conflict_block(
    block_id: str,
    incoming_prev: str | None,
    prev_block: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Build a red TODO block that is placed after a block with an order conflict.

    The text describes the block that was before it in the ZIP, so the place
    can be found even when the link does not scroll in a short document. The
    link uses the paragraph ID, which TIM renders as the element ID, so the
    block it points to does not need to be modified.

    :param block_id: ID of the block whose TIM position was kept.
    :param incoming_prev: ID of the block before it in the ZIP, or None if it was first.
    :param prev_block: The block with ID incoming_prev, used for its description.
    :return: Block dictionary with a new ID and conflict marker attributes.
    """
    if incoming_prev:
        position = (
            f"after the block {describe_block(prev_block, incoming_prev)} "
            f"([go to block](#{incoming_prev}))"
        )
    else:
        position = "at the beginning of the document"
    md = f"[{ORDER_CONFLICT_MESSAGE.format(position=position)}]{{.red}}"
    return _marker(
        block_id, "order", md, **{CONFLICT_AFTER_ATTR: incoming_prev or ""}
    )


def content_conflict_type(entry: dict[str, Any]) -> str | None:
    """Return the conflict type of a merge entry, or None if no marker is needed.

    :param entry: Entry from BlockMergeResult.entries.
    :return: Key of CONTENT_CONFLICT_MESSAGES or None.
    """
    if not entry.get("conflict") or entry.get("block") is None:
        return None
    states = entry.get("states") or {}
    tim_state, incoming_state = states.get("tim"), states.get("incoming")
    if tim_state == 2 and incoming_state == 2:
        return "both_changed"
    if tim_state == 0 and incoming_state == 2:
        return "deleted_in_tim"
    if tim_state == 2 and incoming_state == 0:
        return "deleted_in_zip"
    return None


def build_content_conflict_blocks(
    entries: list[dict[str, Any]],
    incoming_by_id: dict[str, dict[str, Any]],
) -> list[dict[str, Any]]:
    """Build marker blocks for all content conflicts of a merge.

    :param entries: Entries from BlockMergeResult.entries.
    :param incoming_by_id: Incoming blocks by ID.
    :return: Marker blocks.
    """
    markers = []
    for entry in entries:
        conflict_type = content_conflict_type(entry)
        if conflict_type is None:
            continue
        block_id = str(entry["id"])
        incoming = (
            incoming_by_id.get(block_id) if conflict_type == "both_changed" else None
        )
        markers.append(build_content_conflict_block(conflict_type, block_id, incoming))
    return markers


def build_order_conflict_blocks(
    order_conflicts: list[dict[str, object]],
    blocks_by_id: dict[str, dict[str, Any]] | None = None,
) -> list[dict[str, Any]]:
    """Build marker blocks for all order conflicts of a merge.

    :param order_conflicts: Conflicts from merge_block_order.
    :param blocks_by_id: Merged blocks by ID, used to describe the ZIP position.
    :return: Marker blocks.
    """
    blocks_by_id = blocks_by_id or {}
    markers = []
    for c in order_conflicts:
        prev = str(c["incoming_prev"]) if c.get("incoming_prev") else None
        markers.append(
            build_order_conflict_block(
                str(c["id"]), prev, blocks_by_id.get(prev) if prev else None
            )
        )
    return markers


def _marker_key(block: dict[str, Any]) -> tuple[str, str, str] | None:
    """Return the identity of a marker block, or None if it is not a marker.

    Order markers are identified by the block and its ZIP predecessor, so a
    changed description of the predecessor does not create a new marker.
    Content markers are identified by their text, which shows the ZIP version.

    :param block: Block dictionary.
    :return: Tuple of (block ID, conflict type, predecessor ID or Markdown).
    """
    attrs = block.get("attrs")
    if not isinstance(attrs, dict) or not attrs.get(CONFLICT_ATTR):
        return None
    conflict_type = str(attrs.get(CONFLICT_TYPE_ATTR) or "")
    detail = (
        str(attrs.get(CONFLICT_AFTER_ATTR) or "")
        if conflict_type == "order"
        else str(block.get("md") or "").strip()
    )
    return str(attrs[CONFLICT_ATTR]), conflict_type, detail


def insert_conflict_markers(
    ordered_blocks: list[dict[str, Any]],
    markers: list[dict[str, Any]],
) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]:
    """Insert marker blocks right after the blocks they concern.

    A marker is skipped if an identical marker for the same block is already
    among ordered_blocks, so importing the same ZIP twice does not duplicate
    markers.

    :param ordered_blocks: Merged blocks in final order.
    :param markers: Marker blocks to insert.
    :return: Tuple of (blocks with markers, markers that were inserted).
    """
    existing = {key for b in ordered_blocks if (key := _marker_key(b)) is not None}
    markers_after: dict[str, list[dict[str, Any]]] = {}
    inserted: list[dict[str, Any]] = []
    for marker in markers:
        key = _marker_key(marker)
        if key is None or key in existing:
            continue
        existing.add(key)
        markers_after.setdefault(key[0], []).append(marker)
        inserted.append(marker)

    result: list[dict[str, Any]] = []
    for block in ordered_blocks:
        result.append(block)
        result.extend(markers_after.get(str(block.get("id") or ""), []))
    return result, inserted
