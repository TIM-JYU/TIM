"""Red TODO marker blocks for conflicts found while merging ZIP content into TIM.

A marker is a separate block placed right after the block it concerns. It
has the attributes zip_conflict=<block id> and zip_conflict_type=<type>.
The merged blocks themselves are never modified.
"""

from __future__ import annotations

import re
from typing import Any

from timApp.document.documentwriter import DocumentWriter
from timApp.document.randutils import random_id

_BACKTICKS_RE = re.compile(r"`{3,}")

CONFLICT_ATTR = "zip_conflict"
CONFLICT_TYPE_ATTR = "zip_conflict_type"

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


def _marker(block_id: str, conflict_type: str, md: str) -> dict[str, Any]:
    """Build a marker block with a new ID and conflict attributes."""
    return {
        "id": random_id(),
        "md": md,
        "attrs": {CONFLICT_ATTR: block_id, CONFLICT_TYPE_ATTR: conflict_type},
    }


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
    block_id: str, incoming_prev: str | None
) -> dict[str, Any]:
    """Build a red TODO block that is placed after a block with an order conflict.

    The link uses the paragraph ID, which TIM renders as the element ID, so the
    block it points to does not need to be modified.

    :param block_id: ID of the block whose TIM position was kept.
    :param incoming_prev: ID of the block before it in the ZIP, or None if it was first.
    :return: Block dictionary with a new ID and conflict marker attributes.
    """
    position = (
        f"after [this block](#{incoming_prev})"
        if incoming_prev
        else "at the beginning of the document"
    )
    md = f"[{ORDER_CONFLICT_MESSAGE.format(position=position)}]{{.red}}"
    return _marker(block_id, "order", md)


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
) -> list[dict[str, Any]]:
    """Build marker blocks for all order conflicts of a merge.

    :param order_conflicts: Conflicts from merge_block_order.
    :return: Marker blocks.
    """
    return [
        build_order_conflict_block(
            str(c["id"]),
            str(c["incoming_prev"]) if c.get("incoming_prev") else None,
        )
        for c in order_conflicts
    ]


def _marker_key(block: dict[str, Any]) -> tuple[str, str, str] | None:
    """Return (block ID, conflict type, Markdown) of a marker block, else None."""
    attrs = block.get("attrs")
    if not isinstance(attrs, dict) or not attrs.get(CONFLICT_ATTR):
        return None
    return (
        str(attrs[CONFLICT_ATTR]),
        str(attrs.get(CONFLICT_TYPE_ATTR) or ""),
        str(block.get("md") or "").strip(),
    )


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
