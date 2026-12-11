"""Visible warning blocks for conflicts found while merging ZIP content into TIM."""

from __future__ import annotations

import re
from typing import Any

from timApp.document.documentwriter import DocumentWriter
from timApp.document.randutils import random_id

CONFLICT_ATTR = "zip_conflict"
CONFLICT_TYPE_ATTR = "zip_conflict_type"

_BACKTICKS_RE = re.compile(r"`+")

_MESSAGES = {
    "content": (
        "TODO: Conflict: this block was changed both in TIM and in the ZIP. "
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
    "order": (
        "TODO: Conflict: the block above was moved both in TIM and in the ZIP. "
        "The TIM position was kept; in the ZIP it was {position}. Move the block "
        "if needed and delete this block."
    ),
}


def _fence(text: str) -> str:
    """Wrap text in a code fence longer than any backtick run inside it."""
    longest = max((len(m) for m in _BACKTICKS_RE.findall(text)), default=0)
    ticks = "`" * max(3, longest + 1)
    return f"{ticks}\n{text}\n{ticks}"


def block_source(block: dict[str, Any]) -> str:
    """Return a block as TIM Markdown including its attributes."""
    return DocumentWriter([block]).get_text().strip("\n")  # type: ignore[no-untyped-call]


def build_conflict_block(
    conflict_type: str,
    block_id: str,
    incoming: dict[str, Any] | None = None,
    position: str = "",
) -> dict[str, Any]:
    """Build a red TODO block describing a merge conflict of one block.

    :param conflict_type: One of content, deleted_in_tim, deleted_in_zip or order.
    :param block_id: ID of the block the conflict concerns.
    :param incoming: Incoming block shown to the user for content conflicts.
    :param position: Description of the block's position in the ZIP for order conflicts.
    :return: Block dictionary with a new ID and conflict marker attributes.
    """
    message = _MESSAGES[conflict_type].format(position=position)
    md = f"[{message}]{{.red}}"
    if incoming is not None:
        md += "\n\n" + _fence(block_source(incoming))
    return {
        "id": random_id(),
        "md": md,
        "attrs": {CONFLICT_ATTR: block_id, CONFLICT_TYPE_ATTR: conflict_type},
    }


def conflict_key(block: dict[str, Any]) -> tuple[str, str] | None:
    """Return (block ID, conflict type) if the block is a conflict marker."""
    attrs = block.get("attrs")
    if not isinstance(attrs, dict) or not attrs.get(CONFLICT_ATTR):
        return None
    return str(attrs[CONFLICT_ATTR]), str(attrs.get(CONFLICT_TYPE_ATTR) or "")
