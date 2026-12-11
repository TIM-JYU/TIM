from __future__ import annotations

import re
from typing import TYPE_CHECKING, Any

if TYPE_CHECKING:
    from timApp.document.block_merge import BlockMergeResult

_ANCHOR_RE = re.compile(r"(?:^|[\s{])#([A-Za-z0-9_-]+)")


def _to_str_id(value: Any) -> str:
    """Convert a block identifier value into a clean string or empty string."""
    if value is None:
        return ""
    if isinstance(value, str):
        return value
    return str(value)


def ensure_block_anchor(block_markdown: str, block_id: str) -> tuple[str, str]:
    """Ensure a block header contains a #name anchor and return (Markdown, anchor).

    :param block_markdown: Markdown text of the block, including any header attributes.
    :param block_id: Identifier of the block used when generating fallback anchor ``block<id>``.
    :return: Tuple of updated block Markdown and the resolved anchor name without '#'.
    """
    lines = block_markdown.splitlines()
    if not lines:
        return block_markdown, f"block{block_id}"

    header = lines[0]
    match = _ANCHOR_RE.search(header)
    if match:
        return block_markdown, match.group(1)

    anchor = f"block{block_id}"
    if "{" in header and "}" in header:
        lines[0] = header.replace("{", f"{{#{anchor} ", 1)
    else:
        lines[0] = f"{header} {{#{anchor}}}"

    return "\n".join(lines), anchor


def build_red_warning_block(
    conflict: dict[str, Any],
    target_anchor: str,
) -> dict[str, Any]:
    """Build a non-destructive red TIM warning block for an order conflict.

    :param conflict: Conflict dictionary from order comparison describing the loser and winner.
    :param target_anchor: Anchor name (without leading '#') pointing to the winning block.
    :return: Block dictionary representing the red warning block in TIM.
    """
    loser_id = str(conflict.get("loser_id") or conflict.get("tim_id") or "")
    winner_id = str(conflict.get("winner_id") or conflict.get("incoming_id") or "")
    warning_id = f"warn_{loser_id}_{winner_id}".strip("_") or "warn_order_conflict"

    md = (
        f"Lohkon järjestys muuttui päivityksessä: lohko on siirretty kohtaan "
        f"[#{target_anchor}](#{target_anchor}). Tarkista kohta ja poista tämä punainen "
        f"huomiolohko, kun tarkistus on valmis."
    )

    return {
        "id": warning_id,
        "md": md,
        "attrs": {
            "bg": "red",
            "conflict_type": "order",
            "loser_id": loser_id,
            "winner_id": winner_id,
            "target_anchor": target_anchor,
        },
    }


def apply_order_conflict_warnings(
    merge_result: BlockMergeResult,
    blocks_by_id: dict[str, dict[str, Any]],
) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]:
    """Ensure anchors on winning blocks and build red warning blocks for conflicts.

    :param merge_result: Combined result containing ordered_ids and order_conflicts.
    :param blocks_by_id: Mapping from block ID to block dictionary containing 'md'.
    :return: Tuple of (ordered_blocks_with_anchors, warning_blocks).
    """
    warning_blocks: list[dict[str, Any]] = []
    warnings_after_loser: dict[str, list[dict[str, Any]]] = {}

    for conflict in merge_result.order_conflicts:
        winner_id = _to_str_id(conflict.get("winner_id")) or _to_str_id(
            conflict.get("incoming_id")
        )
        loser_id = _to_str_id(conflict.get("loser_id")) or _to_str_id(
            conflict.get("tim_id")
        )

        anchor = f"block{winner_id}" if winner_id else "block"
        winner_block = blocks_by_id.get(winner_id)
        if winner_block is not None:
            raw_md = str(winner_block.get("md") or "")
            updated_md, anchor = ensure_block_anchor(raw_md, winner_id)
            winner_block["md"] = updated_md

        warning_block = build_red_warning_block(conflict, anchor)
        warning_blocks.append(warning_block)
        if loser_id:
            warnings_after_loser.setdefault(loser_id, []).append(warning_block)

    ordered_blocks: list[dict[str, Any]] = []
    for block_id in merge_result.ordered_ids:
        block = blocks_by_id.get(block_id)
        if block is not None:
            ordered_blocks.append(block)
        if block_id in warnings_after_loser:
            ordered_blocks.extend(warnings_after_loser[block_id])

    return ordered_blocks, warning_blocks
