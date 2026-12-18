from collections.abc import Callable
from enum import IntEnum
from typing import Any, TypeAlias
from dataclasses import dataclass, field
from timApp.document.block_order_compare import (
    OrderConflict,
    OrderMergeResult,
    OrderPlacement,
    merge_block_order,
)
from timApp.document.block_merge_warnings import (
    MergeSides,
    build_content_conflict_blocks,
    build_order_conflict_blocks,
    insert_conflict_markers,
)
from timApp.document.line_merge import merge3_attrs, merge3_text

Block: TypeAlias = dict[str, Any]
BlockIndexMap: TypeAlias = dict[str, int]
BlockMap: TypeAlias = dict[str, Block]
StateTriple: TypeAlias = tuple[int, int, int]

try:
    from flask_babel import gettext as _
except ImportError:  # pragma: no cover
    from gettext import gettext as _


@dataclass
class BlockMergeResult:
    """Combined output of 3-way content merge and block order comparison.

    :param entries: Per-block merge entries produced from MERGE_TABLE.
    :param content_conflicts: Entries flagged as content conflicts.
    :param order: Order comparison result with ordered_ids, accepted, and conflicts.
    """

    entries: list[dict[str, Any]]
    content_conflicts: list[dict[str, Any]] = field(default_factory=list)
    order: OrderMergeResult = field(
        default_factory=lambda: OrderMergeResult(
            ordered_ids=[], accepted=[], conflicts=[]
        )
    )

    @property
    def ordered_ids(self) -> list[str]:
        """Return the merged block ID sequence from order comparison."""
        return self.order.ordered_ids

    @property
    def accepted(self) -> list[OrderPlacement]:
        """Return accepted block placements and orderings."""
        return self.order.accepted

    @property
    def order_conflicts(self) -> list[OrderConflict]:
        """Return detected block ordering conflicts."""
        return self.order.conflicts


def _extract_candidate_ids(
    blocks: list[Block],
    *,
    drop_deleted: bool = True,
) -> list[str]:
    """Extract ordered block IDs from a merged candidate block list.

    :param blocks: Candidate block dictionaries from content merge.
    :param drop_deleted: If True, skip blocks marked as deleted.
    :return: Ordered list of block IDs, using a fallback key for blocks without an ID.
    """
    ids: list[str] = []
    for idx, block in enumerate(blocks):
        if drop_deleted and block.get("deleted"):
            continue
        raw_id = block.get("id")
        if isinstance(raw_id, str) and raw_id:
            block_id = raw_id
        elif raw_id is not None and str(raw_id):
            block_id = str(raw_id)
        else:
            block_id = f"__inc_new_{idx}"
        ids.append(block_id)
    return ids


class BlockState(IntEnum):
    """Block state code relative to Base: 0 = absent, 1 = same as Base, 2 = changed."""

    ABSENT = 0
    SAME_AS_BASE = 1
    CHANGED_FROM_BASE = 2


@dataclass(frozen=True)
class MergeContext:
    """Context passed to a merge handler function for a single block.

    :param block_id: Block identifier or synthetic id for a new incoming block.
    :param states: Mapping with 'base', 'tim', and 'incoming' 0/1/2 state codes.
    :param blocks: Mapping with 'base', 'tim', and 'incoming' Block or None.
    :param indices: Mapping with 'base', 'tim', and 'incoming' index or None.
    """

    block_id: str
    states: dict[str, int]
    blocks: dict[str, Block | None]
    indices: dict[str, int | None]


@dataclass(frozen=True)
class MergeResult:
    """Result returned by a merge handler function.

    :param block: Resulting block dictionary, or None when deleted.
    :param conflict: True if manual or conflict resolution is required.
    :param reason: Short outcome identifier for the applied rule.
    """

    block: Block | None
    conflict: bool = False
    reason: str = "ok"
    delete_from_tim: bool = False


MergeHandler: TypeAlias = Callable[[MergeContext], MergeResult]


def _normalize_attrs(attrs: Any) -> dict[str, str]:
    """Normalize paragraph attributes into a plain string dictionary.

    :param attrs: Raw attributes value from a block dictionary.
    :return: Dictionary mapping attribute keys to string values.
    """
    if not isinstance(attrs, dict):
        return {}
    return {str(k): str(v) for k, v in attrs.items() if v is not None}


def _block_content_key(block: Block) -> tuple[str, dict[str, str]]:
    """Extract comparable Markdown text and normalized attributes from a block.

    :param block: Block dictionary containing 'md' and optional 'attrs'.
    :return: Tuple of normalized Markdown string and attributes dictionary.
    """
    md = str(block.get("md") or "")
    attrs = _normalize_attrs(block.get("attrs"))
    return md, attrs


def same_blocks(first: list[Block], second: list[Block]) -> bool:
    """Return whether two block lists have the same IDs, content and order.

    :param first: Block dictionaries.
    :param second: Block dictionaries.
    :return: True if the lists are equal by ID, Markdown and attributes.
    """
    return [(str(b.get("id")), _block_content_key(b)) for b in first] == [
        (str(b.get("id")), _block_content_key(b)) for b in second
    ]


def same_contents(first: list[Block], second: list[Block]) -> bool:
    """Return whether two block lists have the same content, ignoring IDs.

    New blocks of an editor text get their IDs only when merged, so IDs
    must not count when a merge is compared with the editor text.

    :param first: Block dictionaries.
    :param second: Block dictionaries.
    :return: True if the lists are equal by Markdown and attributes.
    """
    return [_block_content_key(b) for b in first] == [
        _block_content_key(b) for b in second
    ]


def _build_id_index_map(
    blocks: list[Block],
    allow_missing_id: bool = False,
    missing_prefix: str = "__new_incoming_",
) -> tuple[BlockIndexMap, BlockMap]:
    """Build an id-to-index lookup dictionary and block map.

    :param blocks: Ordered list of block dictionaries.
    :param allow_missing_id: Whether blocks without an id get a synthetic key.
    :param missing_prefix: Prefix for synthetic keys when id is missing.
    :return: Tuple of (id_to_index, blocks_by_id).
    """
    id_to_index: BlockIndexMap = {}
    blocks_by_id: BlockMap = {}
    missing_counter = 0

    for idx, block in enumerate(blocks):
        raw_id = block.get("id")
        if raw_id:
            block_id = str(raw_id)
        elif allow_missing_id:
            block_id = f"{missing_prefix}{missing_counter}"
            missing_counter += 1
        else:
            continue

        if block_id not in id_to_index:
            id_to_index[block_id] = idx
            blocks_by_id[block_id] = block

    return id_to_index, blocks_by_id


def _compute_state(
    candidate: Block | None,
    base: Block | None,
) -> BlockState:
    """Compute 0/1/2 state for a TIM or Incoming block relative to Base.

    :param candidate: Block from TIM or Incoming, or None if absent.
    :param base: Corresponding block from Base, or None if absent.
    :return: BlockState (0 = absent, 1 = same as Base, 2 = changed from Base).
    """
    if candidate is None:
        return BlockState.ABSENT
    if base is None:
        return BlockState.CHANGED_FROM_BASE
    if _block_content_key(candidate) == _block_content_key(base):
        return BlockState.SAME_AS_BASE
    return BlockState.CHANGED_FROM_BASE


def classify_blocks(
    base_blocks: list[Block],
    tim_blocks: list[Block],
    incoming_blocks: list[Block],
) -> dict[str, Any]:
    """Build index maps and compute 0/1/2 states in (base, tim, incoming) order.

    :param base_blocks: Ordered Base block dictionaries.
    :param tim_blocks: Ordered TIM block dictionaries currently stored in TIM.
    :param incoming_blocks: Ordered Incoming block dictionaries.
    :return: Dictionary containing order, indices, blocks, and 0/1/2 states.
    """
    base_index, base_by_id = _build_id_index_map(base_blocks, allow_missing_id=False)
    tim_index, tim_by_id = _build_id_index_map(tim_blocks, allow_missing_id=False)
    incoming_index, incoming_by_id = _build_id_index_map(
        incoming_blocks, allow_missing_id=True, missing_prefix="__new_incoming_"
    )

    ordered_ids: list[str] = []
    seen: set[str] = set()
    for id_map in (incoming_index, tim_index, base_index):
        for block_id in id_map:
            if block_id not in seen:
                seen.add(block_id)
                ordered_ids.append(block_id)

    states: dict[str, dict[str, int]] = {}
    for block_id in ordered_ids:
        base_block = base_by_id.get(block_id)
        tim_block = tim_by_id.get(block_id)
        incoming_block = incoming_by_id.get(block_id)

        states[block_id] = {
            "base": int(
                BlockState.SAME_AS_BASE if base_block is not None else BlockState.ABSENT
            ),
            "tim": int(_compute_state(tim_block, base_block)),
            "incoming": int(_compute_state(incoming_block, base_block)),
        }

    return {
        "order": ordered_ids,
        "indices": {
            "base": base_index,
            "tim": tim_index,
            "incoming": incoming_index,
        },
        "blocks": {
            "base": base_by_id,
            "tim": tim_by_id,
            "incoming": incoming_by_id,
        },
        "states": states,
    }


# noinspection unused-parameter
def _handle_delete_from_tim(ctx: MergeContext) -> MergeResult:
    """Remove a block from TIM when it is unchanged in TIM but deleted in Incoming.

    :param ctx: Merge context for the current block.
    :return: MergeResult with block=None and delete_from_tim=True.
    """
    return MergeResult(
        block=None,
        conflict=False,
        reason="delete_from_tim",
        delete_from_tim=True,
    )


def _handle_keep_tim(ctx: MergeContext) -> MergeResult:
    """Keep the TIM block as the selected result.

    :param ctx: Merge context for the current block.
    :return: MergeResult containing the TIM block.
    """
    return MergeResult(block=ctx.blocks["tim"], conflict=False, reason="keep_tim")


def _handle_apply_incoming(ctx: MergeContext) -> MergeResult:
    """Apply the Incoming block as the selected result.

    :param ctx: Merge context for the current block.
    :return: MergeResult containing the Incoming block.
    """
    return MergeResult(
        block=ctx.blocks["incoming"], conflict=False, reason="apply_incoming"
    )


# noinspection unused-parameter
def _handle_delete(ctx: MergeContext) -> MergeResult:
    """Mark the block as deleted.

    :param ctx: Merge context for the current block.
    :return: MergeResult with block set to None.
    """
    return MergeResult(block=None, conflict=False, reason="delete")


def _handle_both_changed(ctx: MergeContext) -> MergeResult:
    """Resolve blocks changed from Base on both TIM and Incoming sides.

    Changes on different lines and in different attributes are merged; only
    overlapping changes are a conflict.

    :param ctx: Merge context for the current block.
    :return: MergeResult keeping identical changes, merging changes that do
        not overlap or flagging a conflict.
    """
    tim_block = ctx.blocks["tim"]
    incoming_block = ctx.blocks["incoming"]
    if (
        tim_block is not None
        and incoming_block is not None
        and _block_content_key(tim_block) == _block_content_key(incoming_block)
    ):
        return MergeResult(block=tim_block, conflict=False, reason="identical_change")
    merged = _merge_block_lines(ctx.blocks["base"], tim_block, incoming_block)
    if merged is not None:
        return MergeResult(block=merged, conflict=False, reason="merge_lines")
    return MergeResult(block=tim_block, conflict=True, reason="conflict_both_changed")


def _merge_block_lines(
    base: Block | None, tim: Block | None, incoming: Block | None
) -> Block | None:
    """Merge a block changed on both sides line by line, if possible.

    :param base: Base version of the block.
    :param tim: TIM version of the block.
    :param incoming: Incoming version of the block.
    :return: TIM block with the merged text and attributes, or None if
        there is no Base or the changes overlap.
    """
    if base is None or tim is None or incoming is None:
        return None
    attrs = merge3_attrs(
        *(b.get("attrs") or {} for b in (base, tim, incoming)),
    )
    if attrs is None:
        return None
    md = merge3_text(*(str(b.get("md") or "") for b in (base, tim, incoming)))
    if md is None:
        return None
    merged = {k: v for k, v in tim.items() if k != "t"}
    merged["md"] = md
    merged["attrs"] = attrs
    return merged


def _handle_conflict(ctx: MergeContext) -> MergeResult:
    """Flag a conflict when TIM and Incoming states clash.

    :param ctx: Merge context for the current block.
    :return: MergeResult marked as a conflict.
    """
    chosen = (
        ctx.blocks["tim"] if ctx.blocks["tim"] is not None else ctx.blocks["incoming"]
    )
    return MergeResult(block=chosen, conflict=True, reason="conflict")


def _imp(ctx: MergeContext) -> MergeResult:
    """Return a MergeResult with a red warning block for an impossible state.

    :param ctx: Merge context with block ID, 0/1/2 states, blocks, and indices.
    :return: MergeResult containing a red warning block and context details.
    """
    header = _(
        "Unexpected 3-way merge state combination (this should not occur). "
        "Inspect the details below and remove this red block."
    )
    details = (
        f"block_id={ctx.block_id!r}, "
        f"states={ctx.states!r}, "
        f"indices={ctx.indices!r}, "
        f"base={ctx.blocks.get('base')!r}, "
        f"tim={ctx.blocks.get('tim')!r}, "
        f"incoming={ctx.blocks.get('incoming')!r}"
    )
    red_block: Block = {
        "id": ctx.block_id,
        "md": f"{header}\n\n```text\n{details}\n```",
        "attrs": {
            "bg": "red",
            "conflict_type": "impossible_case",
        },
    }
    return MergeResult(
        block=red_block,
        conflict=True,
        reason="impossible_case",
    )


MERGE_TABLE: dict[StateTriple, MergeHandler] = {
    (0, 0, 0): _imp,
    (0, 0, 1): _imp,
    (0, 0, 2): _handle_apply_incoming,
    (0, 1, 0): _imp,
    (0, 1, 1): _imp,
    (0, 1, 2): _imp,
    (0, 2, 0): _handle_keep_tim,
    (0, 2, 1): _imp,
    (0, 2, 2): _handle_both_changed,
    (1, 0, 0): _handle_delete,
    (1, 0, 1): _handle_delete,
    (1, 0, 2): _handle_conflict,
    (1, 1, 0): _handle_delete_from_tim,
    (1, 1, 1): _handle_keep_tim,
    (1, 1, 2): _handle_apply_incoming,
    (1, 2, 0): _handle_conflict,
    (1, 2, 1): _handle_keep_tim,
    (1, 2, 2): _handle_both_changed,
    (2, 0, 0): _imp,
    (2, 0, 1): _imp,
    (2, 0, 2): _imp,
    (2, 1, 0): _imp,
    (2, 1, 1): _imp,
    (2, 1, 2): _imp,
    (2, 2, 0): _imp,
    (2, 2, 1): _imp,
    (2, 2, 2): _imp,
}


def _build_candidate_order_lists(
    entries: list[dict[str, Any]],
    tim_order: list[str],
    incoming_order: list[str],
    incoming_by_id: BlockMap,
) -> tuple[list[str], list[str]]:
    """Build candidate ID lists for New TIM and New Incoming from merge entries.

    New TIM keeps the kept TIM blocks in their TIM order. Blocks that exist
    only in Incoming are left to New Incoming, so that order comparison
    places them by their Incoming neighbors.

    :param entries: Merged block entries produced by MERGE_TABLE handling.
    :param tim_order: Block IDs in TIM order.
    :param incoming_order: Block IDs in Incoming order (including synthetic IDs).
    :param incoming_by_id: Mapping from block ID to Incoming block dictionary.
    :return: Tuple of (new_tim_ids, new_incoming_ids).
    """
    deleted_ids: set[str] = set()
    kept_ids: set[str] = set()

    for entry in entries:
        block_id = str(entry["id"])
        if entry["delete_from_tim"] or entry["action"] == "delete":
            deleted_ids.add(block_id)
            continue
        if entry["block"] is not None:
            kept_ids.add(block_id)

    new_tim_ids: list[str] = [
        block_id for block_id in tim_order if block_id in kept_ids
    ]

    new_incoming_ids: list[str] = [
        block_id
        for block_id in incoming_order
        if block_id in incoming_by_id and block_id not in deleted_ids
    ]

    return new_tim_ids, new_incoming_ids


def merge_blocks(
    base_blocks: list[Block],
    tim_blocks: list[Block],
    incoming_blocks: list[Block],
    *,
    include_order: bool = True,
) -> BlockMergeResult:
    """Merge Base, TIM, and Incoming blocks using 0/1/2 states and MERGE_TABLE.

    :param base_blocks: Ordered Base block dictionaries.
    :param tim_blocks: Ordered TIM block dictionaries currently stored in TIM.
    :param incoming_blocks: Ordered Incoming block dictionaries.
    :param include_order: Whether to compare New TIM and New Incoming block orders.
    :return: BlockMergeResult containing entries, content_conflicts, and order info.
    """
    classified = classify_blocks(base_blocks, tim_blocks, incoming_blocks)
    ordered_ids: list[str] = classified["order"]
    states: dict[str, dict[str, int]] = classified["states"]
    indices: dict[str, BlockIndexMap] = classified["indices"]
    blocks_by_side: dict[str, BlockMap] = classified["blocks"]

    entries: list[dict[str, Any]] = []
    content_conflicts: list[dict[str, Any]] = []

    for block_id in ordered_ids:
        block_states = states[block_id]
        triple: StateTriple = (
            block_states["base"],
            block_states["tim"],
            block_states["incoming"],
        )
        ctx = MergeContext(
            block_id=block_id,
            states=block_states,
            blocks={
                "base": blocks_by_side["base"].get(block_id),
                "tim": blocks_by_side["tim"].get(block_id),
                "incoming": blocks_by_side["incoming"].get(block_id),
            },
            indices={
                "base": indices["base"].get(block_id),
                "tim": indices["tim"].get(block_id),
                "incoming": indices["incoming"].get(block_id),
            },
        )
        handler = MERGE_TABLE.get(triple, _handle_conflict)
        result = handler(ctx)

        entry = {
            "id": block_id,
            "states": block_states,
            "triple": triple,
            "action": result.reason,
            "block": result.block,
            # Base, TIM and Incoming versions, for conflict markers.
            "blocks": ctx.blocks,
            "delete_from_tim": result.delete_from_tim,
            "conflict": result.conflict,
        }
        entries.append(entry)
        if result.conflict:
            content_conflicts.append(entry)

    if not include_order:
        return BlockMergeResult(
            entries=entries,
            content_conflicts=content_conflicts,
        )

    new_tim_ids, new_incoming_ids = _build_candidate_order_lists(
        entries=entries,
        tim_order=list(indices["tim"].keys()),
        incoming_order=list(indices["incoming"].keys()),
        incoming_by_id=blocks_by_side["incoming"],
    )
    order_result = merge_block_order(
        list(indices["base"].keys()), new_tim_ids, new_incoming_ids
    )

    return BlockMergeResult(
        entries=entries,
        content_conflicts=content_conflicts,
        order=order_result,
    )


def _chosen_blocks(merge_result: BlockMergeResult) -> BlockMap:
    """Collect the block selected by MERGE_TABLE for each kept block ID.

    Blocks are copied so that later steps (e.g. order warnings) do not modify
    the caller's TIM or Incoming block dictionaries.

    :param merge_result: Result of merge_blocks.
    :return: Mapping from block ID (or synthetic ID) to the selected block.
    """
    chosen: BlockMap = {}
    for entry in merge_result.entries:
        block = entry["block"]
        if block is not None:
            chosen[str(entry["id"])] = dict(block)
    return chosen


def build_merged_blocks(
    base_blocks: list[dict[str, Any]],
    tim_blocks: list[dict[str, Any]],
    incoming_blocks: list[dict[str, Any]],
    sides: MergeSides = MergeSides(),
) -> tuple[list[dict[str, Any]], list[dict[str, Any]], BlockMergeResult]:
    """Merge blocks with MERGE_TABLE, order them and add conflict marker blocks.

    The content of each block is the one chosen by its MERGE_TABLE handler and
    the order comes from merge_block_order. A red TODO marker is placed after
    every block with a content or order conflict, unless an identical marker
    is already there. The markers are inside final_blocks and are also
    returned separately for reporting.

    :param base_blocks: Common base block list from 3-way merge.
    :param tim_blocks: Current TIM block list.
    :param incoming_blocks: Incoming block list to merge into TIM.
    :param sides: Names of the sides, for marker texts.
    :return: Tuple of (final_blocks, new_marker_blocks, merge_result).
    """
    from timApp.document.in_block_conflicts import apply_in_block_conflicts

    merge_result = merge_blocks(base_blocks, tim_blocks, incoming_blocks)
    chosen = _chosen_blocks(merge_result)
    # Line conflicts are marked inside their blocks where possible.
    in_block = apply_in_block_conflicts(merge_result.entries, chosen, sides)
    ordered_blocks = [
        chosen[block_id] for block_id in merge_result.ordered_ids if block_id in chosen
    ]

    _, incoming_by_id = _build_id_index_map(incoming_blocks)
    markers = build_content_conflict_blocks(
        [e for e in merge_result.entries if str(e["id"]) not in in_block],
        incoming_by_id,
        sides,
    ) + build_order_conflict_blocks(merge_result.order_conflicts, chosen, sides)
    final_blocks, new_markers = insert_conflict_markers(ordered_blocks, markers)
    return final_blocks, new_markers, merge_result


def summarize_merge(merge_result: BlockMergeResult) -> dict[str, int]:
    """Count what a merge changed in TIM, for reporting to the user.

    :param merge_result: Result of merge_blocks.
    :return: Counts of blocks changed, added and deleted by Incoming, blocks
        moved to their Incoming position, and content and order conflicts.
    """
    actions = [
        (e.get("action"), tuple(e.get("triple") or ())) for e in merge_result.entries
    ]
    return {
        "changed": sum(
            1
            for a, t in actions
            if (a == "apply_incoming" and t == (1, 1, 2)) or a == "merge_lines"
        ),
        "added": sum(1 for a, t in actions if a == "apply_incoming" and t == (0, 0, 2)),
        "deleted": sum(1 for a, _ in actions if a == "delete_from_tim"),
        "moved": sum(
            1 for a in merge_result.accepted if a.get("type") == "incoming_move"
        ),
        "conflicts": len(merge_result.content_conflicts)
        + len(merge_result.order_conflicts),
    }
