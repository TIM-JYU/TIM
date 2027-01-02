from dataclasses import dataclass
from typing import TypedDict


class OrderPlacement(TypedDict):
    """A block placed by the order merge: type is incoming_move or incoming_only_placed."""

    type: str
    id: str


class OrderConflict(TypedDict):
    """A block moved differently in TIM and Incoming; its TIM position was kept."""

    type: str
    id: str
    incoming_prev: str | None
    # The blocks before it in TIM and in Base, of the blocks in both TIM and
    # Incoming; None if it was first.
    tim_prev: str | None
    base_prev: str | None


@dataclass
class OrderMergeResult:
    """Result of comparing block orders between updated TIM and Incoming lists."""

    ordered_ids: list[str]
    accepted: list[OrderPlacement]
    conflicts: list[OrderConflict]


def _lcs_ids(seq_a: list[str], seq_b: list[str]) -> set[str]:
    """Return block IDs belonging to one longest common subsequence of two orders."""
    n, m = len(seq_a), len(seq_b)
    dp = [[0] * (m + 1) for _ in range(n + 1)]
    for i in range(n - 1, -1, -1):
        for j in range(m - 1, -1, -1):
            if seq_a[i] == seq_b[j]:
                dp[i][j] = 1 + dp[i + 1][j + 1]
            else:
                dp[i][j] = max(dp[i + 1][j], dp[i][j + 1])
    result: set[str] = set()
    i = j = 0
    while i < n and j < m:
        if seq_a[i] == seq_b[j]:
            result.add(seq_a[i])
            i += 1
            j += 1
        elif dp[i + 1][j] >= dp[i][j + 1]:
            i += 1
        else:
            j += 1
    return result


def _previous_common(seq: list[str], block_id: str, common: set[str]) -> str | None:
    """Return the nearest block before block_id in seq that is in common."""
    idx = seq.index(block_id)
    for prev in reversed(seq[:idx]):
        if prev in common:
            return prev
    return None


def _insert_after_neighbour(
    ordered: list[str], block_id: str, source_order: list[str]
) -> None:
    """Insert block_id after its nearest predecessor in source_order that is in ordered.

    If no predecessor is placed, insert it before its nearest placed successor,
    or append it when neither exists.

    :param ordered: Result order being built; modified in place.
    :param block_id: Block to insert.
    :param source_order: Order whose placement is followed.
    """
    placed = set(ordered)
    idx = source_order.index(block_id)
    for prev in reversed(source_order[:idx]):
        if prev in placed:
            ordered.insert(ordered.index(prev) + 1, block_id)
            return
    for nxt in source_order[idx + 1 :]:
        if nxt in placed:
            ordered.insert(ordered.index(nxt), block_id)
            return
    ordered.append(block_id)


def _classify_pairs(
    base_ids: list[str], common: list[str], incoming_ids: list[str]
) -> tuple[list[set[int]], list[set[int]], set[int]]:
    """Find which side changed the order of each pair of blocks in both TIM and Incoming.

    :param base_ids: Block IDs in Base order.
    :param common: Blocks found in both TIM and Incoming, in TIM order.
    :param incoming_ids: Block IDs in Incoming order.
    :return: Tuple of (tim_only, zip_only, unknown). tim_only[k] and zip_only[k]
        hold the indices of blocks whose order relative to common[k] only TIM or
        only Incoming changed. unknown holds blocks not in Base whose order
        TIM and Incoming disagree on.
    """
    n = len(common)
    inc_pos = {b: i for i, b in enumerate(incoming_ids)}
    base_pos = {b: i for i, b in enumerate(base_ids)}
    tim_only: list[set[int]] = [set() for _ in range(n)]
    zip_only: list[set[int]] = [set() for _ in range(n)]
    unknown: set[int] = set()
    for i in range(n):
        a = common[i]
        for j in range(i + 1, n):
            b = common[j]
            if inc_pos[a] < inc_pos[b]:
                continue  # same order as in TIM
            if a not in base_pos or b not in base_pos:
                unknown.add(j if b not in base_pos else i)
            elif base_pos[a] < base_pos[b]:
                zip_only[i].add(j)
                zip_only[j].add(i)
            else:
                tim_only[i].add(j)
                tim_only[j].add(i)
    return tim_only, zip_only, unknown


def _order_from_pairs(
    common: list[str], zip_only: list[set[int]], forced: set[int]
) -> list[str] | None:
    """Return the order that satisfies the orders of all pairs, or None if there is a cycle.

    The order of two blocks is taken from Incoming if only Incoming changed
    it and neither block is forced; otherwise it is taken from TIM.

    :param common: Blocks in TIM order.
    :param zip_only: For each block, the blocks whose order relative to it
        only Incoming changed.
    :param forced: Blocks that keep their TIM order relative to all others.
    :return: Merged order of common, or None.
    """
    n = len(common)
    wins = [0] * n  # number of blocks each block must precede
    for i in range(n):
        for j in range(i + 1, n):
            if j in zip_only[i] and i not in forced and j not in forced:
                wins[j] += 1
            else:
                wins[i] += 1
    # The orders of all pairs are consistent exactly when the win counts
    # are all different; the order is then by decreasing win count.
    if sorted(wins) != list(range(n)):
        return None
    return [common[k] for k in sorted(range(n), key=lambda k: -wins[k])]


def merge_block_order(
    base_ids: list[str], tim_ids: list[str], incoming_ids: list[str]
) -> OrderMergeResult:
    """Merge the block orders of TIM and Incoming using Base as the common ancestor.

    For each two blocks found in both TIM and Incoming, the side that changed
    their order relative to Base wins; if no side or both sides changed it,
    TIM and Incoming agree. If these orders are consistent, they define the
    result and there are no conflicts.

    If they contradict each other (for example TIM moved a block to the
    beginning and Incoming moved it to the end), a block whose order relative
    to other blocks was changed by both sides keeps its TIM order and is
    reported as an order conflict; this is repeated until the orders are
    consistent.

    Blocks found only in TIM are placed after their nearest TIM predecessor,
    and blocks found only in Incoming after their nearest Incoming predecessor.

    :param base_ids: Block IDs in Base order.
    :param tim_ids: Kept block IDs in TIM order.
    :param incoming_ids: Kept block IDs in Incoming order.
    :return: Merged order, accepted placements and order conflicts. Each
        conflict has "id" and the blocks before it in Incoming, TIM and Base.
    """
    tim_set, inc_set = set(tim_ids), set(incoming_ids)
    common = [b for b in tim_ids if b in inc_set]
    common_set = set(common)
    common_inc = [b for b in incoming_ids if b in tim_set]
    tim_only, zip_only, conflict_idx = _classify_pairs(base_ids, common, incoming_ids)

    forced = set(conflict_idx)
    ordered = _order_from_pairs(common, zip_only, forced)
    while ordered is None:
        candidates = [
            k
            for k in range(len(common))
            if k not in forced and tim_only[k] and zip_only[k]
        ]
        if not candidates:
            # Should not happen; fall back to the TIM order.
            conflict_idx |= {k for k, pairs in enumerate(zip_only) if pairs - forced}
            ordered = list(common)
            break
        k = max(
            candidates,
            key=lambda c: (len(tim_only[c]) * len(zip_only[c] - forced), -c),
        )
        forced.add(k)
        conflict_idx.add(k)
        ordered = _order_from_pairs(common, zip_only, forced)

    conflicts: list[OrderConflict] = [
        {
            "type": "order",
            "id": common[k],
            "incoming_prev": _previous_common(common_inc, common[k], common_set),
            "tim_prev": _previous_common(common, common[k], common_set),
            "base_prev": (
                _previous_common(base_ids, common[k], common_set)
                if common[k] in base_ids
                else None
            ),
        }
        for k in sorted(conflict_idx)
    ]
    # Report the fewest blocks whose moves turn the TIM order into the result.
    # Which of equally long alternatives is reported is arbitrary.
    unmoved = _lcs_ids(common, ordered)
    accepted: list[OrderPlacement] = [
        {"type": "incoming_move", "id": bid} for bid in common if bid not in unmoved
    ]

    for bid in tim_ids:
        if bid not in inc_set:
            _insert_after_neighbour(ordered, bid, tim_ids)
    for bid in incoming_ids:
        if bid not in tim_set:
            _insert_after_neighbour(ordered, bid, incoming_ids)
            accepted.append({"type": "incoming_only_placed", "id": bid})

    return OrderMergeResult(ordered_ids=ordered, accepted=accepted, conflicts=conflicts)
