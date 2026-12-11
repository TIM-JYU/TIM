from dataclasses import dataclass


@dataclass
class OrderMergeResult:
    """Result of comparing block orders between updated TIM and Incoming lists."""

    ordered_ids: list[str]
    accepted: list[dict[str, object]]
    conflicts: list[dict[str, object]]


def _lcs_ids(seq_a: list[str], seq_b: list[str]) -> set[str]:
    """Return block IDs belonging to one Longest Common Subsequence."""
    n, m = len(seq_a), len(seq_b)
    dp = [[0] * (m + 1) for _ in range(n + 1)]
    for i in range(n - 1, -1, -1):
        for j in range(m - 1, -1, -1):
            if seq_a[i] == seq_b[j]:
                dp[i][j] = 1 + dp[i + 1][j + 1]
            else:
                dp[i][j] = max(dp[i + 1][j], dp[i][j + 1])

    lcs_set: set[str] = set()
    i = j = 0
    while i < n and j < m:
        if seq_a[i] == seq_b[j]:
            lcs_set.add(seq_a[i])
            i += 1
            j += 1
        elif dp[i + 1][j] >= dp[i][j + 1]:
            i += 1
        else:
            j += 1
    return lcs_set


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


def merge_block_order(
    base_ids: list[str], tim_ids: list[str], incoming_ids: list[str]
) -> OrderMergeResult:
    """Merge the block orders of TIM and Incoming using Base as the common ancestor.

    The TIM order is the starting point. For blocks found in both TIM and
    Incoming:

    - moved only in Incoming (relative to Base): use the Incoming position,
    - moved only in TIM, or in neither: keep the TIM position,
    - moved in both to different places: keep the TIM position and report
      an order conflict.

    Blocks found only in Incoming are placed after their nearest Incoming
    predecessor. A block counts as unmoved on a side if it belongs to the
    longest common subsequence of Base and that side.

    :param base_ids: Block IDs in Base order.
    :param tim_ids: Kept block IDs in TIM order.
    :param incoming_ids: Kept block IDs in Incoming order.
    :return: Merged order, accepted placements and order conflicts. Each
        conflict has "id" and "incoming_prev", the block before it in Incoming.
    """
    tim_set, inc_set = set(tim_ids), set(incoming_ids)
    common = tim_set & inc_set
    common_tim = [b for b in tim_ids if b in common]
    common_inc = [b for b in incoming_ids if b in common]
    base_common = [b for b in base_ids if b in common]
    in_base = set(base_common)
    tim_unmoved = _lcs_ids(base_common, [b for b in common_tim if b in in_base])
    inc_unmoved = _lcs_ids(base_common, [b for b in common_inc if b in in_base])

    accepted: list[dict[str, object]] = []
    conflicts: list[dict[str, object]] = []
    moved_by_incoming: set[str] = set()
    for bid in common_tim:
        moved_in_tim = bid not in tim_unmoved
        moved_in_inc = bid not in inc_unmoved
        if moved_in_inc and not moved_in_tim:
            moved_by_incoming.add(bid)
            accepted.append({"type": "incoming_move", "id": bid})
        elif moved_in_inc and moved_in_tim:
            tim_prev = _previous_common(common_tim, bid, common)
            inc_prev = _previous_common(common_inc, bid, common)
            if tim_prev == inc_prev:
                accepted.append({"type": "same_move", "id": bid})
            else:
                conflicts.append(
                    {"type": "order", "id": bid, "incoming_prev": inc_prev}
                )

    ordered = [b for b in tim_ids if b not in moved_by_incoming]
    for bid in incoming_ids:
        if bid not in tim_set or bid in moved_by_incoming:
            _insert_after_neighbour(ordered, bid, incoming_ids)
            if bid not in tim_set:
                accepted.append({"type": "incoming_only_placed", "id": bid})

    return OrderMergeResult(ordered_ids=ordered, accepted=accepted, conflicts=conflicts)
