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


def _find_anchors(
    seq: list[str], target_id: str, common_set: set[str]
) -> tuple[str | None, str | None]:
    """Find nearest previous and next common block IDs around target_id in seq."""
    idx = seq.index(target_id)
    prev_anchor: str | None = None
    for i in range(idx - 1, -1, -1):
        if seq[i] in common_set:
            prev_anchor = seq[i]
            break

    next_anchor: str | None = None
    for i in range(idx + 1, len(seq)):
        if seq[i] in common_set:
            next_anchor = seq[i]
            break

    return prev_anchor, next_anchor


def _insert_relative(
    ordered: list[str],
    block_id: str,
    prev_anchor: str | None,
    next_anchor: str | None,
) -> None:
    """Insert block_id into ordered relative to nearest common anchors."""
    if block_id in ordered:
        return

    if prev_anchor is not None and prev_anchor in ordered:
        pos = ordered.index(prev_anchor) + 1
        if next_anchor is not None and next_anchor in ordered:
            next_pos = ordered.index(next_anchor)
            if pos > next_pos:
                pos = next_pos
        ordered.insert(pos, block_id)
        return

    if next_anchor is not None and next_anchor in ordered:
        pos = ordered.index(next_anchor)
        ordered.insert(pos, block_id)
        return

    ordered.append(block_id)


def compare_block_orders(
    tim_ids: list[str], incoming_ids: list[str]
) -> OrderMergeResult:
    """Compare block order between new TIM and new Incoming ID lists."""
    tim_pos = {bid: idx for idx, bid in enumerate(tim_ids)}
    inc_pos = {bid: idx for idx, bid in enumerate(incoming_ids)}

    common_in_tim = [bid for bid in tim_ids if bid in inc_pos]
    common_in_inc = [bid for bid in incoming_ids if bid in tim_pos]
    common_set = set(common_in_tim)

    accepted: list[dict[str, object]] = []
    conflicts: list[dict[str, object]] = []

    # 1. Detect pairwise order inversions among common blocks.
    conflicting_ids: set[str] = set()
    for i, a in enumerate(common_in_tim):
        for b in common_in_tim[i + 1 :]:
            tim_a_before_b = tim_pos[a] < tim_pos[b]
            inc_a_before_b = inc_pos[a] < inc_pos[b]
            if tim_a_before_b != inc_a_before_b:
                conflicts.append(
                    {
                        "type": "order_swap",
                        "pair": (a, b),
                        "tim_order": (a, b) if tim_a_before_b else (b, a),
                        "incoming_order": (a, b) if inc_a_before_b else (b, a),
                    }
                )
                conflicting_ids.add(a)
                conflicting_ids.add(b)
            else:
                accepted.append(
                    {
                        "type": "pair_order",
                        "pair": (a, b),
                        "order": (a, b) if tim_a_before_b else (b, a),
                    }
                )

    # 2. Seed ordered list with LCS backbone from TIM order.
    lcs_set = _lcs_ids(common_in_tim, common_in_inc)
    ordered: list[str] = [bid for bid in common_in_tim if bid in lcs_set]
    for bid in ordered:
        accepted.append({"type": "backbone", "id": bid})

    # 3. Place remaining common blocks (moved / conflicting) using TIM anchors first.
    for bid in common_in_tim:
        if bid in ordered:
            continue
        prev_a, next_a = _find_anchors(tim_ids, bid, common_set)
        _insert_relative(ordered, bid, prev_a, next_a)
        if bid not in conflicting_ids:
            accepted.append(
                {
                    "type": "reordered_placed",
                    "id": bid,
                    "prev_anchor": prev_a,
                    "next_anchor": next_a,
                }
            )

    # 4. Place blocks unique to TIM or Incoming using their respective anchors.
    for bid in tim_ids:
        if bid not in inc_pos:
            prev_a, next_a = _find_anchors(tim_ids, bid, common_set)
            _insert_relative(ordered, bid, prev_a, next_a)
            accepted.append(
                {
                    "type": "tim_only_placed",
                    "id": bid,
                    "prev_anchor": prev_a,
                    "next_anchor": next_a,
                }
            )

    for bid in incoming_ids:
        if bid not in tim_pos:
            prev_a, next_a = _find_anchors(incoming_ids, bid, common_set)
            _insert_relative(ordered, bid, prev_a, next_a)
            accepted.append(
                {
                    "type": "incoming_only_placed",
                    "id": bid,
                    "prev_anchor": prev_a,
                    "next_anchor": next_a,
                }
            )

    return OrderMergeResult(
        ordered_ids=ordered,
        accepted=accepted,
        conflicts=conflicts,
    )
