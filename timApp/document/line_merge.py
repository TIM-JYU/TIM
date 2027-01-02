"""Line-level 3-way merge of one block's text, in the manner of diff3.

The texts of Base, TIM and Incoming are split into lines. A line of Base
that both TIM and Incoming kept is a stable point; the lines between two
stable points form a chunk. In a chunk changed on one side only, that
side's lines are taken. A chunk changed identically on both sides is taken
once. A chunk changed differently on both sides is a conflict. As in diff3,
changes on adjacent lines, or insertions at the same place, conflict.
"""

from dataclasses import dataclass
from difflib import SequenceMatcher
from typing import Any


@dataclass(frozen=True)
class MergeChunk:
    """A chunk of the merged lines.

    :param lines: Merged lines; for a conflict, the TIM lines.
    :param conflict: Whether TIM and Incoming changed these lines differently.
    :param base: Base lines of a conflict.
    :param incoming: Incoming lines of a conflict.
    """

    lines: list[str]
    conflict: bool = False
    base: tuple[str, ...] = ()
    incoming: tuple[str, ...] = ()


def _base_to_other(base: list[str], other: list[str]) -> list[int | None]:
    """Map each Base line to the index of the same line kept in other.

    :param base: Base lines.
    :param other: Changed lines.
    :return: For each Base line, its index in other or None if not kept.
    """
    mapping: list[int | None] = [None] * len(base)
    matcher = SequenceMatcher(None, base, other, autojunk=False)
    for i, j, n in matcher.get_matching_blocks():
        for k in range(n):
            mapping[i + k] = j + k
    return mapping


def merge3_lines(
    base: list[str], tim: list[str], incoming: list[str]
) -> list[MergeChunk]:
    """Merge lines changed from Base on both TIM and Incoming sides.

    :param base: Base lines.
    :param tim: TIM lines.
    :param incoming: Incoming lines.
    :return: Chunks in order; joined, their lines are the merged lines.
    """
    to_tim = _base_to_other(base, tim)
    to_incoming = _base_to_other(base, incoming)
    chunks: list[MergeChunk] = []
    i = t = n = 0
    while True:
        k = next(
            (
                k
                for k in range(i, len(base))
                if to_tim[k] is not None and to_incoming[k] is not None
            ),
            len(base),
        )
        if k < len(base):
            tk, nk = to_tim[k], to_incoming[k]
            assert tk is not None and nk is not None
        else:
            tk, nk = len(tim), len(incoming)
        b_part, t_part, n_part = base[i:k], tim[t:tk], incoming[n:nk]
        if t_part == b_part or t_part == n_part:
            chunks.append(MergeChunk(n_part))
        elif n_part == b_part:
            chunks.append(MergeChunk(t_part))
        else:
            chunks.append(MergeChunk(t_part, True, tuple(b_part), tuple(n_part)))
        if k == len(base):
            return [c for c in chunks if c.lines or c.conflict]
        chunks.append(MergeChunk([base[k]]))
        i, t, n = k + 1, tk + 1, nk + 1


def merge3_text(base: str, tim: str, incoming: str) -> str | None:
    """Merge a text changed on both sides, if the changes do not overlap.

    :param base: Base text.
    :param tim: TIM text.
    :param incoming: Incoming text.
    :return: Merged text, or None if some lines conflict.
    """
    chunks = merge3_lines(base.split("\n"), tim.split("\n"), incoming.split("\n"))
    if any(c.conflict for c in chunks):
        return None
    return "\n".join(line for c in chunks for line in c.lines)


def merge3_attrs(
    base: dict[str, Any], tim: dict[str, Any], incoming: dict[str, Any]
) -> dict[str, Any] | None:
    """Merge block attributes key by key in the same way as lines.

    :param base: Base attributes.
    :param tim: TIM attributes.
    :param incoming: Incoming attributes.
    :return: Merged attributes, or None if a key was changed differently.
    """
    missing = object()
    merged: dict[str, Any] = {}
    for key in [*tim, *(k for k in incoming if k not in tim)]:
        b, t, n = (d.get(key, missing) for d in (base, tim, incoming))
        if t == n or t == b:
            value = n
        elif n == b:
            value = t
        else:
            return None
        if value is not missing:
            merged[key] = value
    return merged
