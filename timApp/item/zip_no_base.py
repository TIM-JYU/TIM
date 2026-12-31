"""Merging a document of a ZIP when the common version is not known.

That is so when the ZIP comes from another TIM without an earlier sync, or has
only files without metadata. The change log of the document then tells of each
block that differs which side changed it. If it does not, the block is a
conflict, so that no change is lost without a notice.
"""

import json
from collections.abc import Iterable
from dataclasses import dataclass, field
from datetime import datetime, timezone
from typing import Any

from timApp.document.block_merge import build_merged_blocks, same_blocks
from timApp.document.block_merge_warnings import MergeSides, insert_conflict_markers
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.document.in_block_conflicts import without_conflict_class
from timApp.document.randutils import hashfunc

Block = dict[str, Any]


@dataclass
class BlockHistory:
    """What the change log of a document tells of one block."""

    arrived: datetime | None = None
    """When the block was last added to the document, or None if not known."""

    versions: list[str] = field(default_factory=list)
    """Hashes of the texts that the block has had, if it has been changed."""


def read_block_history(
    document: Document, par_ids: Iterable[str]
) -> dict[str, BlockHistory]:
    """Read from the change log what has happened to blocks.

    :param document: The document.
    :param par_ids: Ids of the blocks.
    :return: The history of each block by id.
    """
    history = {par_id: BlockHistory() for par_id in par_ids}
    log_path = document.getlogfilename()
    if not history or not log_path.is_file():
        return history
    with log_path.open("r", encoding="utf-8") as f:
        # The newest change is first.
        for line in f:
            if not line.strip():
                continue
            entry = json.loads(line)
            block = history.get(entry.get("par_id"))
            if block is None:
                continue
            if entry.get("op") == "Modified":
                params = entry.get("op_params") or {}
                block.versions += [
                    params[name]
                    for name in ("new_hash", "old_hash")
                    if params.get(name)
                ]
            elif entry.get("op") in ("Added", "Inserted") and block.arrived is None:
                time = datetime.fromisoformat(str(entry["time"]))
                block.arrived = (
                    time if time.tzinfo else time.replace(tzinfo=timezone.utc)
                )
    return history


def was_here(document: Document, incoming: Block, versions: list[str]) -> bool:
    """Tell whether a block has had the text and attributes of a ZIP block.

    :param document: The document.
    :param incoming: The block of the ZIP.
    :param versions: Hashes of the texts that the block has had.
    :return: True if one of them is the same.
    """
    attrs = incoming.get("attrs") or None
    if hashfunc(str(incoming.get("md") or ""), attrs) in versions:
        return True
    if attrs is None:
        return False
    # The hash depends on the order of the attributes, so the texts are compared.
    return any(
        DocParagraph.is_stored(document, incoming["id"], version)
        and same_blocks(
            [DocParagraph.get(document, incoming["id"], version).dict()], [incoming]
        )
        for version in dict.fromkeys(versions)
    )


@dataclass
class SettledBlocks:
    """The blocks of a ZIP after the ones that differ here are decided."""

    blocks: list[Block]
    """The blocks of the ZIP in its order, with the chosen content, and the notes
    of the conflicts that cannot be marked inside their block."""

    changed: int = 0
    """How many blocks here get the content of the ZIP."""

    conflicts: int = 0
    """How many blocks are conflicts."""


def settle_blocks(
    document: Document,
    incoming: list[Block],
    existing: list[DocParagraph],
    modified: datetime,
    sides: MergeSides,
) -> SettledBlocks:
    """Decide the blocks that are both here and in a ZIP but differ.

    If the block here has had the text of the ZIP, only this side has changed it,
    and it is kept. If the block has not been changed here and the file was saved
    after it came here, only the ZIP side has changed it, and its text is taken.
    Otherwise the block is a conflict.

    :param document: The document.
    :param incoming: The blocks of the ZIP, all with an id.
    :param existing: The blocks here.
    :param modified: When the file in the ZIP was saved.
    :param sides: Names of the sides, for the notes.
    :return: The decided blocks.
    """
    here = {p.get_id(): p.dict() for p in existing}
    history = read_block_history(
        document,
        [
            b["id"]
            for b in incoming
            if b["id"] in here and not same_blocks([here[b["id"]]], [b])
        ],
    )
    settled = SettledBlocks([])
    for block in incoming:
        ours = here.get(block["id"])
        past = history.get(block["id"])
        if ours is None:
            settled.blocks.append(block)
        elif past is None or was_here(document, block, past.versions):
            settled.blocks.append(ours)
        elif not past.versions and past.arrived and modified > past.arrived:
            settled.blocks.append(block)
            settled.changed += 1
        else:
            settled.blocks += mark_conflict(ours, block, existing, sides)
            settled.conflicts += 1
    return settled


def mark_conflict(
    ours: Block, incoming: Block, existing: list[DocParagraph], sides: MergeSides
) -> list[Block]:
    """Mark a block as a conflict of two texts without an original text.

    :param ours: The block here.
    :param incoming: The block of the ZIP.
    :param existing: The blocks here; a note that they have already is not made
        again.
    :param sides: Names of the sides.
    :return: The block with both texts, or the block here and a note after it, if
        the attributes differ too.
    """
    # An empty original makes the whole texts differ.
    empty = {**incoming, "md": "", "t": ""}
    # The block here may have the class of a conflict that was marked earlier.
    ours_attrs, other_attrs = (
        without_conflict_class(b.get("attrs") or {}) for b in (ours, incoming)
    )
    base = [empty] if ours_attrs == other_attrs else []
    blocks, _new_notes, _result = build_merged_blocks(base, [ours], [incoming], sides)
    marked, notes = blocks[:1], blocks[1:]
    return marked + insert_conflict_markers([p.dict() for p in existing], notes)[1]
