"""What a ZIP import does to a whole document.

This is the document level of the merge. The states are the same as those of the
blocks in block_merge.MERGE_TABLE, for the document in the Base, here (TIM) and
in the ZIP:

* 0: the document is missing,
* 1: the document is the same as in the Base,
* 2: the document differs from the Base, or there is no Base.

The Base is the version that both sides had last. It is 0 if there was none or
it is not known, and otherwise 1.

Every triple is listed, so that no case is forgotten. Those that cannot happen
are _imp: a Base cannot differ from itself, and without a Base nothing can be
the same as it.

A side that has not been examined counts as changed (2): then the document is
merged and never deleted, and the merge gives the same result.

Only the content decides here. Rights, names, aliases, files and structure
errors are checked separately, and they may stop an action.
"""

from enum import Enum


class Action(Enum):
    """What is done to a document."""

    NOTHING = "nothing"
    """There is nothing to do: the sides agree."""

    CREATE = "create"
    """Create the document from the ZIP."""

    CREATE_AGAIN = "create_again"
    """Deleted here but changed in the ZIP: create it again from the ZIP."""

    NOT_RECREATED = "not_recreated"
    """Deleted here and not changed in the ZIP: leave it deleted."""

    TAKE_ZIP = "take_zip"
    """Changed only in the ZIP: take the changes."""

    KEEP = "keep"
    """Changed only here, or new here: keep it as it is."""

    MERGE = "merge"
    """Changed on both sides: merge the blocks with MERGE_TABLE."""

    MERGE_WITHOUT_BASE = "merge_without_base"
    """On both sides without a common Base: merge the blocks without it."""

    TRASH = "trash"
    """Deleted on the ZIP side and not changed here: move it to the trash."""

    KEEP_AND_REPORT = "keep_and_report"
    """Deleted on the ZIP side but changed here: keep it and tell the user."""

    REPLACE = "replace"
    """Forced: give the document the content of the ZIP without merging."""

    IMPOSSIBLE = "impossible"
    """The states cannot happen. The document must be left alone and reported."""


class OtherSide(Enum):
    """What a sync then does on the side that sent the ZIP."""

    NOTHING = "nothing"
    """The side has the result already."""

    TAKE = "take"
    """Take the result of this side to the document."""

    CREATE = "create"
    """Create the document from the result of this side."""

    TRASH = "trash"
    """Delete the document, as it was deleted here."""

    IMPOSSIBLE = "impossible"
    """The states cannot happen."""


DocumentStates = tuple[int, int, int]
"""The states of a document in the Base, here and in the ZIP."""

_imp = Action.IMPOSSIBLE
_imp_both = (Action.IMPOSSIBLE, OtherSide.IMPOSSIBLE)

# (Base, TIM, ZIP): (here in TIM, on the side that sent the ZIP)
DOCUMENT_TABLE: dict[DocumentStates, tuple[Action, OtherSide]] = {
    (0, 0, 0): _imp_both,
    (0, 0, 1): _imp_both,
    (0, 0, 2): (Action.CREATE, OtherSide.NOTHING),
    (0, 1, 0): _imp_both,
    (0, 1, 1): _imp_both,
    (0, 1, 2): _imp_both,
    (0, 2, 0): (Action.KEEP, OtherSide.CREATE),
    (0, 2, 1): _imp_both,
    (0, 2, 2): (Action.MERGE_WITHOUT_BASE, OtherSide.TAKE),
    (1, 0, 0): (Action.NOTHING, OtherSide.NOTHING),
    (1, 0, 1): (Action.NOT_RECREATED, OtherSide.TRASH),
    (1, 0, 2): (Action.CREATE_AGAIN, OtherSide.NOTHING),
    (1, 1, 0): (Action.TRASH, OtherSide.NOTHING),
    (1, 1, 1): (Action.NOTHING, OtherSide.NOTHING),
    (1, 1, 2): (Action.TAKE_ZIP, OtherSide.NOTHING),
    (1, 2, 0): (Action.KEEP_AND_REPORT, OtherSide.CREATE),
    (1, 2, 1): (Action.KEEP, OtherSide.TAKE),
    (1, 2, 2): (Action.MERGE, OtherSide.TAKE),
    (2, 0, 0): _imp_both,
    (2, 0, 1): _imp_both,
    (2, 0, 2): _imp_both,
    (2, 1, 0): _imp_both,
    (2, 1, 1): _imp_both,
    (2, 1, 2): _imp_both,
    (2, 2, 0): _imp_both,
    (2, 2, 1): _imp_both,
    (2, 2, 2): _imp_both,
}
"""What an import or a sync does here, and what a sync does after it on the
other side. An import alone changes nothing on the other side. The import does
not read the second column: it tells what the result of the sync must be, and
test_zip_document_table checks it with real syncs."""

# (Base, TIM, ZIP)
FORCE_TABLE: dict[DocumentStates, Action] = {
    (0, 0, 0): _imp,
    (0, 0, 1): _imp,
    (0, 0, 2): Action.CREATE,
    (0, 1, 0): _imp,
    (0, 1, 1): _imp,
    (0, 1, 2): _imp,
    (0, 2, 0): Action.TRASH,
    (0, 2, 1): _imp,
    (0, 2, 2): Action.REPLACE,
    (1, 0, 0): Action.NOTHING,
    (1, 0, 1): Action.CREATE,
    (1, 0, 2): Action.CREATE,
    (1, 1, 0): Action.TRASH,
    (1, 1, 1): Action.NOTHING,
    (1, 1, 2): Action.REPLACE,
    (1, 2, 0): Action.TRASH,
    (1, 2, 1): Action.REPLACE,
    (1, 2, 2): Action.REPLACE,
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
"""What a forced import does: it makes the folder exactly like the ZIP."""


def side_state(exists: bool, has_base: bool, same_as_base: bool) -> int:
    """Give the state of a document on one side, here or in the ZIP.

    :param exists: Whether the side has the document.
    :param has_base: Whether the Base is known.
    :param same_as_base: Whether the document is the same as the Base.
        Not used if the document or the Base is missing.
    :return: 0 if missing, 1 if the same as the Base, otherwise 2.
    """
    if not exists:
        return 0
    return 1 if has_base and same_as_base else 2


def decide(has_base: bool, here: int, in_zip: int, force: bool = False) -> Action:
    """Decide what an import does to a document.

    :param has_base: Whether the Base is known.
    :param here: The state here, from side_state.
    :param in_zip: The state in the ZIP, from side_state.
    :param force: Whether to make the folder exactly like the ZIP.
    :return: The action.
    """
    states = (int(has_base), here, in_zip)
    return FORCE_TABLE[states] if force else DOCUMENT_TABLE[states][0]
