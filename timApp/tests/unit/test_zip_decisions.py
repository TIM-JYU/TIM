"""Tests for the document level decisions of a ZIP import."""

import unittest
from itertools import product

from timApp.item.zip_decisions import (
    DOCUMENT_TABLE,
    FORCE_TABLE,
    Action,
    decide,
    side_state,
)

DELETING = {Action.TRASH}
"""The actions that remove a document here."""


class ZipDecisionsTest(unittest.TestCase):
    """The tables have every case, and agree with the meaning of the states."""

    def test_every_triple_is_listed_in_order(self) -> None:
        """Both tables have all 27 triples, in the order of the numbers."""
        triples = list(product(range(3), repeat=3))
        self.assertEqual(triples, list(DOCUMENT_TABLE))
        self.assertEqual(triples, list(FORCE_TABLE))

    def test_impossible_is_exactly_what_cannot_happen(self) -> None:
        """The triples that side_state can give have an action, the others do not.
        A document that is nowhere is not a case either."""
        flags = (False, True)
        possible = {
            (int(base), side_state(here, base, same), side_state(there, base, equal))
            for base, here, same, there, equal in product(flags, repeat=5)
        } - {(0, 0, 0)}
        columns = [
            {s: here for s, (here, _) in DOCUMENT_TABLE.items()},
            {s: other for s, (_, other) in DOCUMENT_TABLE.items()},
            FORCE_TABLE,
        ]
        for column in columns:
            listed = {s for s, a in column.items() if a.value != "impossible"}
            self.assertEqual(possible, listed)

    def test_changes_here_are_deleted_only_by_force(self) -> None:
        """Without force, only a document that has not changed here is deleted."""
        deleted = [s for s, (a, _) in DOCUMENT_TABLE.items() if a in DELETING]
        self.assertEqual([(1, 1, 0)], deleted)

    def test_force_makes_the_folder_like_the_zip(self) -> None:
        """With force, the ZIP alone tells whether the document is here after it."""
        for (_base, here, in_zip), action in FORCE_TABLE.items():
            if action is Action.IMPOSSIBLE:
                continue
            with self.subTest(here=here, in_zip=in_zip):
                if in_zip == 0:
                    expected = {Action.TRASH} if here else {Action.NOTHING}
                elif here == 0:
                    expected = {Action.CREATE}
                else:
                    expected = {Action.REPLACE, Action.NOTHING}
                self.assertIn(action, expected)

    def test_decide(self) -> None:
        """decide uses the table asked for."""
        self.assertIs(Action.KEEP_AND_REPORT, decide(True, 2, 0))
        self.assertIs(Action.TRASH, decide(True, 2, 0, force=True))
        self.assertIs(Action.MERGE, decide(True, 2, 2))
        self.assertIs(Action.MERGE_WITHOUT_BASE, decide(False, 2, 2))


if __name__ == "__main__":
    unittest.main()
