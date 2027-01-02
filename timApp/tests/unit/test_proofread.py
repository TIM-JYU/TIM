"""Tests of the spell check that need no Voikko service."""

import unittest

from timApp.document.editing.proofread import is_abbreviation


class ProofreadTest(unittest.TestCase):
    """Abbreviations with a period are not marked as misspelled."""

    def test_abbreviation_needs_its_period(self):
        """A known abbreviation is accepted only with its period."""
        self.assertTrue(is_abbreviation("em", ".", []))
        self.assertTrue(is_abbreviation("Esim", ".", []))
        self.assertFalse(is_abbreviation("em", " ", []))
        self.assertFalse(is_abbreviation("em", None, []))

    def test_abbreviation_suggested_by_voikko(self):
        """A word that Voikko suggests with a period is accepted with one."""
        self.assertTrue(is_abbreviation("jne", ".", ["ne", "jne."]))
        self.assertFalse(is_abbreviation("koiar", ".", ["koira"]))
