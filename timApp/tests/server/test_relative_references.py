"""Tests for references whose rd is a path relative to the referring document."""

from timApp.tests.server.timroutetest import TimRouteTest


class RelativeReferenceTest(TimRouteTest):
    def test_relative_references_in_both_directions_and_through_a_reference(self):
        self.login_test1()
        base = self.get_personal_item_path("relrefs")
        koti = self.create_doc(f"{base}/koti", initial_par="Koti text")
        koti_par = koti.document.get_paragraphs()[0].get_id()
        week = self.create_doc(
            f"{base}/tehtavat/viikko1/tehtava1", initial_par="Week text"
        )
        week_par = week.document.get_paragraphs()[0].get_id()
        ohjeet = self.create_doc(
            f"{base}/ohjeet", initial_par=f'#- {{rd="koti" rp="{koti_par}"}}'
        )
        tehtavaohjeet = self.create_doc(
            f"{base}/tehtavat/tehtavaohjeet",
            initial_par=f'#- {{rd="../koti" rp="{koti_par}"}}',
        )
        ref_par = tehtavaohjeet.document.get_paragraphs()[0].get_id()
        down = self.create_doc(
            f"{base}/alas",
            initial_par=f'#- {{rd="tehtavat/viikko1/tehtava1" rp="{week_par}"}}',
        )
        up = self.create_doc(
            f"{base}/tehtavat/viikko1/tehtava2",
            initial_par=f'#- {{rd="../../koti" rp="{koti_par}"}}',
        )
        # A reference to a reference: the inner ../koti is relative to
        # tehtavaohjeet, not to this document.
        through = self.create_doc(
            f"{base}/tehtavat/viikko1/tehtava3",
            initial_par=f'#- {{rd="../tehtavaohjeet" rp="{ref_par}"}}',
        )
        for doc, text in (
            (ohjeet, "Koti text"),
            (tehtavaohjeet, "Koti text"),
            (down, "Week text"),
            (up, "Koti text"),
            (through, "Koti text"),
        ):
            with self.subTest(doc=doc.path):
                self.assertIn(text, self.get(doc.url))
