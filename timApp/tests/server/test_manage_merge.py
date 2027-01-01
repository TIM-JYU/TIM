"""Tests for merging a full-text save with changes saved meanwhile."""

from timApp.document.docinfo import DocInfo
from timApp.tests.server.timroutetest import TimRouteTest


class ManageMergeTest(TimRouteTest):
    @staticmethod
    def load(d: DocInfo) -> tuple[str, dict]:
        """Return the text and version that a manage page would load."""
        d.document.clear_mem_cache()
        return d.document.export_markdown(), {"ver": list(d.document.get_version())}

    def save(
        self, d: DocInfo, text: str, original: str, version: dict, **kwargs
    ) -> dict:
        """Save the full text as the manage page does."""
        return self.json_post(
            f"/update/{d.id}",
            {"fulltext": text, "original": original, "version": version},
            **kwargs,
        )

    def edit_elsewhere(self, d: DocInfo, old: str, new: str) -> None:
        """Save a change as another editor that loaded the current version."""
        text, version = self.load(d)
        self.save(d, text.replace(old, new), text, version)

    def review_and_save(
        self, d: DocInfo, text: str, original: str, version: dict
    ) -> dict:
        """Save, check that the merge is returned for review, and save it."""
        saved_before = self.load(d)[0]
        result = self.save(d, text, original, version)
        self.assertTrue(result["merged"])
        self.assertFalse(result["conflicts"])
        self.assertFalse(result["saved"])
        self.assertEqual(saved_before, self.load(d)[0])
        self.assertEqual(saved_before, result["fulltext"])
        # The loaded text, for showing whose each line is.
        self.assertEqual(original, result["base_text"])
        result = self.save(
            d, result["editor_text"], result["fulltext"], result["versions"][0]
        )
        self.assertTrue(result["saved"])
        self.assertFalse(result["merged"])
        return result

    def test_same_change_by_both_is_saved_without_review(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second"])
        text, version = self.load(d)
        self.edit_elsewhere(d, "first", "first edited")
        result = self.save(d, text.replace("first", "first edited"), text, version)
        self.assertTrue(result["merged"])
        self.assertTrue(result["saved"])

    def test_unchanged_document_is_not_merged(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second"])
        text, version = self.load(d)
        result = self.save(d, text.replace("first", "first edited"), text, version)
        self.assertFalse(result["merged"])
        self.assertIn("first edited", result["fulltext"])

    def test_change_to_another_block_is_kept(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second"])
        text, version = self.load(d)
        self.edit_elsewhere(d, "second", "second by other")
        result = self.review_and_save(
            d, text.replace("first", "first edited"), text, version
        )
        self.assertIn("first edited", result["fulltext"])
        self.assertIn("second by other", result["fulltext"])
        self.assertNotIn("tim_conflict", result["fulltext"])

    def test_conflict_is_returned_to_the_editor_without_saving(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second"])
        text, version = self.load(d)
        self.edit_elsewhere(d, "first", "first by other")
        saved_before, saved_version = self.load(d)
        result = self.save(d, text.replace("first", "first edited"), text, version)
        self.assertTrue(result["merged"])
        self.assertTrue(result["conflicts"])
        self.assertFalse(result["saved"])
        editor_text = result["editor_text"]
        self.assertIn("first edited", editor_text)
        self.assertIn("first by other", editor_text)
        self.assertIn("<<<<<<< [conflict] ", editor_text)
        self.assertIn(".tim-conflict-new", editor_text)
        self.assertIn("second", editor_text)
        self.assertEqual(saved_before, result["fulltext"])
        self.assertEqual(saved_before, self.load(d)[0])
        self.assertEqual(saved_version["ver"], result["versions"][0]["ver"])

        # The notes cannot be saved as such.
        self.json_post(
            f"/update/{d.id}",
            {
                "fulltext": editor_text,
                "original": result["fulltext"],
                "version": result["versions"][0],
            },
            expect_status=400,
            expect_contains="unresolved notes",
        )
        self.assertEqual(saved_before, self.load(d)[0])

        # The user resolves the conflict and saves on the returned version.
        resolved = saved_before.replace("first by other", "first resolved")
        result = self.save(d, resolved, result["fulltext"], result["versions"][0])
        self.assertFalse(result["merged"])
        self.assertTrue(result["saved"])
        self.assertIn("first resolved", result["fulltext"])

    def test_classes_stay_in_the_loaded_text(self):
        """The loaded text has the classes as they were, not as changes."""
        self.login_test1()
        d = self.create_doc(initial_par="#- {.chatReply1 .chat}\nfirst\n#-\nsecond")
        text, version = self.load(d)
        self.assertIn(".chatReply1 .chat id=", text)
        self.edit_elsewhere(d, "second", "second by other")
        edited = text.replace("first", "first edited")
        self.review_and_save(d, edited, text, version)
        saved = self.load(d)[0]
        self.assertRegex(saved, r'\.chatReply1 \.chat id="\w+"}\nfirst edited')
        self.assertIn("second by other", saved)

    def test_changes_to_classes_and_text_are_merged(self):
        """Changes to the classes and to the text of a block do not conflict."""
        self.login_test1()
        for mine, other in (
            ((".chat id", ".chat .blue id"), ("first", "first edited")),
            (("first", "first edited"), (".chat id", ".chat .blue id")),
        ):
            with self.subTest(mine=mine):
                d = self.create_doc(initial_par="#- {.chat}\nfirst")
                text, version = self.load(d)
                self.edit_elsewhere(d, *other)
                self.review_and_save(d, text.replace(*mine), text, version)
                saved = self.load(d)[0]
                self.assertRegex(saved, r'\.chat \.blue id="\w+"}\nfirst edited')

    def test_block_added_elsewhere_is_kept(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second"])
        text, version = self.load(d)
        other_text, other_version = self.load(d)
        self.save(d, other_text + "\n#-\nadded by other\n", other_text, other_version)
        result = self.review_and_save(
            d, text.replace("second", "second edited"), text, version
        )
        self.assertIn("added by other", result["fulltext"])
        self.assertIn("second edited", result["fulltext"])

    def test_block_deleted_elsewhere_stays_deleted(self):
        # The editor was loaded before another save deleted a block, and its
        # text lacks that block too: the stale original must not make the
        # save delete the block again.
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second", "third"])
        text, version = self.load(d)
        self.delete_par(d, d.document.get_paragraphs()[1].get_id())
        current, _ = self.load(d)
        result = self.save(d, current.replace("first", "first edited"), text, version)
        self.assertTrue(result["merged"])
        self.assertTrue(result["saved"])
        self.assertIn("first edited", result["fulltext"])
        self.assertNotIn("second", result["fulltext"])
        self.assertIn("third", result["fulltext"])

    def test_stale_original_without_version_tells_to_reload(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second", "third"])
        text, _ = self.load(d)
        second = d.document.get_paragraphs()[1].get_id()
        self.delete_par(d, second)
        current, _ = self.load(d)
        self.json_post(
            f"/update/{d.id}",
            {"fulltext": current.replace("first", "first edited"), "original": text},
            expect_status=400,
            expect_content={
                "error": "The document has changed since the editor was opened "
                f"(Document {d.id}: Paragraph not found: {second}). "
                "Copy your text, reload the page and save again."
            },
        )

    def test_save_without_version_works_as_before(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second"])
        text, _ = self.load(d)
        result = self.json_post(
            f"/update/{d.id}",
            {"fulltext": text.replace("first", "first edited"), "original": text},
        )
        self.assertFalse(result["merged"])
        self.assertIn("first edited", result["fulltext"])

    def test_saved_conflict_stays_saved_in_a_merge(self):
        """A merge marks only its own conflicts new, not ones saved earlier."""
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second"])
        stored = d.document.get_paragraphs()[0]
        notes = (
            "<<<<<<< [conflict] C\nmine\n=======\ntheirs\n"
            ">>>>>>> [conflict base=x] ZIP"
        )
        d.document.modify_paragraph(
            stored.get_id(), f"first\n{notes}", {"classes": ["tim-conflict"]}
        )
        text, version = self.load(d)
        self.edit_elsewhere(d, "second", "second by other")
        result = self.save(d, text.replace("second", "second edited"), text, version)
        self.assertTrue(result["conflicts"])
        blocks = result["editor_text"].split("#- ")
        self.assertIn('id="%s" .tim-conflict}' % stored.get_id(), result["editor_text"])
        self.assertEqual(
            1, sum(".tim-conflict-new" in b for b in blocks), result["editor_text"]
        )

    def test_notes_saved_by_zip_import_may_stay(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second"])
        text, version = self.load(d)
        # A new note, as a merge returns it, is not saved.
        note = (
            '#- {.tim-conflict-new tim_conflict="x1" tim_conflict_type="both_changed"}'
            "\nnote\n"
        )
        self.save(d, text + "\n" + note, text, version, expect_status=400)
        # A note already in the document, as a ZIP import leaves it.
        par = d.document.add_paragraph(
            "note", attrs={"tim_conflict": "x1", "tim_conflict_type": "both_changed"}
        )
        text, version = self.load(d)
        self.assertIn(par.get_id(), text)
        result = self.save(d, text.replace("second", "second edited"), text, version)
        self.assertIn("second edited", result["fulltext"])

    def test_example_of_conflict_lines_in_a_too_short_fence(self):
        """An inner fence ends the outer one, so the example becomes a conflict."""
        self.login_test1()
        d = self.try_create_doc()
        example = (
            "````git\n"
            "#- {.tim-conflict-new}\n"
            "<<<<<<< [conflict] C\nmine\n=======\ntheirs\n"
            ">>>>>>> [conflict base=x] Z\n"
            "````\n"
        )
        for outer, ok in (("```", False), ("`````", True)):
            text = f'{outer} {{atom="true"}}\nExample:\n\n{example}{outer}\n'
            result = self.post(
                f"/update/{d.id}",
                json={
                    "fulltext": text,
                    "original": d.document.export_markdown(),
                },
                expect_status=200 if ok else 400,
            )
            if not ok:
                self.assertIn("starting at \u201c<<<<<<< [conflict] C", result["error"])
                self.assertIn("make the outer fence longer", result["error"])
            d.document.clear_mem_cache()
