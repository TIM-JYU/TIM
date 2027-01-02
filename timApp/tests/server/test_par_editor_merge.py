"""Tests for merging a block editor save with changes saved meanwhile."""

from timApp.auth.accesstype import AccessType
from timApp.document.conflict_notes import (
    CONFLICT_CLASS,
    NEW_CONFLICT_CLASS,
    has_conflict_class,
    strip_conflict_notes,
)
from timApp.document.docinfo import DocInfo
from timApp.document.editing.editrequest import get_pars_from_editor_text
from timApp.document.in_block_conflicts import drop_resolved_conflict_classes
from timApp.document.randutils import hashfunc
from timApp.document.documentwriter import DocumentWriter
from timApp.tests.server.timroutetest import TimRouteTest


class ParEditorMergeTest(TimRouteTest):
    def make_doc(self) -> tuple[DocInfo, list[str]]:
        d = self.try_create_doc(initial_par=["first", "second", "third"])
        return d, [p.get_id() for p in d.document.get_paragraphs()]

    def open_block(self, d: DocInfo, par_id: str) -> dict:
        """Open one block in the editor, as the view does."""
        return self.get(f"/getBlock/{d.id}/{par_id}")

    def open_area(self, d: DocInfo, start: str, end: str) -> dict:
        """Open an area in the editor, as the view does."""
        return self.get(
            f"/getBlock/{d.id}/{start}",
            query_string={"area_start": start, "area_end": end},
        )

    def save_block(
        self, d: DocInfo, par_id: str, text: str, opened: dict, **kwargs
    ) -> dict:
        return self.json_post(
            "/postParagraph/",
            {
                "text": text,
                "docId": d.id,
                "par": par_id,
                "par_next": None,
                "version": opened["version"],
                "opened_version": opened["version"],
            },
            **kwargs,
        )

    def save_area(
        self,
        d: DocInfo,
        start: str,
        end: str,
        text: str,
        version: list,
        opened_version: list,
        **extra,
    ) -> dict:
        return self.json_post(
            "/postParagraph/",
            {
                "text": text,
                "docId": d.id,
                "area_start": start,
                "area_end": end,
                "par": None,
                "par_next": None,
                "version": version,
                "opened_version": opened_version,
                **extra,
            },
        )

    def edit_whole_doc(self, d: DocInfo, old: str, new: str) -> None:
        """Save a change as someone else, with the manage page."""
        d.document.clear_mem_cache()
        text = d.document.export_markdown()
        self.update_whole_doc(d, text.replace(old, new))

    @staticmethod
    def doc_text(d: DocInfo) -> str:
        d.document.clear_mem_cache()
        return d.document.export_markdown()

    @staticmethod
    def doc_text_pars(d: DocInfo) -> list[tuple[str, str]]:
        d.document.clear_mem_cache()
        return [(p.get_id(), p.get_markdown()) for p in d.document.get_paragraphs()]

    def review_and_save(
        self,
        d: DocInfo,
        result: dict,
        par_id: str | None,
        area: list[str] | None = None,
        opened_version: list | None = None,
    ) -> None:
        """Check that a merge is returned for review, and save it as such."""
        before = self.doc_text(d)
        self.assertFalse(result["saved"])
        self.assertTrue(result["merged"])
        self.assertNotIn("conflicts", result)
        self.assertNotIn("tim_conflict", result["editor_text"])
        # The area as loaded and as others saved it, for showing whose each
        # line is.
        self.assertIn("base_text", result)
        self.assertIn("theirs_text", result)
        self.assertEqual(before, self.doc_text(d))
        if area is None:
            assert par_id is not None
            saved = self.save_block(
                d, par_id, result["editor_text"], {"version": result["version"]}
            )
        else:
            saved = self.save_area(
                d,
                area[0],
                area[-1],
                result["editor_text"],
                result["version"],
                opened_version or result["version"],
            )
        self.assertNotIn("saved", saved)
        self.assertNotIn("merged", saved)

    def test_merged_save_tells_whose_the_lines_are(self):
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_block(d, ids[0])
        self.edit_whole_doc(d, "first", "first edited")
        result = self.save_block(d, ids[0], "first edited", opened)
        # Both made the same change, so it is saved as merged.
        self.assertTrue(result["merged"])
        self.assertEqual("first", result["base_text"])
        self.assertEqual("first edited", result["theirs_text"])

    def test_change_elsewhere_does_not_affect_the_save(self):
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_block(d, ids[0])
        self.edit_whole_doc(d, "third", "third by other")
        result = self.save_block(d, ids[0], "first edited", opened)
        self.assertNotIn("merged", result)
        text = self.doc_text(d)
        self.assertIn("first edited", text)
        self.assertIn("third by other", text)

    def test_same_block_conflict_is_returned_to_the_editor(self):
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_block(d, ids[0])
        self.edit_whole_doc(d, "first", "first by other")
        before = self.doc_text(d)
        result = self.save_block(d, ids[0], "first edited", opened)
        self.assertFalse(result["saved"])
        self.assertTrue(result["conflicts"])
        self.assertIn("first edited", result["editor_text"])
        self.assertIn("first by other", result["editor_text"])
        self.assertEqual(before, self.doc_text(d))
        # The notes cannot be saved as such.
        self.save_block(
            d,
            ids[0],
            result["editor_text"],
            {"version": result["version"]},
            expect_status=400,
            expect_contains="unresolved notes",
        )
        self.assertEqual(before, self.doc_text(d))

    def test_heading_and_body_changes_are_merged_by_lines(self):
        """The edited block is compared with itself, line by line."""
        self.login_test1()
        d = self.try_create_doc(initial_par="# Title\n\nbody")
        par_id = d.document.get_paragraphs()[0].get_id()
        opened = self.open_block(d, par_id)
        self.edit_whole_doc(d, "body", "body by other")
        result = self.save_block(d, par_id, "# Title edited\n\nbody", opened)
        # The editor of one block does not show its ID.
        self.assertEqual("# Title edited\n\nbody by other", result["editor_text"])
        self.review_and_save(d, result, par_id)
        pars = self.doc_text_pars(d)
        self.assertEqual([(par_id, "# Title edited\n\nbody by other")], pars)

    def test_block_with_two_headings_stays_one_block(self):
        """The merge is returned in the form the editor opened it in."""
        self.login_test1()
        d = self.try_create_doc(initial_par="## One\n\n#### Two\n\nbody\n\nend")
        pars = d.document.get_paragraphs()
        self.assertEqual(1, len(pars))
        par_id = pars[0].get_id()
        opened = self.open_block(d, par_id)
        self.assertNotIn("atom", opened["text"])
        self.edit_whole_doc(d, "body", "body by other")
        result = self.save_block(
            d, par_id, opened["text"].replace("end", "end edited"), opened
        )
        text = "## One\n\n#### Two\n\nbody by other\n\nend edited"
        self.assertEqual(text, result["editor_text"])
        self.review_and_save(d, result, par_id)
        self.assertEqual([(par_id, text)], self.doc_text_pars(d))

    def test_same_line_conflict_note_names_the_versions(self):
        self.login_test1()
        d = self.try_create_doc(initial_par="# Title\n\nbody")
        par_id = d.document.get_paragraphs()[0].get_id()
        opened = self.open_block(d, par_id)
        self.edit_whole_doc(d, "body", "body by other")
        result = self.save_block(d, par_id, "# Title\n\nbody edited", opened)
        self.assertTrue(result["conflicts"])
        editor_text = result["editor_text"]
        # The conflict is marked inside the block, and the editor of one
        # block does not show the block ID.
        self.assertTrue(
            editor_text.startswith("# Title {.tim-conflict-new}\n\n<<<<<<< [conflict] ")
        )
        # The version of the user is first, as in Git and in the difference.
        self.assertIn(
            "are the version of your editor, the lines after ======= the version "
            "of the saved document",
            editor_text,
        )
        self.assertIn(
            "\nbody edited\n||||||| [conflict] original:\nbody\n=======\nbody by other"
            "\n>>>>>>> [conflict ",
            editor_text,
        )
        self.assertNotIn(par_id, editor_text)
        # The block as the editor loaded it and as others saved it, for
        # showing whose each line is.
        self.assertEqual("# Title\n\nbody", result["base_text"])
        self.assertEqual("# Title\n\nbody by other", result["theirs_text"])

        # The notes cannot be saved as such.
        self.save_block(
            d,
            par_id,
            editor_text,
            {"version": result["version"]},
            expect_status=400,
            expect_contains="unresolved notes",
        )
        # Keeping the own version and deleting the notes resolves the
        # conflict and drops the class.
        self.save_block(
            d,
            par_id,
            strip_conflict_notes(editor_text),
            {"version": result["version"]},
        )
        self.assertEqual([(par_id, "# Title\n\nbody edited")], self.doc_text_pars(d))
        self.assertFalse(has_conflict_class(d.document.get_paragraphs()[0].classes))

    def test_new_conflict_is_saved_as_it_is_if_its_class_is_changed(self):
        self.login_test1()
        d = self.try_create_doc(initial_par="body")
        par_id = d.document.get_paragraphs()[0].get_id()
        opened = self.open_block(d, par_id)
        self.edit_whole_doc(d, "body", "body by other")
        result = self.save_block(d, par_id, "body edited", opened)
        self.assertIn(NEW_CONFLICT_CLASS, result["editor_text"])
        # A person may save the conflict to resolve it later.
        self.save_block(
            d,
            par_id,
            result["editor_text"].replace(NEW_CONFLICT_CLASS, CONFLICT_CLASS),
            {"version": result["version"]},
        )
        d.document.clear_mem_cache()
        saved = d.document.get_paragraphs()[0]
        self.assertTrue(saved.has_class(CONFLICT_CLASS))
        self.assertIn("body by other", saved.md)
        self.assertIn("body edited", saved.md)

    def test_conflict_with_another_block_editor_is_new(self):
        """Two block editors open on the same block and save the same line."""
        self.login_test1()
        d = self.try_create_doc(initial_par="first\n\nbody")
        par_id = d.document.get_paragraphs()[0].get_id()
        opened_a = self.open_block(d, par_id)
        opened_b = self.open_block(d, par_id)
        self.save_block(d, par_id, "first\n\nbody by B", opened_b)
        result = self.save_block(d, par_id, "first\n\nbody by A", opened_a)
        self.assertIn(NEW_CONFLICT_CLASS, result["editor_text"])
        self.save_block(
            d,
            par_id,
            result["editor_text"],
            {"version": result["version"]},
            expect_status=400,
            expect_contains="unresolved notes",
        )

    def test_saved_conflict_notes_can_be_saved_again(self):
        """Notes left by a ZIP import may stay while the block is edited."""
        self.login_test1()
        notes = (
            "<<<<<<< [conflict] C\nmine\n=======\ntheirs\n"
            ">>>>>>> [conflict base=x] ZIP"
        )
        d = self.try_create_doc(initial_par="first")
        par = d.document.get_paragraphs()[0]
        d.document.modify_paragraph(
            par.get_id(), f"start\n{notes}", {"classes": [CONFLICT_CLASS]}
        )
        par_id = par.get_id()
        opened = self.open_block(d, par_id)
        self.assertIn(notes, opened["text"])
        result = self.save_block(
            d, par_id, opened["text"].replace("start", "start edited"), opened
        )
        self.assertNotIn("error", result)
        d.document.clear_mem_cache()
        saved = d.document.get_paragraphs()[0]
        self.assertEqual(f"start edited\n{notes}", saved.get_markdown())
        self.assertTrue(saved.has_class(CONFLICT_CLASS))

    def test_resolved_conflict_class_is_dropped_with_its_hash(self):
        """A block whose notes were deleted loses the conflict class. Its hash
        must change too, or the block is saved with a hash that does not
        match it, and the next rendering saves it again as nobody."""
        self.login_test1()
        d = self.try_create_doc(initial_par="first")
        pars = get_pars_from_editor_text(
            d.document,
            f"#- {{.{CONFLICT_CLASS}}}\nstart\nmine",
            break_on_elements=True,
            skip_access_check=True,
        )
        self.assertEqual(1, drop_resolved_conflict_classes(None, pars))
        self.assertFalse(pars[0].has_class(CONFLICT_CLASS))
        self.assertEqual(
            hashfunc(pars[0].get_markdown(), pars[0].get_attrs()), pars[0].get_hash()
        )

    def test_broken_conflict_lines_are_not_saved(self):
        self.login_test1()
        d = self.try_create_doc(initial_par="first")
        par_id = d.document.get_paragraphs()[0].get_id()
        opened = self.open_block(d, par_id)
        self.save_block(
            d,
            par_id,
            "#- {.tim-conflict}\n"
            "<<<<<<< [conflict] C\nmine\ntheirs\n>>>>>>> [conflict base=x] ZIP",
            opened,
            expect_status=400,
            expect_contains="incomplete",
        )
        self.assertEqual([(par_id, "first")], self.doc_text_pars(d))

    def test_heading_conflict_is_resolved_in_one_block(self):
        self.login_test1()
        d = self.try_create_doc(initial_par="# Title\n\nbody")
        par_id = d.document.get_paragraphs()[0].get_id()
        opened = self.open_block(d, par_id)
        self.edit_whole_doc(d, "# Title", "# Title by other")
        result = self.save_block(d, par_id, "# Title edited\n\nbody", opened)
        self.assertTrue(result["conflicts"])
        editor_text = result["editor_text"]
        self.assertTrue(editor_text.startswith("#- {.tim-conflict-new}\n<<<<<<< "))
        lines = editor_text.split("\n")
        note = [i for i, line in enumerate(lines) if line.startswith(("<<<", ">>>"))]
        resolved = "\n".join(
            lines[: note[0]] + ["# Title edited"] + lines[note[1] + 1 :]
        )
        self.save_block(d, par_id, resolved, {"version": result["version"]})
        self.assertEqual([(par_id, "# Title edited\n\nbody")], self.doc_text_pars(d))
        self.assertFalse(has_conflict_class(d.document.get_paragraphs()[0].classes))

    def test_area_changes_to_different_blocks_are_merged(self):
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_area(d, ids[0], ids[2])
        self.edit_whole_doc(d, "third", "third by other")
        text = self.save_first_edited(d, ids, opened)
        self.assertIn("first edited", text)
        self.assertIn("third by other", text)
        self.assertNotIn("tim_conflict", text)

    def save_first_edited(self, d: DocInfo, ids: list[str], opened: dict) -> str:
        """Save the opened area with "first" edited, review, and return the text."""
        result = self.save_area(
            d,
            ids[0],
            ids[2],
            opened["text"].replace("first", "first edited"),
            opened["version"],
            opened["version"],
        )
        self.review_and_save(d, result, None, ids, opened["version"])
        return self.doc_text(d)

    def move_second_first(self, d: DocInfo, second: str | None = None) -> None:
        """Move the second block before the first as someone else.

        The first block is the start of the area, so the area no longer has
        the second block.

        :param d: Document.
        :param second: New text of the second block, if it is changed too.
        """
        d.document.clear_mem_cache()
        pars = [p.dict() for p in d.document.get_paragraphs()]
        if second is not None:
            pars[1]["md"] = second
        self.update_whole_doc(
            d, DocumentWriter([pars[i] for i in (1, 0, 2)]).get_text()
        )

    def test_block_moved_out_of_the_area_is_kept_where_it_was_moved(self):
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_area(d, ids[0], ids[2])
        self.move_second_first(d)
        result = self.save_area(
            d,
            ids[0],
            ids[2],
            opened["text"].replace("first", "first edited"),
            opened["version"],
            opened["version"],
        )
        # The user is told where the block went.
        self.assertEqual(["second"], result["moved_saved"])
        self.assertEqual(
            [(ids[1], "second"), (ids[0], "first edited"), (ids[2], "third")],
            self.doc_text_pars(d),
        )

    def test_change_to_a_moved_block_is_saved_where_it_was_moved(self):
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_area(d, ids[0], ids[2])
        self.move_second_first(d)
        result = self.save_area(
            d,
            ids[0],
            ids[2],
            opened["text"].replace("second", "second edited"),
            opened["version"],
            opened["version"],
        )
        self.assertEqual(["second edited"], result["moved_saved"])
        self.assertEqual(
            [(ids[1], "second edited"), (ids[0], "first"), (ids[2], "third")],
            self.doc_text_pars(d),
        )

    def test_changes_of_both_to_a_moved_block_are_merged_where_it_is(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["first", "second\n\nline", "third"])
        ids = [p.get_id() for p in d.document.get_paragraphs()]
        opened = self.open_area(d, ids[0], ids[2])
        self.move_second_first(d, "second by other\n\nline")
        result = self.save_area(
            d,
            ids[0],
            ids[2],
            opened["text"].replace("line", "line edited"),
            opened["version"],
            opened["version"],
        )
        self.assertEqual(["second"], result["moved_out"])
        self.review_and_save(d, result, None, [ids[0], ids[2]], opened["version"])
        self.assertEqual(
            [
                (ids[1], "second by other\n\nline edited"),
                (ids[0], "first"),
                (ids[2], "third"),
            ],
            self.doc_text_pars(d),
        )

    def test_conflict_in_a_moved_block_is_resolved_in_the_editor(self):
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_area(d, ids[0], ids[2])
        self.move_second_first(d, "second by other")
        result = self.save_area(
            d,
            ids[0],
            ids[2],
            opened["text"].replace("second", "second edited"),
            opened["version"],
            opened["version"],
        )
        self.assertTrue(result["conflicts"])
        self.assertIn(NEW_CONFLICT_CLASS, result["editor_text"])
        self.assertIn(ids[1], result["editor_text"])
        # Keeping the own version resolves the conflict, and the block is
        # saved where it was moved.
        self.save_area(
            d,
            ids[0],
            ids[2],
            strip_conflict_notes(result["editor_text"]),
            result["version"],
            opened["version"],
        )
        self.assertEqual(
            [(ids[1], "second edited"), (ids[0], "first"), (ids[2], "third")],
            self.doc_text_pars(d),
        )

    def test_moved_block_deleted_in_the_editor_is_kept(self):
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_area(d, ids[0], ids[2])
        self.move_second_first(d)
        # The block and the line of its ID.
        lines = opened["text"].splitlines()
        at = lines.index("second")
        text = "\n".join(lines[: at - 1] + lines[at + 1 :])
        self.save_area(d, ids[0], ids[2], text, opened["version"], opened["version"])
        self.assertEqual(
            [(ids[1], "second"), (ids[0], "first"), (ids[2], "third")],
            self.doc_text_pars(d),
        )

    def test_pasted_id_of_a_block_elsewhere_does_not_change_it(self):
        """Only blocks that were in the area are saved where they are."""
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_area(d, ids[0], ids[1])
        self.edit_whole_doc(d, "first", "first by other")
        self.save_area(
            d,
            ids[0],
            ids[1],
            opened["text"] + f'\n#- {{id="{ids[2]}"}}\npasted',
            opened["version"],
            opened["version"],
            expect_status=None,
        )
        self.assertIn((ids[2], "third"), self.doc_text_pars(d))

    def test_block_added_to_the_area_is_kept(self):
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_area(d, ids[0], ids[2])
        self.edit_whole_doc(d, "second\n", "second\n\n#-\nadded by other\n")
        text = self.save_first_edited(d, ids, opened)
        self.assertIn("first edited", text)
        self.assertIn("added by other", text)

    def test_deleting_blocks_added_by_others_needs_confirmation(self):
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_area(d, ids[0], ids[2])
        # Someone else changes the first block and adds a block to the area.
        d.document.clear_mem_cache()
        text = d.document.export_markdown()
        self.update_whole_doc(
            d,
            text.replace("first", "first by other").replace(
                "second\n", "second\n\n#-\nImportant addition\n"
            ),
        )
        result = self.save_area(
            d,
            ids[0],
            ids[2],
            opened["text"].replace("first", "first edited"),
            opened["version"],
            opened["version"],
        )
        self.assertTrue(result["conflicts"])
        self.assertIn("Important addition", result["editor_text"])

        # The user resolves the conflict on the returned version, but
        # deletes the added block as unknown.
        current = self.open_area(d, ids[0], ids[2])
        self.assertEqual(result["version"], current["version"])
        resolved = "#-".join(
            part
            for part in current["text"].split("#-")
            if "Important addition" not in part
        ).replace("first by other", "first resolved")
        self.assertEqual(3, resolved.count("#-"))
        before = self.doc_text(d)
        result = self.save_area(
            d, ids[0], ids[2], resolved, current["version"], opened["version"]
        )
        self.assertFalse(result["saved"])
        self.assertEqual(["Important addition"], result["confirm_delete"])
        self.assertEqual(before, self.doc_text(d))

        self.save_area(
            d,
            ids[0],
            ids[2],
            resolved,
            current["version"],
            opened["version"],
            confirm_delete=True,
        )
        text = self.doc_text(d)
        self.assertIn("first resolved", text)
        self.assertNotIn("Important addition", text)
        self.assertIn("second", text)
        self.assertIn("third", text)
        self.assertEqual(3, len(d.document.get_paragraphs()))

    def test_save_without_version_works_as_before(self):
        self.login_test1()
        d, ids = self.make_doc()
        self.edit_whole_doc(d, "first", "first by other")
        self.post_par(d.document, "first edited", ids[0])
        self.assertIn("first edited", self.doc_text(d))
        self.assertNotIn("first by other", self.doc_text(d))

    def test_save_that_stays_open_edits_the_saved_blocks(self):
        """An editor that stays open after a save that split its block edits
        the saved blocks as an area: its next save neither adds them again
        nor finds a conflict."""
        self.login_test1()
        d, ids = self.make_doc()
        opened = self.open_block(d, ids[1])
        saved = self.json_post(
            "/postParagraph/",
            {
                "text": "second\n#-\nsecond b",
                "docId": d.id,
                "par": ids[1],
                "par_next": ids[2],
                "version": opened["version"],
                "opened_version": opened["version"],
            },
        )
        par_ids = saved["par_ids"]
        self.assertEqual(2, len(par_ids))
        self.assertEqual(ids[1], par_ids[0])

        # The editor gets the saved blocks with their ids, as the view does.
        area = self.open_area(d, par_ids[0], par_ids[1])
        self.assertIn(par_ids[1], area["text"])
        self.edit_whole_doc(d, "third", "third by someone else")
        result = self.save_area(
            d,
            par_ids[0],
            par_ids[1],
            area["text"].replace("second b", "second c"),
            area["version"],
            area["version"],
        )
        self.assertNotEqual(False, result.get("saved"), result)
        self.assertEqual(par_ids, result["par_ids"])
        self.assertEqual(
            [
                (ids[0], "first"),
                (par_ids[0], "second"),
                (par_ids[1], "second c"),
                (ids[2], "third by someone else"),
            ],
            self.doc_text_pars(d),
        )

    def test_added_blocks_are_named_for_an_editor_that_stays_open(self):
        self.login_test1()
        d, ids = self.make_doc()
        saved = self.json_post(
            "/newParagraph/",
            {"text": "new 1\n#-\nnew 2", "docId": d.id, "par_next": ids[1]},
        )
        pars = self.doc_text_pars(d)
        self.assertEqual([p[0] for p in pars[1:3]], saved["par_ids"])
        self.assertEqual(["new 1", "new 2"], [p[1] for p in pars[1:3]])

    def test_only_editors_see_conflicts(self):
        """The view marks the document for its editors, who see conflicts."""
        self.login_test1()
        d = self.try_create_doc(initial_par="body")
        self.test_user_2.grant_access(d, AccessType.view)
        self.commit_db()
        self.assertIn('class="paragraphs doc-editable"', self.get(d.url))
        self.login_test2()
        self.assertIn('class="paragraphs"', self.get(d.url))

    def test_conflict_lines_without_the_class_are_text(self):
        """A guide may show a conflict line; it is no broken conflict."""
        self.login_test1()
        d = self.try_create_doc(initial_par="body")
        par_id = d.document.get_paragraphs()[0].get_id()
        opened = self.open_block(d, par_id)
        text = "A conflict starts with:\n\n<<<<<<< [conflict] CONFLICT: ..."
        self.save_block(d, par_id, text, opened)
        self.assertEqual([(par_id, text)], self.doc_text_pars(d))
        # With the class, the same lines are a broken conflict.
        self.save_block(
            d,
            par_id,
            "#- {.tim-conflict}\n" + text,
            self.open_block(d, par_id),
            expect_status=400,
            expect_contains="incomplete",
        )

    def test_saved_conflict_keeps_its_source_in_an_editor_merge(self):
        """A merge of editors does not change a conflict that a ZIP saved."""
        self.login_test1()
        d = self.try_create_doc(initial_par="body")
        par_id = d.document.get_paragraphs()[0].get_id()
        # A conflict that a ZIP import saved, in the first line.
        notes = (
            "<<<<<<< [conflict] C\nmine\n=======\ntheirs\n"
            ">>>>>>> [conflict base=x] ZIP"
        )
        d.document.modify_paragraph(
            par_id,
            f"{notes}\n\nbody",
            {"classes": ["tim-conflict", "tim-conflict-from-zip"]},
        )
        head = "#- {.tim-conflict .tim-conflict-from-zip}\n"
        opened_a = self.open_block(d, par_id)
        opened_b = self.open_block(d, par_id)
        self.save_block(d, par_id, f"{head}{notes}\n\nbody by B", opened_b)
        result = self.save_block(d, par_id, f"{head}{notes}\n\nbody by A", opened_a)
        # The block keeps its saved conflict and its source, and the new
        # conflict is a note of its own.
        self.assertTrue(result["editor_text"].startswith(head + notes))
        self.assertIn(".tim-merge-note .tim-conflict-new", result["editor_text"])

    def test_source_class_stays_when_conflict_is_left_out_of_it(self):
        """Deleting conflict- from the source class keeps it after a resolution."""
        self.login_test1()
        d = self.try_create_doc(initial_par="body")
        par_id = d.document.get_paragraphs()[0].get_id()
        d.document.modify_paragraph(
            par_id,
            "<<<<<<< [conflict] C\nmine\n=======\ntheirs\n>>>>>>> [conflict base=x] ZIP",
            {"classes": ["tim-conflict", "tim-from-zip"]},
        )
        self.save_block(
            d,
            par_id,
            "#- {.tim-conflict .tim-from-zip}\nmine",
            self.open_block(d, par_id),
        )
        d.document.clear_mem_cache()
        par = d.document.get_paragraphs()[0]
        self.assertFalse(has_conflict_class(par.classes))
        self.assertTrue(par.has_class("tim-from-zip"))
