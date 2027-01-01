"""Tests for changing settings, tables and pictures when editing is limited."""

from timApp.auth.accesstype import AccessType
from timApp.document.docinfo import DocInfo
from timApp.document.docparagraph import DocParagraph
from timApp.document.randutils import random_id
from timApp.notification.notify import process_pending_notifications
from timApp.notification.send_email import sent_mails_in_testing
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db

SETTINGS_ERROR = (
    "Only users who can edit the paragraphs of others can change "
    "the settings of this document."
)
OPEN_SETTINGS = '``` {settings=""}\nparAuthorOnlyEdit: false\n```'
DENIED = {"expect_status": 403, "expect_content": SETTINGS_ERROR}
TABLE = """``` {plugin=timTable%s}
table:
  countRow: 1
  countCol: 1
  rows:
  - row:
    - cell: hi
```"""
DRAWIO = """``` {#pic plugin=csPlugin%s}
type: drawio
data: old
```"""


class ParEditAccessTest(TimRouteTest):
    """testuser1 owns the documents, testuser2 and testuser3 are editors."""

    def limited_doc(
        self, in_preamble: bool = False, setting: bool | str = True
    ) -> DocInfo:
        """
        Create a document where only the author can edit a paragraph.

        :param in_preamble: Whether the setting is in the preamble, so that the
            document has no settings of its own.
        :param setting: The value of parAuthorOnlyEdit.
        :return: The document. testuser3 is logged in.
        """
        self.login_test1()
        settings = {"parAuthorOnlyEdit": setting}
        # Each document has its own folder, so that a preamble is not shared.
        d = self.create_doc(
            self.get_personal_item_path(f"{random_id()}/doc"),
            settings=None if in_preamble else settings,
        )
        assert d is not None
        if in_preamble:
            p = self.create_preamble_for(d)
            p.document.set_settings(settings)
            for user in (self.test_user_2, self.test_user_3):
                user.grant_access(p, AccessType.view)
        for user in (self.test_user_2, self.test_user_3):
            user.grant_access(d, AccessType.edit)
        db.session.commit()
        self.login_test3()
        return d

    def pars(self, d: DocInfo) -> list[DocParagraph]:
        """
        Read the paragraphs from the disk.

        :param d: The document.
        :return: The paragraphs now.
        """
        d.document.clear_mem_cache()
        return d.document.get_paragraphs()

    def is_limited(self, d: DocInfo) -> bool:
        """
        Tell whether the setting is in force.

        :param d: The document.
        :return: Whether parAuthorOnlyEdit is in use.
        """
        d.document.clear_mem_cache()
        return d.document.get_settings().par_author_only_edit() is not None

    def test_editor_cannot_add_settings(self):
        """An editor cannot add settings as a new block in any place."""
        d = self.limited_doc()
        self.new_par(d.document, "own")
        settings, own = self.pars(d)
        for next_id in (settings.get_id(), own.get_id(), None):
            self.new_par(d.document, OPEN_SETTINGS, next_id, **DENIED)
        # A block before the settings would take the settings out of use.
        self.new_par(d.document, "first", settings.get_id(), **DENIED)
        self.json_post(
            f"/name_area/{d.id}/a",
            {
                "area_start": settings.get_id(),
                "area_end": own.get_id(),
                "options": {},
            },
            **DENIED,
        )
        self.assertEqual(2, len(self.pars(d)))
        self.assertTrue(self.is_limited(d))
        self.new_par(d.document, "second own")
        self.assertEqual(3, len(self.pars(d)))

    def test_editor_cannot_change_own_block_to_settings(self):
        """An editor cannot write settings by editing his own block."""
        d = self.limited_doc(in_preamble=True)
        self.new_par(d.document, "own")
        (own,) = self.pars(d)
        par_id = own.get_id()
        self.post_par(d.document, OPEN_SETTINGS, par_id, **DENIED)
        self.post_par(d.document, f"own\n\n{OPEN_SETTINGS}", par_id, **DENIED)
        self.post_area(d, OPEN_SETTINGS, par_id, par_id, **DENIED)
        self.update_whole_doc(d, OPEN_SETTINGS, **DENIED)
        self.json_post(
            "/cancelChanges/",
            {
                "docId": d.id,
                "originalPar": {
                    "md": "```\nparAuthorOnlyEdit: false\n```",
                    "attrs": {"settings": ""},
                },
                "parId": par_id,
                "newPars": [],
            },
            **DENIED,
        )
        self.assertEqual(["own"], [p.get_markdown() for p in self.pars(d)])
        self.assertTrue(self.is_limited(d))
        # Other changes are allowed.
        self.post_par(d.document, "changed", par_id)
        self.update_whole_doc(d, f'#- {{id="{par_id}"}}\nchanged again')

    def test_editor_cannot_paste_settings(self):
        """An editor cannot paste settings, or a block before the settings."""
        d = self.limited_doc()
        source = self.create_doc(settings={"parAuthorOnlyEdit": False})
        assert source is not None
        self.new_par(source.document, "text")
        source_settings, text = self.pars(source)
        settings = self.pars(d)[0]
        self.copy(source, source_settings, source_settings)
        self.paste(d, par_before=settings, **DENIED)
        self.paste(d, par_after=settings, **DENIED)
        self.paste(d, par_before=settings, as_ref=True, **DENIED)
        self.copy(source, text, text)
        self.paste(d, par_before=settings, **DENIED)
        self.assertEqual(1, len(self.pars(d)))
        self.paste(d, par_after=settings)
        self.assertEqual(2, len(self.pars(d)))
        # A pasted reference to settings is not settings.
        self.copy(source, source_settings, source_settings)
        self.paste(d, par_after=settings, as_ref=True)
        self.assertEqual(3, len(self.pars(d)))
        self.assertTrue(self.is_limited(d))

    def test_editor_cannot_take_settings_into_use(self):
        """Settings after a block are not in use, so removing the block is a change."""
        self.login_test1()
        d = self.create_doc(
            self.get_personal_item_path(f"{random_id()}/doc"),
            initial_par=["#- {edit=testuser3}\nfirst", OPEN_SETTINGS, "last"],
        )
        assert d is not None
        p = self.create_preamble_for(d)
        p.document.set_settings({"parAuthorOnlyEdit": True})
        self.test_user_3.grant_access(p, AccessType.view)
        self.test_user_3.grant_access(d, AccessType.edit)
        db.session.commit()
        self.assertTrue(self.is_limited(d))
        self.login_test3()
        first = self.pars(d)[0]
        self.delete_par(d, first.get_id(), **DENIED)
        self.cut(d, first, first, **DENIED)
        self.assertEqual(3, len(self.pars(d)))

    def test_editor_cannot_load_template_with_settings(self):
        """The settings of a template need the same right."""
        d = self.limited_doc(in_preamble=True)
        for settings, error in (({"parAuthorOnlyEdit": False}, DENIED), (None, {})):
            template = self.create_doc(settings=settings)
            assert template is not None
            self.new_par(template.document, "text")
            self.json_post(f"/update/{d.id}", {"template_name": template.path}, **error)
        self.assertEqual(["text"], [p.get_markdown() for p in self.pars(d)])

    def test_whole_document_with_blocks_of_others(self):
        """Saving the whole document changes own blocks and only them."""
        d = self.limited_doc()
        self.login_test2()
        self.new_par(d.document, "first")
        self.new_par(d.document, "second")
        self.login_test3()
        self.new_par(d.document, "mine")
        _, first, second, _ = self.pars(d)

        def authors() -> list[list[str]]:
            """
            Tell who has edited the blocks.

            :return: The names of the authors of each block.
            """
            pars = self.pars(d)
            infos = d.document.get_changelog(-1).get_authorinfo(pars)
            return [infos[p.get_id()].usernames for p in pars]

        def save(text: str, original: str | None = None, **expected) -> None:
            """
            Save the whole document as the Manage page does.

            :param text: The new text.
            :param original: The text that the browser claims to have edited, or None
                for the right one.
            :param expected: The expected error, if any.
            """
            d.document.clear_mem_cache()
            self.json_post(
                f"/update/{d.id}",
                {
                    "fulltext": text,
                    "original": original or d.document.export_markdown().strip(),
                    "version": d.document.get_version(),
                },
                **expected,
            )

        def denied(par: DocParagraph) -> dict:
            """
            Give the error of a block.

            :param par: The block.
            :return: The expected response.
            """
            error = f"Only the author can edit this paragraph ({par.get_id()})."
            return {"expect_status": 403, "expect_content": error}

        before = authors()
        text = d.document.export_markdown().replace("mine", "changed")
        save(text + "\n#-\nnew\n")
        texts = ["first", "second", "changed", "new"]
        self.assertEqual(texts, [p.get_markdown() for p in self.pars(d)][1:])
        self.assertEqual([*before, ["testuser3"]], authors())

        text = d.document.export_markdown()
        blocks = [p.get_exported_markdown(export_ids=True) for p in (first, second)]
        for block in blocks:
            self.assertEqual(1, text.count(block.strip()))
        one, two = (block.strip() for block in blocks)
        save(text.replace("second", "x"), **denied(second))
        save(text.replace(two, ""), **denied(second))
        swapped = text.replace(one, "@").replace(two, one).replace("@", two)
        save(swapped, expect_status=403)
        # A false original cannot hide the change.
        changed_error = {
            "expect_status": 400,
            "expect_content": "The document changed during the save; try again.",
        }
        for original in (
            text.replace("second", "x"),
            text.replace(two, ""),
        ):
            save(text.replace("second", "x"), original, **changed_error)
        self.assertEqual(texts, [p.get_markdown() for p in self.pars(d)][1:])
        self.assertEqual([*before, ["testuser3"]], authors())

    def test_who_can_change_settings(self):
        """The owner and those listed in the setting can change the settings."""
        for setting, user, allowed in (
            (True, "testuser1", True),
            (True, "testuser3", False),
            ("manage, testuser3", "testuser3", True),
            ("manage, testuser3", "testuser2", False),
        ):
            with self.subTest(setting=setting, user=user):
                d = self.limited_doc(setting=setting)
                self.login(username=user)
                self.new_par(d.document, OPEN_SETTINGS, **({} if allowed else DENIED))
                self.assertEqual(not allowed, self.is_limited(d))

    def test_settings_without_limit(self):
        """Without the limit all editors can change the settings as before."""
        d = self.limited_doc(setting=False)
        self.new_par(d.document, '``` {settings=""}\nparAuthorOnlyEdit: true\n```')
        self.assertTrue(self.is_limited(d))

    def test_table_and_picture(self):
        """Saving a table or a picture needs the right to edit the block."""
        for setting, attr, error in (
            (True, "", "Only the author can edit this paragraph"),
            (
                False,
                " edit=manage",
                "Only users with manage access can edit this paragraph",
            ),
            (True, " edit=testuser3", None),
            (False, "", None),
        ):
            with self.subTest(setting=setting, attr=attr):
                d = self.limited_doc(setting=setting)
                self.login_test2()
                self.test_user_2.grant_access(d, AccessType.manage)
                db.session.commit()
                self.new_par(d.document, TABLE % attr)
                self.new_par(d.document, DRAWIO % attr)
                table, picture = [
                    p.get_id() for p in self.pars(d) if not p.is_setting()
                ]
                self.login_test3()
                self.check_plugin_saves(d, table, picture, error)
                self.login_test2()
                self.check_plugin_saves(d, table, picture, None)

    def check_plugin_saves(
        self, d: DocInfo, table: str, picture: str, error: str | None
    ) -> None:
        """
        Save a table in different ways and a picture as the current user.

        :param d: The document.
        :param table: The id of the block of the table.
        :param picture: The id of the block of the picture.
        :param error: The expected error, or None if saving is allowed.
        """
        before = d.document.get_version()
        ids = {"docId": d.id, "parId": table}
        cell = {"c": "x", "row": 0, "col": 0}

        def expected(par_id: str) -> dict:
            """
            Give the expected answer.

            :param par_id: The id of the block.
            :return: Arguments for the request.
            """
            if error is None:
                return {}
            return {"expect_status": 403, "expect_content": f"{error} ({par_id})."}

        for route, data in (
            ("saveCell", {"cellContent": "y", "row": 0, "col": 0}),
            ("saveMultiCell", {"cellsToSave": [cell]}),
            ("setCell", {"cellsToSave": [{**cell, "key": "color", "c": "red"}]}),
            ("addDatablockRow", {"rowId": 0}),
        ):
            self.json_post(f"/timTable/{route}", {**ids, **data}, **expected(table))
        self.json_put(
            "/jsframe/drawIOData",
            json_data={"data": f"new {before}", "par_id": picture, "doc_id": d.id},
            **expected(picture),
        )
        d.document.clear_mem_cache()
        self.assertEqual(error is not None, before == d.document.get_version())

    def history_urls(self, d: DocInfo) -> list[str]:
        """
        Get the addresses that show the earlier texts of a document.

        :param d: The document.
        :return: The addresses.
        """
        major, minor = d.document.get_version()
        return [
            f"/download/{d.id}/{major}/{minor}",
            f"/diff/{d.id}/1/0/{major}/{minor}",
            f"/version/{d.id}/{major}/{minor}",
            f"/version/{d.id}",
            f"/version/{d.path}",
            f"/changelog/{d.id}/block/{self.pars(d)[0].get_id()}/{major}/{minor}",
        ]

    def test_history_is_not_for_writers(self):
        """Those who can edit only their own blocks do not see what was deleted."""
        d = self.limited_doc()
        self.new_par(d.document, "secret")
        secret = self.pars(d)[-1].get_id()
        self.post_par(d.document, "Deleted", secret)
        for url in self.history_urls(d):
            self.get(url, expect_status=403)
        item = self.get(f"/manage/{d.path}", as_tree=True)
        scripts = "".join(s.text or "" for s in item.cssselect("script"))
        self.assertIn(d.path, scripts)
        self.assertNotIn('"fulltext"', scripts)
        self.assertNotIn('"versions"', scripts)
        self.json_put(
            f"/changeTitle/{d.id}", {"new_title": "changed"}, expect_status=403
        )
        # The notifications can be ordered.
        self.json_post(
            f"/notify/{d.id}",
            {
                "email_doc_modify": True,
                "email_comment_add": False,
                "email_comment_modify": False,
                "email_answer_add": False,
                "email_annotation_add": False,
                "email_annotation_modify": False,
            },
        )
        # Saving a document where everything is his own does not tell the versions.
        d = self.limited_doc(in_preamble=True)
        self.new_par(d.document, "own")
        text = d.document.export_markdown()
        r = self.json_post(f"/update/{d.id}", {"fulltext": text, "original": text})
        self.assertEqual([], r["versions"])
        # An old version is not merged, as the answer would tell its text.
        r = self.json_post(
            f"/update/{d.id}",
            {"fulltext": text, "original": text, "version": [1, 0]},
        )
        self.assertEqual([], r["versions"])
        self.assertNotIn("base_text", r)

    def test_who_sees_history(self):
        """The setting tells who sees the history; a manager sees it always."""
        group = self.test_user_3.get_personal_group().name
        for setting, right, allowed in (
            (True, AccessType.edit, False),
            (True, AccessType.teacher, False),
            (True, AccessType.manage, True),
            ("teacher", AccessType.edit, False),
            ("teacher", AccessType.teacher, True),
            (group, AccessType.edit, True),
            (False, AccessType.edit, True),
        ):
            with self.subTest(setting=setting, right=right):
                d = self.limited_doc(setting=setting)
                self.test_user_3.grant_access(d, right)
                db.session.commit()
                for url in self.history_urls(d):
                    self.get(url, expect_status=200 if allowed else 403)
                self.json_post(
                    f"/changelog/{d.id}/search",
                    {"text": "x", "content": True},
                    expect_status=200 if allowed else 403,
                )
                self.json_put(
                    f"/changeTitle/{d.id}",
                    {"new_title": "changed"},
                    expect_status=200 if allowed else 403,
                )
        # The edit right is needed too.
        self.test_user_3.remove_access(d.id, "edit")
        self.test_user_3.grant_access(d, AccessType.view)
        db.session.commit()
        for url in self.history_urls(d):
            self.get(url, expect_status=403)

    def test_mails_do_not_tell_history(self):
        """A mail has the new text, but not the deleted one or a link to changes."""
        for setting, tells in ((True, False), (False, True)):
            with self.subTest(setting=setting):
                d = self.limited_doc(setting=setting)
                self.json_post(
                    f"/notify/{d.id}",
                    {
                        "email_doc_modify": True,
                        "email_comment_add": False,
                        "email_comment_modify": False,
                        "email_answer_add": False,
                        "email_annotation_add": False,
                        "email_annotation_modify": False,
                    },
                )
                self.login_test1()
                process_pending_notifications()
                self.new_par(d.document, "written")
                process_pending_notifications()
                added = sent_mails_in_testing[-1]
                self.assertEqual(self.test_user_3.email, added["rcpt"])
                self.assertIn("written", added["msg"])
                self.assertEqual(tells, "/diff/" in added["msg"])
                self.delete_par(d, self.pars(d)[-1].get_id())
                process_pending_notifications()
                deleted = sent_mails_in_testing[-1]
                self.assertIn("Paragraph deleted", deleted["msg"])
                self.assertEqual(tells, "written" in deleted["msg"])
                self.assertEqual(tells, "/diff/" in deleted["msg"])
