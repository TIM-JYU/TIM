import random

from timApp.auth.accesstype import AccessType
from timApp.document.docparagraph import DocParagraph
from timApp.readmark.readings import mark_read, get_readings
from timApp.readmark.readparagraphtype import ReadParagraphType
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db


class ClipboardTest(TimRouteTest):
    def test_invalid(self):
        self.login_test2()
        d = self.try_create_doc(initial_par=["test1", "test2", "test3"])
        pars = d.document.get_paragraphs()
        self.cut(
            d,
            DocParagraph.create(par_id="a", doc=d.document),
            DocParagraph.create(par_id="b", doc=d.document),
            expect_status=400,
            expect_content={"error": f"Document {d.id}: Paragraph not found: a"},
        )
        self.copy(
            d,
            DocParagraph.create(par_id="a", doc=d.document),
            DocParagraph.create(par_id="b", doc=d.document),
            expect_status=400,
            expect_content={"error": f"Document {d.id}: Paragraph not found: a"},
        )
        self.paste(
            d,
            DocParagraph.create(par_id="a", doc=d.document),
            expect_status=400,
            expect_content={"error": "The clipboard is empty."},
        )
        self.cut(
            d,
            pars[0],
            DocParagraph.create(par_id="b", doc=d.document),
            expect_status=400,
            expect_content={"error": f"Document {d.id}: Paragraph not found: b"},
        )
        self.cut(
            d,
            DocParagraph.create(par_id="b", doc=d.document),
            pars[0],
            expect_status=400,
            expect_content={"error": f"Document {d.id}: Paragraph not found: b"},
        )
        self.copy(
            d,
            pars[0],
            DocParagraph.create(par_id="b", doc=d.document),
            expect_status=400,
            expect_content={"error": f"Document {d.id}: Paragraph not found: b"},
        )
        self.copy(
            d,
            DocParagraph.create(par_id="b", doc=d.document),
            pars[0],
            expect_status=400,
            expect_content={"error": f"Document {d.id}: Paragraph not found: b"},
        )

        self.cut(d, pars[0], pars[0])
        self.paste(
            d,
            pars[0],
            expect_status=400,
            expect_content={
                "error": f"Document {d.id}: Paragraph not found: {pars[0].get_id()}"
            },
        )

    def test_copy_one(self):
        self.login_test1()
        test_pars = ["test1", "test2", "test3"]
        d = self.try_create_doc(initial_par=test_pars)
        pars = d.document.get_paragraphs()
        self.copy(d, pars[0], pars[0])
        self.show(d)
        self.paste(d, par_after=pars[2])
        d.document.clear_mem_cache()
        pars_new = d.document.get_paragraphs()
        self.assertListEqual(test_pars, [p.get_markdown() for p in pars_new[0:3]])
        self.assertTrue(pars_new[0].is_same_as(pars_new[3]))

    def test_copy_many(self):
        self.login_test1()
        test_pars = ["test1", "test2", "test3", "test4"]
        d = self.try_create_doc(initial_par=test_pars)
        pars = d.document.get_paragraphs()
        mark_read(
            usergroup_id=self.current_group().id,
            doc=d.document,
            par=pars[0],
            read_type=ReadParagraphType.click_red,
        )
        mark_read(
            usergroup_id=self.current_group().id,
            doc=d.document,
            par=pars[0],
            read_type=ReadParagraphType.hover_par,
        )
        mark_read(
            usergroup_id=self.current_group().id,
            doc=d.document,
            par=pars[1],
            read_type=ReadParagraphType.hover_par,
        )
        db.session.commit()
        self.copy(d, pars[0], pars[2])
        self.paste(d, par_after=pars[2])
        d.document.clear_mem_cache()
        pars_new = d.document.get_paragraphs()
        new_readings = get_readings(self.current_group().id, d.document)
        # Copying readings has been disabled for now; see comment in routes_clipboard.py.
        self.assertEqual(3, len(new_readings))
        self.assertEqual(
            1,
            len(
                list(
                    filter(
                        lambda r: r.type == ReadParagraphType.click_red, new_readings
                    )
                )
            ),
        )
        self.assertEqual(
            2,
            len(
                list(
                    filter(
                        lambda r: r.type == ReadParagraphType.hover_par, new_readings
                    )
                )
            ),
        )
        self.assertListEqual(
            ["test1", "test2", "test3", "test1", "test2", "test3", "test4"],
            [p.get_markdown() for p in pars_new],
        )

    def test_copy_readings_nonteacher(self):
        self.login_test1()
        d1 = self.try_create_doc(initial_par="test")
        pars = d1.document.get_paragraphs()
        mark_read(
            usergroup_id=self.current_group().id,
            doc=d1.document,
            par=pars[0],
            read_type=ReadParagraphType.click_red,
        )
        mark_read(
            usergroup_id=self.current_group().id,
            doc=d1.document,
            par=pars[0],
            read_type=ReadParagraphType.hover_par,
        )
        db.session.commit()

        self.json_put(
            f"/permissions/add",
            {
                "time": {
                    "type": "always",
                },
                "id": d1.id,
                "type": AccessType.copy.value,
                "groups": ["testuser3"],
                "confirm": False,
            },
        )

        self.login_test3()
        d2 = self.try_create_doc()
        self.copy(d1, pars[0], pars[0])
        self.paste(d2, par_after=DocParagraph.help_par())
        new_readings = get_readings(self.current_group().id, d2.document)
        self.assertEqual(1, len(d2.document.get_paragraphs()))
        self.assertEqual(0, len(new_readings))

    def test_copy_to_empty(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["test1", "test2"])
        pars = d.document.get_paragraphs()

        d2 = self.try_create_doc()
        self.copy(d, pars[0], pars[1])
        self.paste(d2, par_after=DocParagraph.help_par())
        d2_pars = d2.document.get_paragraphs()
        self.assertEqual(pars, d2_pars)

        d3 = self.try_create_doc()
        self.copy(d, pars[0], pars[1])
        self.paste(d3, par_before=DocParagraph.help_par())
        d3_pars = d3.document.get_paragraphs()
        self.assertEqual(pars, d3_pars)

    def test_random_actions(self):
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
#- {area=a1}
#- {area_end=a1}
#- {area=a2}
#-
test
#- {area_end=a2}
#- {area=a3}
#-
test
#- {area=a4}
#-
test
#-
test
#- {area_end=a4}
#-
test
#-
test
#-
test
#- {area_end=a3}
#-
test
#-
test
#- {area=a5}
#-
test
#-
test
#- {area_end=a5}
""".replace(
                "area", "xxx"
            )
        )
        random.seed(0)
        message = ""
        for i in range(0, 10):
            d.document.clear_mem_cache()
            pars = d.document.get_paragraphs()
            ids = [p.get_id() for p in pars]
            self.assertEqual(len(ids), len(set(ids)))
            self.assertEqual(21, len(pars), msg=message)
            first: DocParagraph = random.choice(pars)
            second: DocParagraph = random.choice(pars)
            first_index = pars.index(first)
            second_index = pars.index(second)
            if first_index > second_index:
                first_index, second_index = second_index, first_index
            del pars[first_index : second_index + 1]
            if not pars:
                continue
            pos = random.choice(pars)
            is_before = random.choice((True, False))
            message = f"""
First: {first.get_id()}, second: {second.get_id()}, pos: {pos.get_id()}, is_before: {is_before}
Index 1: {first_index}, index 2: {second_index}

Document:

{d.document.export_markdown()}
            """

            self.cut(d, first, second)
            d.document.clear_mem_cache()
            pars = d.document.get_paragraphs()

            self.assertEqual(
                21 - abs(first_index - second_index) - 1, len(pars), msg=message
            )
            new_ids = [p.get_id() for p in pars]
            self.assertNotIn(first.get_id(), new_ids)
            self.assertNotIn(second.get_id(), new_ids)

            if is_before:
                self.paste(d, par_before=pos)
            else:
                self.paste(d, par_after=pos)

    def test_paste_permission(self):
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
#- {plugin=csPlugin}
stem: x
        """
        )
        self.test_user_2.grant_access(d, AccessType.view)
        db.session.commit()
        self.login_test2()
        par = d.document.get_paragraphs()[0]
        self.copy(d, par, par)
        d2 = self.try_create_doc(initial_par="test2")
        par2 = d2.document.get_paragraphs()[0]
        self.paste(d2, as_ref=False, expect_status=403, par_after=par2)
        self.paste(d2, as_ref=True, par_after=par2)

    def test_cut_to_other_doc(self):
        self.login_test1()
        d = self.try_create_doc(initial_par="test")
        p = d.document.get_paragraphs()[0]
        self.cut(d, p, p)
        d2 = self.try_create_doc(initial_par="x")
        p2 = d2.document.get_paragraphs()[0]
        self.paste(d2, par_after=p2)

    def test_copy_area_as_ref(self):
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
#- {area=a}

#-
1

#-
2

#- {area_end=a}
        """
        )
        d2 = self.try_create_doc(initial_par="test")
        d_pars = d.document.get_paragraphs()
        self.copy(d, d_pars[0], d_pars[-1], area_name="a")
        self.paste(d2, par_after=d2.document.get_paragraphs()[0], as_ref=True)
        d2.document.clear_mem_cache()
        d2_par = d2.document.get_paragraphs()[-1]
        self.assertEqual("a", d2_par.attrs["ra"])
        self.assertEqual(str(d.id), d2_par.attrs["rd"])

    def test_paste_as_ref_by_path(self):
        self.login_test1()
        d = self.try_create_doc(initial_par=["1", "2"])
        d2 = self.try_create_doc(initial_par="test")
        p1, p2 = d.document.get_paragraphs()
        self.copy(d, p1, p2)
        self.paste(
            d2, par_after=d2.document.get_paragraphs()[0], as_ref=True, ref_path="full"
        )
        d2.document.clear_mem_cache()
        pars = d2.document.get_paragraphs()
        self.assertEqual([d.path, d.path], [p.get_attr("rd") for p in pars[1:]])
        self.assertEqual(
            [p1.get_id(), p2.get_id()], [p.get_attr("rp") for p in pars[1:]]
        )
        # The reference by path finds the paragraph.
        self.assertEqual("1", pars[1].get_referenced_pars()[0].get_markdown())

    def test_paste_area_as_ref_by_path(self):
        self.login_test1()
        d = self.try_create_doc(
            initial_par="""
#- {area=a}

#-
1

#- {area_end=a}
        """
        )
        d_pars = d.document.get_paragraphs()
        self.copy(d, d_pars[0], d_pars[-1], area_name="a")
        d2 = self.try_create_doc(initial_par="test")
        self.paste(
            d2, par_after=d2.document.get_paragraphs()[0], as_ref=True, ref_path="full"
        )
        d2.document.clear_mem_cache()
        par = d2.document.get_paragraphs()[-1]
        self.assertEqual("a", par.get_attr("ra"))
        self.assertEqual(d.path, par.get_attr("rd"))

    def test_paste_as_ref_by_relative_path(self):
        self.login_test1()
        base = self.get_personal_item_path("relpaste")
        koti = self.try_create_doc(f"{base}/koti", initial_par="Koti")
        p = koti.document.get_paragraphs()[0]
        self.copy(koti, p, p)
        cases = [
            (f"{base}/ohjeet", "koti"),
            (f"{base}/tehtavat/viikko1/t1", "../../koti"),
        ]
        for path, rd in cases:
            with self.subTest(path=path):
                d = self.try_create_doc(path, initial_par="x")
                self.paste(
                    d,
                    par_after=d.document.get_paragraphs()[0],
                    as_ref=True,
                    ref_path="relative",
                )
                d.document.clear_mem_cache()
                par = d.document.get_paragraphs()[-1]
                self.assertEqual(rd, par.get_attr("rd"))
                self.assertEqual("Koti", par.get_referenced_pars()[0].get_markdown())

    def test_relative_doc_path(self):
        from timApp.item.zip_export import relative_doc_path

        self.assertEqual("koti", relative_doc_path("k/x/koti", "k/x"))
        self.assertEqual("../koti", relative_doc_path("k/x/koti", "k/x/t"))
        self.assertEqual("t/v/t1", relative_doc_path("k/x/t/v/t1", "k/x"))
        self.assertEqual("../../tie/y", relative_doc_path("k/tie/y", "k/ohj1/a"))
        # Not out of the top folder, nor out of a user's own folder.
        self.assertIsNone(relative_doc_path("kurssit/y", "users/vesal/x"))
        self.assertIsNone(relative_doc_path("users/kalle/tiedot", "users/vesal"))
        self.assertEqual("x/d", relative_doc_path("users/vesal/x/d", "users/vesal"))
        self.assertIsNone(relative_doc_path("koti", ""))
