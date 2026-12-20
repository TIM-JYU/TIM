"""Tests for references whose rd is a path relative to the referring document."""

from timApp.tests.server.timroutetest import TimRouteTest


class RelativeReferenceTest(TimRouteTest):
    def test_relative_references_in_both_directions_and_through_a_reference(self):
        self.login_test1()
        base = self.get_personal_item_path("relrefs")
        koti = self.try_create_doc(f"{base}/koti", initial_par="Koti text")
        koti_par = koti.document.get_paragraphs()[0].get_id()
        week = self.try_create_doc(
            f"{base}/tehtavat/viikko1/tehtava1", initial_par="Week text"
        )
        week_par = week.document.get_paragraphs()[0].get_id()
        ohjeet = self.try_create_doc(
            f"{base}/ohjeet", initial_par=f'#- {{rd="koti" rp="{koti_par}"}}'
        )
        tehtavaohjeet = self.try_create_doc(
            f"{base}/tehtavat/tehtavaohjeet",
            initial_par=f'#- {{rd="../koti" rp="{koti_par}"}}',
        )
        ref_par = tehtavaohjeet.document.get_paragraphs()[0].get_id()
        down = self.try_create_doc(
            f"{base}/alas",
            initial_par=f'#- {{rd="tehtavat/viikko1/tehtava1" rp="{week_par}"}}',
        )
        up = self.try_create_doc(
            f"{base}/tehtavat/viikko1/tehtava2",
            initial_par=f'#- {{rd="../../koti" rp="{koti_par}"}}',
        )
        # A reference to a reference: the inner ../koti is relative to
        # tehtavaohjeet, not to this document.
        through = self.try_create_doc(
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

    def test_zip_round_trip_keeps_the_form_of_references(self):
        from io import BytesIO
        import zipfile

        from timApp.document.docentry import DocEntry
        from timApp.folder.folder import Folder

        self.login_test1()
        base = self.get_personal_item_path("relrefs-trip")
        koti = self.try_create_doc(f"{base}/koti", initial_par="Koti text")
        muu = self.try_create_doc(f"{base}/muu", initial_par="Muu text")
        pid = koti.document.get_paragraphs()[0].get_id()
        mid = muu.document.get_paragraphs()[0].get_id()
        self.try_create_doc(
            f"{base}/ohjeet",
            initial_par=[
                f'#- {{rd="{koti.id}" rp="{pid}"}}',
                f'#- {{rd="../relrefs-trip/koti" rp="{pid}"}}',
                f'#- {{rd="{koti.id}" rp="{pid}"}}',
            ],
        )
        ohjeet = DocEntry.find_by_path(f"{base}/ohjeet")
        assert ohjeet is not None
        before = ohjeet.document.export_markdown()
        root = Folder.find_by_path(base)
        assert root is not None
        data = self.json_post(f"/zip/{root.id}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(data)) as zf:
            text = zf.read("ohjeet").decode()
            others = {n: zf.read(n) for n in zf.namelist() if n != "ohjeet"}
        self.assertIn(f'rd="{koti.path}"', text)
        # The last reference is changed to another document.
        last = text.rsplit(f'rd="{koti.path}" rp="{pid}"', 1)
        changed = f'rd="{muu.path}" rp="{mid}"'.join(last)
        for content in (text, changed):
            buf = BytesIO()
            with zipfile.ZipFile(buf, "w") as zf:
                for name, raw in others.items():
                    zf.writestr(name, raw)
                zf.writestr("ohjeet", content)
            self.post(
                f"/unzip/{root.id}", data={"file": (BytesIO(buf.getvalue()), "t.zip")}
            )
        ohjeet = DocEntry.find_by_path(f"{base}/ohjeet")
        assert ohjeet is not None
        ohjeet.document.clear_mem_cache()
        after = ohjeet.document.export_markdown()
        # Unchanged references keep their form in TIM.
        self.assertIn(f'rd="{koti.id}" rp="{pid}"', after)
        self.assertIn('rd="../relrefs-trip/koti"', after)
        self.assertNotIn(f'rd="{koti.path}"', after)
        self.assertIn(f'rd="{muu.path}" rp="{mid}"', after)
        self.assertEqual(2, before.count(f'rd="{koti.id}"'))
        self.assertEqual(1, after.count(f'rd="{koti.id}"'))

    def test_export_keeps_ids_when_they_are_global(self):
        from io import BytesIO
        import zipfile
        from unittest import mock

        from timApp.folder.folder import Folder
        from timApp.tim_app import app

        self.login_test1()
        base = self.get_personal_item_path("relrefs-global")
        koti = self.try_create_doc(f"{base}/koti", initial_par="Koti text")
        pid = koti.document.get_paragraphs()[0].get_id()
        self.try_create_doc(
            f"{base}/ohjeet", initial_par=f'#- {{rd="{koti.id}" rp="{pid}"}}'
        )
        root = Folder.find_by_path(base)
        assert root is not None
        for machine, rd in ((-1, koti.path), (0, str(koti.id)), (3, str(koti.id))):
            with self.subTest(machine=machine), mock.patch.dict(
                app.config, {"TIM_MACHINE_ID": machine}
            ):
                data = self.json_post(f"/zip/{root.id}", {"exclude": ""})
                with zipfile.ZipFile(BytesIO(data)) as zf:
                    self.assertIn(f'rd="{rd}"', zf.read("ohjeet").decode())
