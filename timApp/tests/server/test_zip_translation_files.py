"""Files of translations in the transfers between TIMs."""

import json
import zipfile
from io import BytesIO

from timApp.document.docentry import DocEntry
from timApp.document.docsettings import resolve_settings_for_pars
from timApp.document.docinfo import DocInfo
from timApp.item.block import Block, BlockType
from timApp.item.zip_attachments import has_own_uploads
from timApp.item.zip_export import ZIP_METADATA_NAME
from timApp.tests.server.test_zip_attachments import PNG, make_zip
from timApp.tests.server.test_zip_shared_uploads import OTHER_BASE, as_other_machine
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.upload.uploadedfile import UploadedFile

NAMES = ("orig.png", "plain.png", "thumb.png", "code.png")
"""The files: of the original, of a block of the translation, of a plugin of
the translation, and of a code example, which no document shows."""


def file_ids(doc: DocInfo) -> set[int]:
    """List the uploads of a document.

    :param doc: The document or translation.
    :return: The ids of its files.
    """
    return {b.id for b in doc.block.children if b.type_id == BlockType.Image.value}


class TranslationFilesTest(TimRouteTest):
    """A file that only a translation refers to is transferred too."""

    def upload(self, name: str, content: bytes, *docs: DocInfo) -> int:
        """Save an image to documents.

        :param name: Name of the image.
        :param content: Content of the image.
        :param docs: The documents that it belongs to.
        :return: The id of the image.
        """
        image = UploadedFile.save_new(name, BlockType.Image, file_data=content)
        for doc in docs:
            # The requests of the test end the session that read the document.
            block = db.session.get(Block, doc.id)
            assert block is not None
            block.children.append(image.block)
        db.session.commit()
        return image.id

    def make_translated(self, path: str) -> tuple[int, DocInfo, DocInfo, dict]:
        """Make a document whose translation has images of its own.

        :param path: TIM path of a new folder for the document.
        :return: Id of the folder, the document, its translation and the ids
            of the images by name.
        """
        root = self.create_folder(path)
        doc = self.try_create_doc(
            f"{path}/doc",
            initial_par="``` {plugin=showVideo}\nfile: x.mp4\n```\n#-\ntext\n#-\ncode",
        )
        tr = self.try_create_translation(doc, lang="en-US")
        ids = {
            name: self.upload(name, PNG + name.encode(), doc, tr)
            for name in ("orig.png", "code.png")
        }
        for name in ("plain.png", "thumb.png"):
            ids[name] = self.upload(name, PNG + name.encode(), tr)
        pars = doc.document.get_paragraphs()
        doc.document.modify_paragraph(
            pars[1].get_id(), f"![k](/images/{ids['orig.png']}/orig.png)"
        )
        plugin, text, code = tr.document.get_paragraphs()
        for par, markdown in (
            (
                plugin,
                "```\nfile: x.mp4\n"
                f"thumbnailFile: /images/{ids['thumb.png']}/thumb.png\n```",
            ),
            (text, f"![k](/images/{ids['plain.png']}/plain.png)"),
            (code, f"`/images/{ids['code.png']}/code.png`"),
        ):
            tr.document.modify_paragraph(par.get_id(), markdown)
        db.session.commit()
        return root["id"], doc, tr, ids

    def export(self, folder_id: int) -> tuple[bytes, dict]:
        """Export a folder as machine 7.

        :param folder_id: The folder.
        :return: The ZIP and its metadata.
        """
        with self.temp_config({"TIM_MACHINE_ID": 7}):
            exported = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            return exported, json.loads(zf.read(ZIP_METADATA_NAME))

    def receive(self, folder_id: int, files: dict) -> dict:
        """Import a ZIP as machine 100.

        :param folder_id: The destination folder.
        :param files: Content by path.
        :return: The import result.
        """
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            return self.post(
                f"/unzip/{folder_id}", data={"file": (make_zip(files), "t.zip")}
            )

    def test_files_of_a_translation_are_transferred(self):
        self.login_test1()
        folder_id, doc, tr, ids = self.make_translated(
            self.get_personal_item_path("tr-files-source")
        )
        exported, metadata = self.export(folder_id)
        documents = {a["path"]: a["documents"] for a in metadata["attachments"]}
        both = ["doc", "doc[en-US]"]
        self.assertEqual(
            {
                f"local.files/doc/{ids['orig.png']}_orig.png": both,
                f"local.files/doc[en-US]/{ids['plain.png']}_plain.png": ["doc[en-US]"],
                f"local.files/doc[en-US]/{ids['thumb.png']}_thumb.png": ["doc[en-US]"],
            },
            documents,
        )

        new = {old: OTHER_BASE + 50 + n for n, old in enumerate(ids.values())}
        new |= {doc.id: OTHER_BASE + 60, tr.id: OTHER_BASE + 61}
        target = self.get_personal_item_path("tr-files-target")
        dest = self.create_folder(target)
        files = as_other_machine(exported, new)
        result = self.receive(dest["id"], files)
        self.assertEqual([], result["skipped"])
        self.assertEqual([], result["missing_files"])
        # The documents refer to them by the id.
        self.assertEqual([], result["unreferenced_files"])
        # Each file is counted once, though orig.png is in two documents.
        self.assertEqual({"all": 3, "attached": 3}, result["file_counts"])
        copy = DocEntry.find_by_path(f"{target}/doc")
        copy_tr = DocEntry.find_by_path(f"{target}/doc/en-US")
        assert copy is not None and copy_tr is not None
        moved = {name: new[old] for name, old in ids.items()}
        self.assertEqual({moved["orig.png"]}, file_ids(copy))
        self.assertEqual(
            {moved[name] for name in ("orig.png", "plain.png", "thumb.png")},
            file_ids(copy_tr),
        )
        self.get(f"/files/{moved['thumb.png']}/thumb.png")

        # As a course transferred before the translations had their files: a
        # new transfer adds them, though no document has changed.
        thumb = db.session.get(Block, moved["thumb.png"])
        assert thumb is not None
        thumb.parents = []
        db.session.delete(thumb)
        db.session.commit()
        result = self.receive(dest["id"], files)
        self.assertEqual(
            [
                {
                    "path": f"local.files/doc[en-US]/{moved['thumb.png']}_thumb.png",
                    "document": "doc[en-US]",
                }
            ],
            result["attached_files"],
        )
        self.assertEqual([], result["updated_documents"])
        self.assertEqual({"all": 3, "attached": 1}, result["file_counts"])

    def test_missing_file_is_told(self):
        """A file that is neither in the ZIP nor told by it is reported."""
        self.login_test1()
        folder_id, doc, tr, ids = self.make_translated(
            self.get_personal_item_path("tr-missing-source")
        )
        exported, _metadata = self.export(folder_id)
        new = {old: OTHER_BASE + 70 + n for n, old in enumerate(ids.values())}
        new |= {doc.id: OTHER_BASE + 80, tr.id: OTHER_BASE + 81}
        files = as_other_machine(exported, new)
        # As an export of a TIM that does not look for the files of translations.
        thumb = f"local.files/doc[en-US]/{new[ids['thumb.png']]}_thumb.png"
        del files[thumb]
        metadata = json.loads(files[ZIP_METADATA_NAME])
        metadata["attachments"] = [
            a for a in metadata["attachments"] if a["path"] != thumb
        ]
        files[ZIP_METADATA_NAME] = json.dumps(metadata).encode()
        dest = self.create_folder(self.get_personal_item_path("tr-missing-target"))
        result = self.receive(dest["id"], files)
        self.assertEqual(
            [
                {
                    "document": "doc[en-US]",
                    "path": f"{new[ids['thumb.png']]}/thumb.png",
                    "reason": "There is no file with this id here, "
                    "and the transfer did not have it.",
                }
            ],
            result["missing_files"],
        )

    def test_files_shared_with_the_translation_are_own(self):
        """The translation goes to the trash with its original, so the files
        that only they have would be lost."""
        self.login_test1()
        _folder_id, doc, tr, ids = self.make_translated(
            self.get_personal_item_path("tr-own")
        )
        self.assertTrue(has_own_uploads(doc.id))
        other = self.create_doc()
        for file_id in ids.values():
            other.block.children.append(db.session.get(Block, file_id))
        db.session.commit()
        self.assertFalse(has_own_uploads(doc.id))

    def test_reading_settings_keeps_the_attributes(self):
        """Reading the settings of a translation changes nothing in an export of it,
        also if the reference to the original is broken."""
        self.login_test1()
        doc = self.create_doc(initial_par='``` {settings=""}\nmacros:\n  a: b\n```')
        tr = self.create_translation(doc)
        assert tr is not None
        for broken in ({}, {"rp": "doesnotexist"}, {"rd": "x"}, {"rd": "99999999"}):
            with self.subTest(broken=broken):
                tr.document.clear_mem_cache()
                par = tr.document.get_paragraphs()[0]
                for name, value in broken.items():
                    par.set_attr(name, value)
                self.assertEqual("tr", par.get_attr("r"))
                before = list(par.get_attrs().items())
                exported = par.get_exported_markdown(export_ids=True)
                resolve_settings_for_pars([par])
                self.assertEqual(before, list(par.get_attrs().items()))
                self.assertEqual(exported, par.get_exported_markdown(export_ids=True))
