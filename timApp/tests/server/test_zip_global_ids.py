"""ZIP transfer with global ids: the ids that the export gives, and items
created with a given id."""

import json
import zipfile
from io import BytesIO

from timApp.document.docentry import DocEntry
from timApp.folder.folder import Folder
from timApp.item.block import Block, BlockType, insert_block
from timApp.item.zip_export import ZIP_METADATA_NAME
from timApp.tests.server.test_zip_attachments import PNG, make_zip, uploads
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.upload.uploadedfile import UploadedFile

OTHER_MACHINE_ID = 7 * 10**11 + 5
"""An id of machine 7, which the test database does not give."""


class ZipExportIdsTest(TimRouteTest):
    """The ids and creation times that an export writes in its metadata."""

    def try_export_metadata(self, folder_id: int) -> dict:
        """Export a folder and read the metadata of the ZIP.

        :param folder_id: The id of the folder.
        :return: The metadata.
        """
        exported = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(exported)) as zf:
            return json.loads(zf.read(ZIP_METADATA_NAME))

    def test_export_writes_ids_and_creation_times(self):
        """Folders, documents and files get their ids and creation times,
        a file the documents it belongs to, and the source its machine."""
        self.login_test1()
        path = self.get_personal_item_path("zip-global-ids")
        root = self.create_folder(path)
        self.post(
            f"/unzip/{root['id']}",
            data={
                "file": (
                    make_zip(
                        {
                            "x/orig": "![k](/images/%%docpath%%/kuva.png)\n",
                            "x/kuva.png": PNG,
                            "y/kopio": "text\n",
                        }
                    ),
                    "t.zip",
                )
            },
        )
        image = uploads(f"{path}/x/orig")[0]
        # A copy of a document shares its files.
        kopio = DocEntry.find_by_path(f"{path}/y/kopio")
        assert kopio is not None
        kopio.block.children.append(image.block)
        db.session.commit()
        x = Folder.find_by_path(f"{path}/x")
        orig = DocEntry.find_by_path(f"{path}/x/orig")
        assert x is not None and orig is not None
        x_block = x.block
        assert x_block is not None
        x_id, x_created, orig_id = x.id, x_block.created, orig.id
        image_block = image.block
        image_id, image_created = image.id, image_block.created

        metadata = self.try_export_metadata(root["id"])
        items = {i["path"]: i for i in metadata["items"]}
        self.assertEqual(root["id"], items[""]["folder_id"])
        self.assertEqual(x_id, items["x"]["folder_id"])
        self.assertEqual(x_created.isoformat(), items["x"]["created"])
        self.assertEqual(orig_id, items["x/orig"]["doc_id"])
        self.assertNotIn("folder_id", items["x/orig"])
        self.assertIn("created", items["x/orig"])
        self.assertEqual(
            [
                {
                    "path": "x/kuva.png",
                    "id": image_id,
                    "created": image_created.isoformat(),
                    "documents": ["x/orig", "y/kopio"],
                }
            ],
            metadata["attachments"],
        )
        # Without a machine id, the ids are not global.
        self.assertNotIn("machine_id", metadata["source"])
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            metadata = self.try_export_metadata(root["id"])
        self.assertEqual(100, metadata["source"]["machine_id"])


class CreateWithIdTest(TimRouteTest):
    """Items created with a given id, as an import with global ids does."""

    def test_create_with_given_id(self):
        """Blocks, documents, folders and files can be created with a given id."""
        self.login_test1()
        owner = self.test_user_1.get_personal_group()
        path = self.get_personal_item_path("zip-given-ids")
        block = insert_block(BlockType.Folder, "b", None, OTHER_MACHINE_ID)
        self.assertEqual(OTHER_MACHINE_ID, block.id)
        folder = Folder.create(f"{path}/f", owner, block_id=OTHER_MACHINE_ID + 1)
        db.session.flush()
        self.assertEqual(OTHER_MACHINE_ID + 1, folder.id)
        doc = DocEntry.create(f"{path}/d", owner, block_id=OTHER_MACHINE_ID + 2)
        self.assertEqual(OTHER_MACHINE_ID + 2, doc.id)
        self.assertEqual(OTHER_MACHINE_ID + 2, doc.document.doc_id)
        upload = UploadedFile.save_new(
            "a.png", BlockType.Image, file_data=PNG, block_id=OTHER_MACHINE_ID + 3
        )
        self.assertEqual(OTHER_MACHINE_ID + 3, upload.id)
        self.assertTrue(upload.filesystem_path.is_file())
        db.session.commit()
        self.assertEqual(
            "d", db.session.get(Block, OTHER_MACHINE_ID + 2).description.rsplit("/")[-1]
        )
        # A new block still gets an id of its own machine.
        new_block = insert_block(BlockType.Folder, "n")
        db.session.flush()
        self.assertLess(new_block.id, OTHER_MACHINE_ID)

    def test_given_id_must_be_free_and_positive(self):
        """An id that a block has, or that is not positive, is refused."""
        self.login_test1()
        existing = insert_block(BlockType.Folder, "e")
        db.session.flush()
        for block_id in (existing.id, 0, -5):
            with self.assertRaises(ValueError):
                insert_block(BlockType.Folder, "x", None, block_id)
