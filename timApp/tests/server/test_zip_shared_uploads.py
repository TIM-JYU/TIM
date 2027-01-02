"""Uploads that several documents share, transferred to another TIM."""

import json
import re
import zipfile
from io import BytesIO

from sqlalchemy import select

from timApp.document.docentry import DocEntry
from timApp.item.block import Block
from timApp.item.zip_export import ZIP_METADATA_NAME
from timApp.tests.server.test_zip_attachments import PNG, make_zip, uploads
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db, run_sql

OTHER_BASE = 7 * 10**11
"""The first id of machine 7, as the other TIM."""


def as_other_machine(exported: bytes, ids: dict[int, int]) -> dict[str, bytes]:
    """Read an export as machine 7 would have made it, with its ids.

    :param exported: The ZIP of an export of this TIM.
    :param ids: The id of machine 7 of each id of this TIM.
    :return: The files of the ZIP.
    """
    files: dict[str, bytes] = {}
    with zipfile.ZipFile(BytesIO(exported)) as zf:
        for name in zf.namelist():
            if name.endswith("/"):
                continue
            data = zf.read(name)
            new_name = name
            for old, new in ids.items():
                new_name = new_name.replace(f"{old}_", f"{new}_")
            if name == ZIP_METADATA_NAME:
                metadata = json.loads(data)
                metadata["source"]["machine_id"] = 7
                for item in metadata["items"] + metadata.get("attachments", []):
                    for key in ("doc_id", "folder_id", "id"):
                        if item.get(key) in ids:
                            item[key] = ids[item[key]]
                for item in metadata.get("attachments", []):
                    for old, new in ids.items():
                        item["path"] = item["path"].replace(f"{old}_", f"{new}_")
                data = json.dumps(metadata).encode()
            elif not name.endswith(".png"):
                text = data.decode()
                for old, new in ids.items():
                    text = re.sub(rf"\b{old}\b", str(new), text)
                data = text.encode()
            files[new_name] = data
    return files


class SharedUploadTest(TimRouteTest):
    """A file that several documents share keeps its id in another TIM."""

    def make_shared(self, root_id: int, source: str) -> tuple[int, dict[str, int]]:
        """Make three documents that share one image and refer to it by id.

        :param root_id: Id of the folder.
        :param source: TIM path of the folder.
        :return: The id of the image and the id of each document by path.
        """
        self.post(
            f"/unzip/{root_id}",
            data={
                "file": (
                    make_zip(
                        {
                            "x/orig": "![k](/images/%%docpath%%/kuva.png)\n",
                            "x/kuva.png": PNG,
                            "y/kopio": "text\n",
                            "z/kolmas": "text\n",
                        }
                    ),
                    "t.zip",
                )
            },
        )
        image = uploads(f"{source}/x/orig")[0]
        # Copies of a document share its uploads, and refer to them by id.
        doc_ids = {}
        for path in ("x/orig", "y/kopio", "z/kolmas"):
            doc = DocEntry.find_by_path(f"{source}/{path}")
            assert doc is not None
            doc_ids[path] = doc.id
            if path != "x/orig":
                doc.block.children.append(image.block)
        db.session.commit()
        image_id = image.id
        self.post(
            f"/unzip/{root_id}",
            data={
                "file": (
                    make_zip(
                        {
                            "x/orig": "![k](/images/%%docpath%%/kuva.png)\n",
                            "y/kopio": (
                                "``` {plugin=imagex}\n"
                                f"objects:\n  - src: /images/{image_id}/kuva.png\n"
                                "```\n"
                            ),
                            "z/kolmas": f"![k](/images/{image_id}/kuva.png)\n",
                        }
                    ),
                    "t.zip",
                )
            },
        )
        return image_id, doc_ids

    def test_shared_upload_to_another_tim(self):
        """The file belongs to all documents that share it, and the references
        by id work, without files documents."""
        self.login_test1()
        source = self.get_personal_item_path("zip-shared-source")
        target = self.get_personal_item_path("zip-shared-target")
        root = self.create_folder(source)
        dest = self.create_folder(target)
        image_id, doc_ids = self.make_shared(root["id"], source)
        image_created = uploads(f"{source}/x/orig")[0].block.created
        with self.temp_config({"TIM_MACHINE_ID": 7}):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
        other_image = OTHER_BASE + 1
        ids = {image_id: other_image}
        for number, doc_id in enumerate(doc_ids.values(), 2):
            ids[doc_id] = OTHER_BASE + number
        files = as_other_machine(exported, ids)
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            result = self.post(
                f"/unzip/{dest['id']}", data={"file": (make_zip(files), "t.zip")}
            )
        self.assertEqual([], result["missing_files"])
        for path in ("x/orig", "y/kopio", "z/kolmas"):
            self.assertEqual(
                [other_image],
                [u.id for u in uploads(f"{target}/{path}")],
                path,
            )
        kolmas = DocEntry.find_by_path(f"{target}/z/kolmas")
        assert kolmas is not None
        self.assertIn(
            f"/images/{other_image}/kuva.png", kolmas.document.export_markdown()
        )
        # The file is not attached to files documents of its own.
        names = sorted(
            d.path[len(target) + 1 :]
            for d in run_sql(
                select(DocEntry).filter(DocEntry.name.startswith(target + "/"))
            ).scalars()
        )
        self.assertEqual(["x/orig", "y/kopio", "z/kolmas"], names)
        self.get(f"/files/{other_image}/kuva.png", expect_content=PNG)
        # The same file as in the other TIM, so created then.
        copied = db.session.get(Block, other_image)
        assert copied is not None
        self.assertEqual(image_created, copied.created)
        # A second transfer finds the file here already.
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            result = self.post(
                f"/unzip/{dest['id']}", data={"file": (make_zip(files), "t.zip")}
            )
        self.assertEqual([], result["attached_files"])
        self.assertEqual(1, len(uploads(f"{target}/z/kolmas")))

    def test_copy_shares_the_copy_of_the_file(self):
        """A copy in the same TIM has one new file that all its documents
        share, and their references are to it."""
        self.login_test1()
        source = self.get_personal_item_path("zip-shared-copy-source")
        target = self.get_personal_item_path("zip-shared-copy-target")
        root = self.create_folder(source)
        dest = self.create_folder(target)
        image_id, _doc_ids = self.make_shared(root["id"], source)
        with self.temp_config({"TIM_MACHINE_ID": 100}):
            exported = self.json_post(f"/zip/{root['id']}", {"exclude": ""})
            self.post(
                f"/unzip/{dest['id']}", data={"file": (BytesIO(exported), "t.zip")}
            )
        copy_ids = {
            path: [u.id for u in uploads(f"{target}/{path}")]
            for path in ("x/orig", "y/kopio", "z/kolmas")
        }
        new_image = copy_ids["x/orig"][0]
        self.assertNotEqual(image_id, new_image)
        self.assertEqual(
            {p: [new_image] for p in copy_ids},
            {p: [i for i in ids if i != image_id] for p, ids in copy_ids.items()},
        )
        kolmas = DocEntry.find_by_path(f"{target}/z/kolmas")
        assert kolmas is not None
        self.assertIn(
            f"/images/{new_image}/kuva.png", kolmas.document.export_markdown()
        )
