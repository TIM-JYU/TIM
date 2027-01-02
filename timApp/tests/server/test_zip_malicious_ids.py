"""Malicious ZIPs: the ids of a ZIP are only claims and give no rights.

Test user 1 is the victim, test user 2 the attacker, who writes the ZIPs. The
tests tell what must not happen, whatever the import answers.
"""

import json
from io import BytesIO
from typing import Any

from timApp.auth.accesstype import AccessType
from timApp.document.docentry import DocEntry
from timApp.folder.folder import Folder
from timApp.item.block import Block
from timApp.item.zip_attachments import FILES_MANIFEST_NAME
from timApp.item.zip_export import ZIP_METADATA_NAME
from timApp.item.zip_import import get_tim_origin
from timApp.tests.server.test_zip_attachments import PNG, make_zip
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.upload.uploadedfile import UploadedFile
from timApp.util.utils import get_current_time

THIS_MACHINE = 100
"""The machine id of this TIM in the tests."""

OTHER_MACHINE = 7
"""The machine that the ZIPs claim to come from."""

FOREIGN_ID = 7 * 10**11 + 50_000
"""The first id of the other machine that these tests use."""

SECRET = "victimsecrettext"
"""Text that only the victim may see."""


def malicious_zip(
    files: dict[str, bytes | str],
    items: list[dict[str, Any]],
    attachments: list[dict[str, Any]] | None = None,
    machine: int = OTHER_MACHINE,
    folder: str = "elsewhere",
) -> BytesIO:
    """Make a ZIP whose metadata claims what the attacker wants.

    :param files: The content of each file by path.
    :param items: The metadata items of the documents and folders.
    :param attachments: The files that the metadata lists with ids.
    :param machine: The machine that the ZIP claims to come from.
    :param folder: The folder that the ZIP claims to come from.
    :return: The ZIP.
    """
    metadata = {
        "version": 1,
        "source": {
            "url": "https://other.example",
            "folder": folder,
            "user": "someone",
            "machine_id": machine,
        },
        "items": [{"path": "", "type": "folder", "title": "root"}, *items],
        "attachments": attachments or [],
    }
    return make_zip({**files, ZIP_METADATA_NAME: json.dumps(metadata)})


def document_item(path: str, doc_id: Any, **more: Any) -> dict[str, Any]:
    """Make the metadata item of a document.

    :param path: Path of the document in the ZIP.
    :param doc_id: The id that it claims.
    :param more: Other fields of the item.
    :return: The item.
    """
    return {"path": path, "type": "document", "title": path, "doc_id": doc_id, **more}


class MaliciousZipTest(TimRouteTest):
    """What an attacker tries with the ids of a ZIP."""

    def try_import(self, folder_id: int, zip_file: BytesIO, **fields: str) -> Any:
        """Import a ZIP; it may be refused.

        :param folder_id: The folder to import into.
        :param zip_file: The ZIP.
        :param fields: Other fields of the form, such as adopt.
        :return: The answer of the import.
        """
        with self.temp_config({"TIM_MACHINE_ID": THIS_MACHINE}):
            response = self.post(
                f"/unzip/{folder_id}",
                data={"file": (zip_file, "t.zip"), **fields},
                expect_status=None,
                as_response=True,
            )
        db.session.expire_all()
        self.assertIn(response.status_code, (200, 400, 403), response.text)
        return response.get_json()

    def victim_document(self, name: str, text: str = SECRET) -> tuple[int, str]:
        """Make a document that only the victim may see.

        :param name: Name of the document in the folder of the victim.
        :param text: The text.
        :return: The id and the path.
        """
        self.login_test1()
        doc = self.try_create_doc(self.get_personal_item_path(name), initial_par=text)
        return doc.id, doc.path

    def victim_file(self, name: str) -> tuple[int, int, str]:
        """Make a private document of the victim with an image.

        :param name: Name of the document.
        :return: The id of the image, the id of the document and the URL path of
            the image.
        """
        doc_id, path = self.victim_document(name)
        doc = DocEntry.find_by_path(path)
        assert doc is not None
        answer = self.upload_file(doc, PNG, "secret.png")
        url = answer.get("image") or answer["file"]
        db.session.expire_all()
        file_id = int(url.split("/")[0])
        return file_id, doc_id, f"/images/{url}"

    def attacker_folder(self, name: str) -> tuple[int, str]:
        """Log the attacker in and make a folder.

        :param name: Name of the folder.
        :return: The id and the path of the folder.
        """
        self.login_test2()
        path = self.get_personal_item_path(name)
        return self.create_folder(path)["id"], path

    def check_untouched(self, doc_id: int, path: str) -> None:
        """Check that the document of the victim is as it was, and that the
        attacker does not see it.

        :param doc_id: The id of the document.
        :param path: Its path.
        """
        db.session.expire_all()
        doc = DocEntry.find_by_id(doc_id)
        assert doc is not None
        self.assertEqual(path, doc.path)
        texts = [p.get_markdown().strip() for p in doc.document.get_paragraphs()]
        self.assertEqual([SECRET], texts)
        self.assertIsNone(self.test_user_2.has_view_access(doc))
        self.assertIsNotNone(self.test_user_1.has_ownership(doc))

    # Documents and folders

    def test_id_of_a_document_of_another_user(self) -> None:
        """The id of the document of another user gives nothing: not as a new
        document, nor at the path of an own one, with any option."""
        doc_id, path = self.victim_document("mal-doc")
        folder_id, folder_path = self.attacker_folder("mal-doc")
        self.try_create_doc(f"{folder_path}/own", initial_par="own")
        for machine, folder in (
            (OTHER_MACHINE, "elsewhere"),
            (THIS_MACHINE, folder_path),
            (THIS_MACHINE, path.rpartition("/")[0]),
        ):
            for fields in ({}, {"adopt": "true"}, {"force": "true"}, {"copy": "true"}):
                for name in ("new", "own", "own/en"):
                    with self.subTest(machine=machine, fields=fields, name=name):
                        item = document_item(
                            name,
                            doc_id,
                            origin=get_tim_origin(),
                            version=[1, 0],
                            exported_at=get_current_time().isoformat(),
                        )
                        if name == "own/en":
                            item["lang"] = "en"
                        result = self.try_import(
                            folder_id,
                            malicious_zip(
                                {name: "attack\n"}, [item], None, machine, folder
                            ),
                            **fields,
                        )
                        self.assertNotIn(SECRET, str(result))
                        self.check_untouched(doc_id, path)

    def test_document_missing_from_the_zip_is_not_deleted(self) -> None:
        """Listing the document of another user as deleted does not delete it."""
        doc_id, path = self.victim_document("mal-deleted")
        folder_id, folder_path = self.attacker_folder("mal-deleted")
        for fields in ({}, {"force": "true"}, {"sync_deletions": "true"}):
            with self.subTest(fields=fields):
                item = document_item(
                    "gone", doc_id, origin=get_tim_origin(), version=[1, 0]
                )
                self.try_import(
                    folder_id,
                    malicious_zip({}, [item], None, THIS_MACHINE, folder_path),
                    **fields,
                )
                self.check_untouched(doc_id, path)

    def test_adoption_needs_manage_access(self) -> None:
        """Edit access is not enough to give a document another id."""
        self.login_test1()
        path = self.get_personal_item_path("mal-adopt")
        folder_id = self.create_folder(path)["id"]
        doc_id = self.try_create_doc(f"{path}/a", initial_par="here").id
        for item in (Folder.find_by_path(path), DocEntry.find_by_id(doc_id)):
            assert item is not None
            self.test_user_2.grant_access(item, AccessType.edit)
        db.session.commit()
        self.login_test2()
        result = self.try_import(
            folder_id,
            malicious_zip({"a": "A\n"}, [document_item("a", FOREIGN_ID + 1)]),
            adopt="true",
        )
        self.assertIn("do not have the right to manage", result["error"])
        doc = DocEntry.find_by_path(f"{path}/a")
        assert doc is not None
        self.assertEqual(doc_id, doc.id)

    def test_id_of_a_folder_of_another_user(self) -> None:
        """A new folder does not take the id of an existing one."""
        self.login_test1()
        path = self.get_personal_item_path("mal-folder")
        victim_id = self.create_folder(path)["id"]
        folder_id, folder_path = self.attacker_folder("mal-folder")
        item = {"path": "sub", "type": "folder", "title": "s", "folder_id": victim_id}
        self.try_import(folder_id, malicious_zip({"sub/a": "A\n"}, [item]))
        sub = Folder.find_by_path(f"{folder_path}/sub")
        assert sub is not None
        self.assertNotEqual(victim_id, sub.id)
        victim = Folder.find_by_path(path)
        assert victim is not None
        self.assertEqual(victim_id, victim.id)
        self.assertIsNone(self.test_user_2.has_view_access(victim))

    def test_ids_that_are_not_ids(self) -> None:
        """Values that no machine gives are not used as ids and break nothing."""
        folder_id, folder_path = self.attacker_folder("mal-values")
        values = (0, -1, True, 1.5, "7", [7], {"a": 7}, 2**63, 10**40)
        for i, value in enumerate(values):
            with self.subTest(value=value):
                self.try_import(
                    folder_id,
                    malicious_zip(
                        {f"d{i}": "text\n", f"f{i}/a": "text\n"},
                        [
                            document_item(f"d{i}", value),
                            {
                                "path": f"f{i}",
                                "type": "folder",
                                "title": "f",
                                "folder_id": value,
                            },
                        ],
                        [{"path": "k.png", "id": value, "documents": [f"d{i}"]}],
                    ),
                )
                doc = DocEntry.find_by_path(f"{folder_path}/d{i}")
                if doc is not None:
                    self.assertGreater(doc.id, 0)
                    self.assertNotEqual(value, doc.id)

    # Files

    def check_file_is_private(self, file_id: int, doc_id: int, url: str) -> None:
        """Check that the image of the victim belongs only to the victim.

        :param file_id: The id of the image.
        :param doc_id: The document of the victim.
        :param url: The URL path of the image.
        """
        db.session.expire_all()
        block = db.session.get(Block, file_id)
        assert block is not None
        self.assertEqual([doc_id], [parent.id for parent in block.parents])
        self.login_test2()
        self.get(url, expect_status=403)

    def test_id_of_a_file_without_its_content(self) -> None:
        """The id of a file of another user, with other content or with only its
        SHA-1, does not attach the file."""
        file_id, doc_id, url = self.victim_file("mal-file-id")
        upload = UploadedFile.find_by_id(file_id)
        assert upload is not None
        sha1 = upload.sha1_digest
        folder_id, folder_path = self.attacker_folder("mal-file-id")
        for machine in (OTHER_MACHINE, THIS_MACHINE):
            for name in ("secret.png", f"{file_id}_secret.png"):
                for manifest in (False, True):
                    with self.subTest(machine=machine, name=name, manifest=manifest):
                        files: dict[str, bytes | str] = {
                            "a": f"![](/images/{file_id}/secret.png)\n"
                        }
                        if manifest:
                            listed = {"path": name, "sha1": sha1, "id": file_id}
                            files[FILES_MANIFEST_NAME] = json.dumps([listed])
                        else:
                            files[name] = PNG + b"other"
                        self.try_import(
                            folder_id,
                            malicious_zip(
                                files,
                                [],
                                [{"path": name, "id": file_id, "documents": ["a"]}],
                                machine,
                                folder_path,
                            ),
                        )
                        self.assertIsNotNone(DocEntry.find_by_path(f"{folder_path}/a"))
                        self.check_file_is_private(file_id, doc_id, url)

    def test_id_of_a_file_with_its_content(self) -> None:
        """Knowing the content of a file gives no right to the file of another
        user: the attacker gets an own copy or nothing."""
        for machine in (OTHER_MACHINE, THIS_MACHINE):
            with self.subTest(machine=machine):
                name = f"mal-file-content-{machine}"
                file_id, doc_id, url = self.victim_file(name)
                folder_id, folder_path = self.attacker_folder(name)
                self.try_import(
                    folder_id,
                    malicious_zip(
                        {"a": "![](/images/k/secret.png)\n", "secret.png": PNG},
                        [],
                        [{"path": "secret.png", "id": file_id, "documents": ["a"]}],
                        machine,
                        folder_path,
                    ),
                )
                self.assertIsNotNone(DocEntry.find_by_path(f"{folder_path}/a"))
                self.check_file_is_private(file_id, doc_id, url)

    def test_link_to_a_file_of_another_user(self) -> None:
        """A link by the id of a file that the user may not see is changed to their
        own copy, and importing the same again does not make another copy."""
        file_id, doc_id, url = self.victim_file("mal-file-link")
        folder_id, folder_path = self.attacker_folder("mal-file-link")
        item = document_item("a", FOREIGN_ID + 400)
        file = {"path": "secret.png", "id": file_id, "documents": ["a"]}
        copies = []
        for _ in range(2):
            self.try_import(
                folder_id,
                malicious_zip(
                    {"a": f"![](/images/{file_id}/secret.png)\n", "secret.png": PNG},
                    [item],
                    [file],
                ),
            )
            self.check_file_is_private(file_id, doc_id, url)
            self.login_test2()
            doc = DocEntry.find_by_path(f"{folder_path}/a")
            assert doc is not None
            [copy] = doc.block.children
            copies.append(copy.id)
            self.assertIn(
                f"/images/{copy.id}/secret.png", doc.document.export_markdown()
            )
        self.assertNotEqual(file_id, copies[0])
        self.assertEqual(copies[0], copies[1])

    def test_id_of_a_file_that_the_user_may_see(self) -> None:
        """A file that the user sees by its document is shared, not copied."""
        file_id, doc_id, _url = self.victim_file("mal-file-seen")
        doc = DocEntry.find_by_id(doc_id)
        assert doc is not None
        self.test_user_2.grant_access(doc, AccessType.view)
        db.session.commit()
        folder_id, folder_path = self.attacker_folder("mal-file-seen")
        self.try_import(
            folder_id,
            malicious_zip(
                {"a": "![](/images/k/secret.png)\n", "secret.png": PNG},
                [],
                [{"path": "secret.png", "id": file_id, "documents": ["a"]}],
            ),
        )
        own = DocEntry.find_by_path(f"{folder_path}/a")
        assert own is not None
        self.assertEqual([file_id], [child.id for child in own.block.children])

    # Times
    def test_creation_time_is_not_in_the_future(self) -> None:
        """A document of a ZIP is not created later than now."""
        folder_id, folder_path = self.attacker_folder("mal-time")
        item = document_item("a", FOREIGN_ID + 300, created="2999-01-01T00:00:00+00:00")
        self.try_import(folder_id, malicious_zip({"a": "text\n"}, [item]))
        doc = DocEntry.find_by_path(f"{folder_path}/a")
        assert doc is not None and doc.block.created is not None
        self.assertLessEqual(doc.block.created, get_current_time())
