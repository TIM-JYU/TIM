"""Tests for a ZIP that would change who can edit the paragraphs of a document."""

import zipfile
from collections.abc import Iterator
from io import BytesIO
from typing import Any
from unittest.mock import patch

from timApp.auth.accesstype import AccessType
from timApp.document.docentry import DocEntry
from timApp.document.documentwriter import DocumentWriter
from timApp.document.randutils import random_id
from timApp.item.zip_push import RemoteTim
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db

SETTINGS_ERROR = (
    "Only users who can edit the paragraphs of others can change "
    "the settings of this document."
)
OPEN = "false"
LIST_ONESELF = "testuser3"


def settings_block(value: str) -> dict[str, Any]:
    """
    Write a settings block.

    :param value: The value of parAuthorOnlyEdit.
    :return: The block for DocumentWriter.
    """
    return {
        "id": random_id(),
        "md": f"```\nparAuthorOnlyEdit: {value}\n```",
        "attrs": {"settings": ""},
    }


class ZipSettingsRightsTest(TimRouteTest):
    """testuser1 owns the documents, testuser3 is an editor who imports a ZIP."""

    def limited_doc(self, writer: str, setting: bool | str = True) -> str:
        """
        Create a folder with a document whose preamble limits the editing.

        :param writer: The user who writes the only block of the document.
        :param setting: The value of parAuthorOnlyEdit.
        :return: The path of the folder. testuser3 is logged in.
        """
        self.login_test1()
        path = self.get_personal_item_path(f"zip-{random_id()}")
        d = self.try_create_doc(f"{path}/doc")
        p = self.create_preamble_for(d)
        assert p is not None
        p.document.set_settings({"parAuthorOnlyEdit": setting})
        folder = self.folder_at(path)
        for user in (self.test_user_2, self.test_user_3):
            user.grant_access(folder, AccessType.view)
            user.grant_access(p, AccessType.view)
            user.grant_access(d, AccessType.edit)
        db.session.commit()
        self.login(username=writer)
        self.new_par(d.document, "text")
        self.login_test3()
        return path

    def blocks(self, path: str) -> list[dict[str, Any]]:
        """
        Read the document from the disk.

        :param path: The path of the folder.
        :return: The blocks for DocumentWriter.
        """
        document = DocEntry.try_find_by_path(f"{path}/doc").document
        document.clear_mem_cache()
        return [
            {"id": p.get_id(), "md": p.get_markdown(), "attrs": dict(p.get_attrs())}
            for p in document.get_paragraphs()
        ]

    @staticmethod
    def make_zip(blocks: list[dict[str, Any]], name: str = "doc") -> bytes:
        """
        Write a ZIP by hand, as an attacker would do.

        :param blocks: The blocks of the document.
        :param name: The name of the document.
        :return: The ZIP, newer than the document in TIM.
        """
        result = BytesIO()
        with zipfile.ZipFile(result, "w") as archive:
            archive.writestr(
                zipfile.ZipInfo(name, (2100, 1, 1, 0, 0, 0)),
                DocumentWriter(blocks).get_text(),
            )
        return result.getvalue()

    def ways_to_import(self, path: str) -> Iterator[tuple[str, Any]]:
        """
        Give all the ways to bring a ZIP to a folder.

        :param path: The path of the folder.
        :return: The name of the way and a function that imports a ZIP.
        """
        folder_id = self.folder_at(path).id

        def unzip(archive: bytes, **extra: Any) -> dict:
            """
            Import in the browser.

            :param archive: The ZIP.
            :param extra: Other fields of the form.
            :return: The result.
            """
            data = {"file": (BytesIO(archive), "test.zip"), **extra}
            return self.post(f"/unzip/{folder_id}", data=data)

        def pull(archive: bytes, **extra: Any) -> dict:
            """
            Pull from another TIM.

            :param archive: The ZIP that the other TIM gives.
            :param extra: Other fields of the request.
            :return: The result.
            """

            def write(sink: Any, *_args: Any, **_kwargs: Any) -> None:
                """
                Give the ZIP instead of asking for one.

                :param sink: The file that gets the ZIP.
                :param _args: The other arguments of RemoteTim.pull.
                :param _kwargs: The keyword arguments of RemoteTim.pull.
                """
                sink.write(archive)

            with patch.object(RemoteTim, "pull", side_effect=write):
                return self.json_post(
                    f"/manage/zip-push/{folder_id}/pull",
                    {
                        "url": "https://example.com",
                        "folder": "some/folder",
                        "username": "remote",
                        "key": "key",
                        "pin": "secret",
                        **extra,
                    },
                )

        def push(archive: bytes) -> dict:
            """
            Receive what tim_sync or another TIM pushes with an API key.

            :param archive: The ZIP.
            :return: The result.
            """
            created = self.json_post(
                "/settings/personalApiKeys",
                {"name": random_id(), "pin": "test", "target": path},
            )
            return self.post(
                "/api/zip-transfer/push",
                data={
                    "username": "testuser3",
                    "key": created["key"],
                    "pin": "test",
                    "folder": path,
                    "file": (BytesIO(archive), "test.zip"),
                },
            )

        yield "unzip", unzip
        yield "forced unzip", lambda archive: unzip(archive, force="true")
        yield "pull", pull
        yield "forced pull", lambda archive: pull(archive, force=True)
        yield "push", push

    def check_skipped(self, result: dict, reason: str) -> None:
        """
        Check that the document was left out.

        :param result: The result of the import.
        :param reason: The beginning of the reason.
        """
        self.assertEqual([], result["updated_documents"])
        (skipped,) = [s for s in result["skipped"] if s["path"] == "doc"]
        self.assertTrue(skipped["reason"].startswith(reason), skipped["reason"])

    def test_zip_cannot_open_editing(self) -> None:
        """Settings in a ZIP do not remove the limit, whatever way it is imported."""
        path = self.limited_doc("testuser3")
        before = self.blocks(path)
        for way, send in self.ways_to_import(path):
            for value in (OPEN, LIST_ONESELF):
                for blocks in (
                    [settings_block(value), *before],
                    [*before, settings_block(value)],
                ):
                    with self.subTest(way=way, value=value):
                        self.check_skipped(send(self.make_zip(blocks)), SETTINGS_ERROR)
                        self.assertEqual(before, self.blocks(path))

    def test_zip_cannot_change_blocks_of_others(self) -> None:
        """The paragraphs of others are safe, though the ZIP has its own settings."""
        path = self.limited_doc("testuser2")
        before = self.blocks(path)
        blocks = [settings_block(OPEN), {**before[0], "md": "changed"}]
        for way, send in self.ways_to_import(path):
            with self.subTest(way=way):
                self.check_skipped(
                    send(self.make_zip(blocks)),
                    "Only the author can edit this paragraph",
                )
                self.assertEqual(before, self.blocks(path))

    def test_zip_changes_own_blocks(self) -> None:
        """A ZIP without new settings is imported as before.

        Each way has its own document: a block that was changed here already
        would be a conflict, as the ZIP does not tell its common version.
        """
        for index in range(
            len(list(self.ways_to_import(self.limited_doc("testuser3"))))
        ):
            path = self.limited_doc("testuser3")
            way, send = list(self.ways_to_import(path))[index]
            with self.subTest(way=way):
                blocks = [{**self.blocks(path)[0], "md": "changed"}]
                result = send(self.make_zip(blocks))
                self.assertEqual(["doc"], result["updated_documents"])
                self.assertEqual(blocks, self.blocks(path))

    def test_listed_user_can_import_settings(self) -> None:
        """Those whom the setting lists in TIM can import settings."""
        path = self.limited_doc("testuser2", "manage, testuser3")
        blocks = [settings_block(OPEN), *self.blocks(path)]
        result = self.post(
            f"/unzip/{self.folder_at(path).id}",
            data={"file": (BytesIO(self.make_zip(blocks)), "test.zip")},
        )
        self.assertEqual(["doc"], result["updated_documents"])
        self.assertEqual(2, len(self.blocks(path)))

    def test_own_new_document_can_have_settings(self) -> None:
        """The importer owns a new document, so its settings are free."""
        self.login_test3()
        path = self.get_personal_item_path(f"zip-{random_id()}")
        self.create_folder(path)
        blocks = [settings_block("manage, testuser2")]
        result = self.post(
            f"/unzip/{self.folder_at(path).id}",
            data={"file": (BytesIO(self.make_zip(blocks)), "test.zip")},
        )
        self.assertEqual(["doc"], result["created_documents"])
        self.assertEqual(blocks, self.blocks(path))
