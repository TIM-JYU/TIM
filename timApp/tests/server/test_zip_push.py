from datetime import timedelta
import json
import re
from typing import Any
from io import BytesIO
import threading
import uuid
import zipfile
from unittest.mock import patch
from urllib.parse import urlencode

from werkzeug.serving import make_server
from timApp.auth.api_key import PersonalApiKey
from timApp.document.conflict_notes import strip_conflict_notes
from timApp.auth.accesstype import AccessType
from timApp.document.docentry import DocEntry
from timApp.folder.folder import Folder
from timApp.item.zip_import import MISSING_PAR_ATTR, ImportOptions, import_zip_result
from timApp.item.zip_push import only_new_documents, skipped_items
from timApp.item.zip_sync_state import find_sync_state
from timApp.item.zip_export import transfer_storage
from timApp.item.zip_push_network import (
    RemoteFiles,
    RemoteTim,
    valid_import_result,
)
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.tim_app import app
from timApp.upload.uploadedfile import UploadedFile
from timApp.user.usergroup import UserGroup
from timApp.user.userutils import grant_access
from timApp.util.flask.requesthelper import RouteException
from timApp.util.utils import get_current_time

HTTP_PUSH_CONFIG = {
    "ZIP_PUSH_ALLOW_HTTP": True,
    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
}
"""The settings with which a TIM may push to itself in a test."""

REMOTE_WITH_DOCUMENTS = RemoteFiles(set(), None, None, None, None, documents=1)
"""The answer of a remote TIM whose folder is not empty."""


class ZipPushTest(TimRouteTest):
    def test_skipped_items_are_documents_and_folders(self):
        """Skipped files are not saved with the sync state."""
        self.assertEqual(set(), skipped_items({}))
        self.assertEqual(set(), skipped_items({"skipped": []}))
        file = {"path": "kuva.png", "reason": "r", "kind": "file"}
        self.assertEqual(set(), skipped_items({"skipped": [file]}))
        document = {"path": "a", "reason": "r"}
        self.assertEqual({"a"}, skipped_items({"skipped": [file, document]}))

    def test_sync_script_is_sent_only_to_older_versions(self):
        from timApp.item import tim_sync

        current = tim_sync.SCRIPT_VERSION
        older = self.post("/api/zip-transfer/script", data={"version": current - 1})
        self.assertEqual(current, older["version"])
        self.assertIn("SCRIPT_VERSION = ", older["script"])
        same = self.post("/api/zip-transfer/script", data={"version": current})
        self.assertEqual({"version": current, "script": None}, same)

    def test_local_http_push_end_to_end(self):
        self.login_test1()
        source = self.get_personal_item_path("http-source")
        dest = self.get_personal_item_path("http-destination")
        self.try_create_doc(f"{source}/doc", initial_par="End to end")
        # The folder is not empty, so the push saves no common version and a
        # block deleted here is only marked there.
        self.try_create_doc(f"{dest}/remote", initial_par="Return trip")
        folder = self.folder_at(source)
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "local",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        key = created["key"]
        server = make_server("127.0.0.1", 0, app, threaded=True)
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                response = self.json_post(
                    f"/manage/zip-push/{folder.id}",
                    {
                        "url": f"http://127.0.0.1:{server.server_port}",
                        "folder": dest,
                        "username": "testuser1",
                        "key": key,
                        "pin": "test",
                    },
                )
                source_doc = DocEntry.try_find_by_path(f"{source}/doc")
                removed_id = source_doc.document.get_paragraphs()[0].id
                source_doc.document.delete_paragraph(removed_id)
                source_doc.block.modified = get_current_time() + timedelta(seconds=2)
                db.session.commit()
                saved = db.session.get(PersonalApiKey, created["id"])
                db.session.refresh(saved)
                saved.last_auth_attempt = get_current_time() - timedelta(seconds=6)
                db.session.commit()
                pushed_again = self.json_post(
                    f"/manage/zip-push/{folder.id}",
                    {
                        "url": f"http://127.0.0.1:{server.server_port}",
                        "folder": dest,
                        "username": "testuser1",
                        "key": key,
                        "pin": "test",
                    },
                )
                self.assertEqual(pushed_again["marked"], ["doc"])
                saved = db.session.get(PersonalApiKey, created["id"])
                db.session.refresh(saved)
                saved.last_auth_attempt = get_current_time() - timedelta(seconds=6)
                db.session.commit()
                pulled = self.json_post(
                    f"/manage/zip-push/{folder.id}/pull",
                    {
                        "url": f"http://127.0.0.1:{server.server_port}",
                        "folder": dest,
                        "username": "testuser1",
                        "key": key,
                        "pin": "test",
                    },
                )
            self.assertEqual(response["created_documents"], ["doc"])
            self.assertEqual(pulled["created_documents"], ["remote"])
            self.assertEqual(pulled["marked"], ["doc"])
            source_doc = DocEntry.try_find_by_path(f"{source}/doc")
            self.assertTrue(
                any(
                    p.get_attr(MISSING_PAR_ATTR) == removed_id
                    for p in source_doc.document.get_paragraphs()
                )
            )
            self.assertIn(
                "Return trip",
                DocEntry.try_find_by_path(
                    f"{source}/remote"
                ).document.export_markdown(),
            )
            self.assertIn(
                "End to end",
                DocEntry.try_find_by_path(f"{dest}/doc").document.export_markdown(),
            )
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_receive_uses_key_owner_not_browser_session(self):
        self.login_test1()
        source = self.get_personal_item_path("push-source")
        dest = self.get_personal_item_path("push-dest")
        self.try_create_doc(f"{source}/doc", initial_par="Push test")
        self.create_folder(dest)
        source_folder = self.folder_at(source)
        archive = self.json_post(f"/zip/{source_folder.id}", {"exclude": ""})
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "push",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        key = created["key"]
        key_id = created["id"]

        def unlock():
            saved = db.session.get(PersonalApiKey, key_id)
            db.session.refresh(saved)
            saved.last_auth_attempt = get_current_time() - timedelta(seconds=6)
            db.session.commit()

        def push(username, candidate, pin, target, status=200):
            return self.post(
                "/api/zip-transfer/push",
                data={
                    "username": username,
                    "key": candidate,
                    "pin": pin,
                    "folder": target,
                    "file": (BytesIO(archive), "test.zip"),
                },
                expect_status=status,
            )

        self.login_test2()
        other_dest = self.get_personal_item_path("other")
        self.create_folder(other_dest)
        push("testuser1", key, "wrong", dest, 403)
        push("testuser1", key, "test", dest, 403)
        self.assertIsNone(DocEntry.find_by_path(f"{dest}/doc"))
        unlock()
        result = push("testuser1", key, "test", dest)
        self.assertEqual(result["created_documents"], ["doc"])
        self.assertIn(
            "Push test",
            DocEntry.try_find_by_path(f"{dest}/doc").document.export_markdown(),
        )
        self.assertEqual(self.get("/settings/info")["user"]["name"], "testuser2")
        unlock()
        push("testuser1", key, "test", f"{dest}/does-not-exist", 404)
        unlock()
        push("testuser1", key, "test", "does-not-exist", 403)
        unlock()
        push("testuser1", key, "test", other_dest, 403)

    def test_source_requires_manage_and_forwards_zip(self):
        self.login_test1()
        source = self.get_personal_item_path("push-origin")
        self.try_create_doc(f"{source}/doc", initial_par="contents")
        folder = self.folder_at(source)
        data = {
            "url": "https://example.com",
            "folder": "some/destination",
            "username": "remote",
            "key": "key",
            "pin": "secret",
        }
        starts: list[bytes] = []

        def push(archive, **_kwargs):
            """Note the start of the pushed ZIP instead of sending it.

            :param archive: The ZIP file.
            :param _kwargs: The other arguments of RemoteTim.push.
            :return: A result of an import.
            """
            starts.append(archive.read(2))
            return {"created_documents": ["doc"]}

        with (
            patch.object(RemoteTim, "ask_files", return_value=REMOTE_WITH_DOCUMENTS),
            patch.object(RemoteTim, "push", side_effect=push) as send,
        ):
            response = self.json_post(f"/manage/zip-push/{folder.id}", data)
            self.assertEqual(response["created_documents"], ["doc"])
            self.assertEqual([b"PK"], starts)
            self.login_test2()
            self.json_post(f"/manage/zip-push/{folder.id}", data, expect_status=403)
            self.assertEqual(send.call_count, 1)

    def test_api_without_browser_login_or_csrf_token(self):
        self.login_test1()
        source = self.get_personal_item_path("api-source")
        dest = self.get_personal_item_path("api-destination")
        self.try_create_doc(f"{source}/doc", initial_par="API test")
        self.create_folder(dest)
        folder = self.folder_at(source)
        archive = self.json_post(f"/zip/{folder.id}", {"exclude": ""})
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "api",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]
        client = app.test_client()

        def push(username):
            return client.post(
                "/api/zip-transfer/push",
                data={
                    "username": username,
                    "key": key,
                    "pin": "test",
                    "folder": dest,
                    "file": (BytesIO(archive), "test.zip"),
                },
            )

        with self.temp_config({"WTF_CSRF_ENABLED": True}):
            self.assertEqual(push("not-a-user").status_code, 403)
            self.assertIsNone(DocEntry.find_by_path(f"{dest}/doc"))
            response = push("testuser1")
            self.assertEqual(response.status_code, 200)
            self.assertEqual(response.get_json()["created_documents"], ["doc"])
            with client.session_transaction() as browser_session:
                self.assertFalse(browser_session.get("user_id"))

    def test_pull_requires_remote_access_and_valid_credentials(self):
        self.login_test1()
        source = self.get_personal_item_path("pull-source")
        self.try_create_doc(f"{source}/doc", initial_par="Private")
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "pull",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        self.login_test2()
        other = self.get_personal_item_path("other-pull")
        self.create_folder(other)
        client = app.test_client()

        def unlock():
            saved = db.session.get(PersonalApiKey, created["id"])
            db.session.refresh(saved)
            saved.last_auth_attempt = get_current_time() - timedelta(seconds=6)
            db.session.commit()

        def pull(path, pin="test"):
            return client.post(
                "/api/zip-transfer/pull",
                data={
                    "username": "testuser1",
                    "key": created["key"],
                    "pin": pin,
                    "folder": path,
                },
            )

        with self.temp_config({"WTF_CSRF_ENABLED": True}):
            self.assertEqual(pull(source, "wrong").status_code, 403)
            self.assertEqual(pull(source).status_code, 403)
            unlock()
            self.assertEqual(pull(other).status_code, 403)
            unlock()
            self.assertEqual(pull(f"{source}/missing").status_code, 404)
            unlock()
            self.assertEqual(pull("missing/folder").status_code, 403)
            unlock()
            result = pull(source)
            self.assertEqual(result.status_code, 200)
            self.assertEqual(result.mimetype, "application/zip")
            self.assertEqual(b"PK", result.get_data()[:2])
            with client.session_transaction() as browser_session:
                self.assertFalse(browser_session.get("user_id"))

    def reader_setup(self, name: str) -> tuple[str, int]:
        """Make a folder of user 1 that user 2 can partly copy, and log in user 2.

        User 2 can view the folder and copy the document open, but only view
        the document closed, and cannot see the folder hidden.

        :param name: Name of the folder.
        :return: Path and ID of the folder.
        """
        self.login_test1()
        path = self.get_personal_item_path(name)
        copied = self.try_create_doc(f"{path}/open", initial_par="Copy me")
        closed = self.try_create_doc(f"{path}/closed", initial_par="Only view me")
        hidden = self.try_create_doc(f"{path}/hidden/doc", initial_par="Hidden")
        shared = self.try_create_doc(f"{path}/hidden/shared", initial_par="Shared")
        shared.add_alias(f"{path}/visible", is_public=True)
        folder = self.folder_at(path)
        self.test_user_2.grant_access(folder, AccessType.view)
        self.test_user_2.grant_access(copied, AccessType.copy)
        self.test_user_2.grant_access(closed, AccessType.view)
        self.test_user_2.grant_access(hidden, AccessType.copy)
        self.test_user_2.grant_access(shared, AccessType.copy)
        db.session.commit()
        folder_id = folder.id
        self.login_test2()
        return path, folder_id

    def check_reader_zip(self, archive: bytes) -> None:
        """Check that a ZIP of reader_setup has only what user 2 may copy.

        :param archive: The ZIP.
        """
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            self.assertEqual(
                {".tim-metadata.json", "open", "visible"}, set(zf.namelist())
            )
            text = zf.read(".tim-metadata.json").decode("utf-8")
        metadata = json.loads(text)
        self.assertIs(True, metadata["incomplete"])
        for secret in ("closed", "hidden"):
            self.assertNotIn(secret, text)
        for item in metadata["items"]:
            self.assertIsNone(item["rights"])

    def test_reader_gets_a_zip_of_what_can_be_copied(self):
        """View access to a folder and copy access to a document are enough."""
        _, folder_id = self.reader_setup("reader-zip")
        self.check_reader_zip(self.json_post(f"/zip/{folder_id}", {"exclude": ""}))
        preview = self.json_post(f"/zip/{folder_id}/preview", {"exclude": ""})
        self.assertEqual(
            ["zip: open", "zip: visible"], sorted(p["to"] for p in preview["preview"])
        )
        for route in (f"/zip/{folder_id}", f"/zip/{folder_id}/preview"):
            with self.subTest(route=route):
                self.login_test3()
                self.json_post(route, {"exclude": ""}, expect_status=403)
                self.logout()
                self.json_post(route, {"exclude": ""}, expect_status=403)
        self.login_test1()
        archive = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            self.assertNotIn("incomplete", json.loads(zf.read(".tim-metadata.json")))

    def test_anonymous_gets_no_zip(self):
        """A ZIP needs a login also of a folder that everyone can see."""
        _, folder_id = self.reader_setup("anonymous-zip")
        folder = Folder.get_by_id(folder_id)
        assert folder is not None
        grant_access(UserGroup.get_anonymous_group(), folder, AccessType.view)
        db.session.commit()
        self.logout()
        self.json_post(f"/zip/{folder_id}", {"exclude": ""}, expect_status=403)

    def test_reader_pulls_with_a_key_but_does_not_sync(self):
        """A key can be made for a visible folder; it pulls but does not sync."""
        path, _ = self.reader_setup("reader-pull")
        created = self.json_post(
            "/settings/personalApiKeys",
            {"name": "reader", "pin": "test", "target": path},
        )
        self.assertEqual(path, created["target"])
        fields = {
            "username": "testuser2",
            "key": created["key"],
            "pin": "test",
            "folder": path,
        }
        client = app.test_client()
        pulled = client.post("/api/zip-transfer/pull", data=fields)
        self.assertEqual(200, pulled.status_code)
        self.check_reader_zip(pulled.get_data())
        synced = client.post(
            "/api/zip-transfer/sync",
            data={**fields, "file": (BytesIO(pulled.get_data()), "transfer.zip")},
        )
        self.assertEqual(403, synced.status_code)
        self.assertIn("tim_sync --pull", synced.get_data(as_text=True))
        # A push does not change what the reader may not edit.
        with zipfile.ZipFile(BytesIO(pulled.get_data())) as zf:
            changed = BytesIO()
            with zipfile.ZipFile(changed, "w") as out:
                out.writestr(".tim-metadata.json", zf.read(".tim-metadata.json"))
                out.writestr("open", "changed")
        changed.seek(0)
        pushed = client.post(
            "/api/zip-transfer/push",
            data={**fields, "file": (changed, "transfer.zip")},
        ).get_json()
        self.assertEqual([], pushed["updated_documents"])
        self.assertEqual(["open"], [s["path"] for s in pushed["skipped"]])

    def test_incomplete_zip_does_not_delete(self):
        """What the exporter may not copy is not taken for deleted."""
        _, folder_id = self.reader_setup("reader-incomplete")
        archive = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        dest = self.get_personal_item_path("reader-destination")
        self.try_create_doc(f"{dest}/closed", initial_par="My own copy")
        dest_id = self.folder_at(dest).id
        base_time = get_current_time() + timedelta(seconds=1)
        for options in (ImportOptions(force=True), ImportOptions(base_time=base_time)):
            with self.subTest(options=options):
                result = import_zip_result(dest_id, BytesIO(archive), options)
                self.assertEqual([], result["deleted"])
                self.assertEqual(
                    [("closed", "braked")],
                    [(s["path"], s["kind"]) for s in result["skipped"]],
                )
                self.assertEqual(set(), skipped_items(result))
                self.assertIsNotNone(DocEntry.find_by_path(f"{dest}/closed"))

    def test_own_incomplete_zip_deletes(self):
        """A ZIP that comes back to its folder from its own user deletes as before."""
        path, folder_id = self.reader_setup("reader-own")
        self.login_test1()
        folder = self.folder_at(path)
        mine = self.try_create_doc(f"{path}/mine", initial_par="Mine")
        self.test_user_2.grant_access(folder, AccessType.manage)
        self.test_user_2.grant_access(mine, AccessType.owner)
        db.session.commit()
        self.login_test2()
        archive = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        changed = BytesIO()
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            self.assertIs(True, json.loads(zf.read(".tim-metadata.json"))["incomplete"])
            with zipfile.ZipFile(changed, "w") as out:
                for name in zf.namelist():
                    if name != "mine":
                        out.writestr(name, zf.read(name))
        changed.seek(0)
        result = import_zip_result(folder_id, changed, ImportOptions(force=True))
        self.assertEqual(["mine"], result["deleted"])
        self.assertIsNotNone(DocEntry.find_by_path(f"{path}/closed"))

    def test_manager_does_not_delete_what_others_have(self):
        """A ZIP that a manager brings back deletes nothing that it could not have.

        Not even with force: the documents of others stay, also those in the
        manager's own folder, and so do the manager's own documents in a
        folder that the manager cannot see.
        """
        path, folder_id = self.reader_setup("manager-back")
        self.login_test1()
        unseen = self.try_create_doc(f"{path}/hidden/mine", initial_par="Mine")
        secret = self.try_create_doc(f"{path}/own/secret", initial_par="Not yours")
        self.try_create_doc(f"{path}/later/doc", initial_par="Not yours")
        self.test_user_2.grant_access(self.folder_at(path), AccessType.manage)
        self.test_user_2.grant_access(self.folder_at(f"{path}/own"), AccessType.owner)
        self.test_user_2.grant_access(unseen, AccessType.owner)
        db.session.commit()
        names = ("open", "closed", "hidden/doc", "hidden/mine", "own/secret")
        self.login_test2()
        archive = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        only_metadata = BytesIO()
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            self.assertEqual(
                {".tim-metadata.json", "open", "visible", "own/"}, set(zf.namelist())
            )
            with zipfile.ZipFile(only_metadata, "w") as out:
                out.writestr(".tim-metadata.json", zf.read(".tim-metadata.json"))
        for data in (archive, only_metadata.getvalue()):
            for options in (
                ImportOptions(),
                ImportOptions(sync_deletions=True),
                ImportOptions(force=True),
            ):
                with self.subTest(size=len(data), options=options):
                    result = import_zip_result(folder_id, BytesIO(data), options)
                    self.assertEqual([], result["deleted"])
                    # What the user cannot see is not told either.
                    self.assertNotIn("hidden", json.dumps(result))
                    for name in (*names, "later/doc"):
                        self.assertIsNotNone(DocEntry.find_by_path(f"{path}/{name}"))
        self.assertIsNotNone(DocEntry.find_by_id(secret.id))

    def test_unchanged_document_needs_no_edit_access(self):
        """Only a changed document is skipped for missing edit access."""
        _, folder_id = self.reader_setup("reader-unchanged")
        archive = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        for unchanged in (True, False):
            changed = BytesIO()
            with zipfile.ZipFile(BytesIO(archive)) as zf:
                metadata = json.loads(zf.read(".tim-metadata.json"))
                for item in metadata["items"]:
                    if item["path"] == "open" and unchanged:
                        item["unchanged_since_base"] = True
                with zipfile.ZipFile(changed, "w") as out:
                    out.writestr(".tim-metadata.json", json.dumps(metadata))
                    out.writestr("open", zf.read("open"))
            with self.subTest(unchanged=unchanged):
                result = import_zip_result(folder_id, changed)
                self.assertEqual(
                    ["open"] if unchanged else [], result["unchanged_documents"]
                )
                self.assertEqual(
                    [] if unchanged else ["open"],
                    [s["path"] for s in result["skipped"]],
                )

    def test_pull_checks_local_access_before_remote_request(self):
        self.login_test1()
        self.create_folder(self.get_personal_item_path("private-pull"))
        folder = self.folder_at(self.get_personal_item_path("private-pull"))
        self.login_test2()
        with patch.object(RemoteTim, "pull") as pull:
            self.json_post(
                f"/manage/zip-push/{folder.id}/pull",
                {
                    "url": "https://example.com",
                    "folder": "some/folder",
                    "username": "remote",
                    "key": "key",
                    "pin": "test",
                },
                expect_status=403,
            )
            pull.assert_not_called()

    @staticmethod
    def transfer_data(**extra) -> dict:
        return {
            "url": "https://example.com",
            "folder": "some/destination",
            "username": "remote",
            "key": "key",
            "pin": "secret",
            **extra,
        }

    def test_force_is_forwarded_to_remote_push(self):
        self.login_test1()
        source = self.get_personal_item_path("force-push-origin")
        self.try_create_doc(f"{source}/doc", initial_par="contents")
        folder = self.folder_at(source)
        with (
            patch.object(RemoteTim, "ask_files", return_value=REMOTE_WITH_DOCUMENTS),
            patch.object(
                RemoteTim,
                "push",
                return_value={"created_documents": [], "deleted": ["extra"]},
            ) as send,
        ):
            self.json_post(f"/manage/zip-push/{folder.id}", self.transfer_data())
            self.assertFalse(send.call_args.kwargs["force"])
            response = self.json_post(
                f"/manage/zip-push/{folder.id}", self.transfer_data(force=True)
            )
            self.assertTrue(send.call_args.kwargs["force"])
            self.assertEqual(["extra"], response["deleted"])
            self.json_post(
                f"/manage/zip-push/{folder.id}",
                self.transfer_data(force="yes"),
                expect_status=400,
            )
            self.assertEqual(2, send.call_count)

    def test_force_pull_makes_local_folder_like_remote(self):
        self.login_test1()
        remote = self.get_personal_item_path("force-pull-remote")
        local = self.get_personal_item_path("force-pull-local")
        self.try_create_doc(f"{remote}/doc", initial_par="remote text")
        self.try_create_doc(f"{local}/doc", initial_par="local text")
        self.try_create_doc(f"{local}/only-local")
        remote_folder = self.folder_at(remote)
        local_folder = self.folder_at(local)
        archive = self.json_post(f"/zip/{remote_folder.id}", {"exclude": ""})

        def pull(sink, *_args, **_kwargs):
            """Give the prepared ZIP instead of pulling one.

            :param sink: The file that gets the ZIP.
            :param _args: The other arguments of RemoteTim.pull.
            :param _kwargs: The keyword arguments of RemoteTim.pull.
            """
            sink.write(archive)

        with patch.object(RemoteTim, "pull", side_effect=pull):
            result = self.json_post(
                f"/manage/zip-push/{local_folder.id}/pull",
                self.transfer_data(force=True),
            )

        self.assertEqual(["only-local"], result["deleted"])
        self.assertIsNone(DocEntry.find_by_path(f"{local}/only-local"))
        self.assertEqual(
            ["remote text"],
            [
                p.get_markdown()
                for p in DocEntry.try_find_by_path(
                    f"{local}/doc"
                ).document.get_paragraphs()
            ],
        )

    def test_sync_pushes_then_pulls(self):
        self.login_test1()
        local = self.get_personal_item_path("sync-local")
        self.try_create_doc(f"{local}/doc", initial_par="local text")
        folder = self.folder_at(local)
        archive = self.json_post(f"/zip/{folder.id}", {"exclude": ""})
        calls = []

        def send(*_args, **kwargs):
            calls.append(("push", kwargs["force"]))
            return {"created_documents": ["doc"]}

        def pull(sink, *_args, **_kwargs):
            """Give the prepared ZIP instead of pulling one.

            :param sink: The file that gets the ZIP.
            :param _args: The other arguments of RemoteTim.pull.
            :param _kwargs: The keyword arguments of RemoteTim.pull.
            """
            calls.append(("pull", None))
            sink.write(archive)

        with (
            patch.object(RemoteTim, "push", side_effect=send),
            patch.object(RemoteTim, "pull", side_effect=pull),
        ):
            result = self.json_post(
                f"/manage/zip-push/{folder.id}/sync", self.transfer_data()
            )
            self.assertEqual([("push", False), ("pull", None)], calls)
            self.assertEqual({"created_documents": ["doc"]}, result["push"])
            self.assertEqual(["doc"], result["pull"]["unchanged_documents"])

            self.json_post(
                f"/manage/zip-push/{folder.id}/sync",
                self.transfer_data(force=True),
                expect_status=400,
            )
            self.login_test2()
            self.json_post(
                f"/manage/zip-push/{folder.id}/sync",
                self.transfer_data(),
                expect_status=403,
            )
            self.assertEqual(2, len(calls))

    def test_remote_result_fields_are_validated(self):
        base = {
            name: []
            for name in (
                "created_documents",
                "updated_documents",
                "unchanged_documents",
                "created_folders",
                "marked",
                "deleted",
                "not_recreated",
                "skipped",
                "partial",
                "rights_issues",
                "source_owners",
            )
        }
        self.assertTrue(valid_import_result(base))
        self.assertTrue(
            valid_import_result(
                {**base, "deleted": ["a"], "summary": {"doc": {"changed": 1}}}
            )
        )
        self.assertFalse(valid_import_result({**base, "deleted": [1]}))
        self.assertFalse(
            valid_import_result({**base, "summary": {"doc": {"changed": "1"}}})
        )
        self.assertFalse(valid_import_result({**base, "summary": []}))

    def test_local_http_force_push_trashes_remote_extras(self):
        """Force reaches the remote TIM over HTTP and trashes items not pushed."""
        self.login_test1()
        source = self.get_personal_item_path("http-force-source")
        dest = self.get_personal_item_path("http-force-destination")
        self.try_create_doc(f"{source}/doc", initial_par="pushed")
        self.try_create_doc(f"{dest}/extra")
        folder = self.folder_at(source)
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "force",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        server = make_server("127.0.0.1", 0, app, threaded=True)
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                result = self.json_post(
                    f"/manage/zip-push/{folder.id}",
                    {
                        "url": f"http://127.0.0.1:{server.server_port}",
                        "folder": dest,
                        "username": "testuser1",
                        "key": created["key"],
                        "pin": "test",
                        "force": True,
                    },
                )
            self.assertEqual(["doc"], result["created_documents"])
            self.assertEqual(["extra"], result["deleted"])
            self.assertIsNone(DocEntry.find_by_path(f"{dest}/extra"))
            self.assertIsNotNone(DocEntry.find_by_path(f"{dest}/doc"))
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_sync_state_is_saved_with_the_skipped_documents(self):
        """A document that the remote TIM skips does not leave the folder
        without a Base; it is saved as skipped, to be merged again."""
        self.login_test1()
        local = self.get_personal_item_path("skip-local")
        remote = self.get_personal_item_path("skip-remote")
        self.try_create_doc(f"{local}/doc", initial_par="ok")
        broken = self.try_create_doc(f"{local}/broken")
        # An invalid paragraph id is a critical error of the structure.
        broken.document.add_paragraph("alku", par_id="notvalid1234")
        self.create_folder(remote)
        folder_id = self.folder_at(local).id
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "skip",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        server, thread, data = self.start_remote(remote, created["key"])
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                result = self.json_post(
                    f"/manage/zip-push/{folder_id}", {**data, "force": True}
                )
                self.assertEqual(["broken"], [s["path"] for s in result["skipped"]])
                self.assertTrue(result["sync_state_saved"])
                state = find_sync_state(folder_id, data["url"], data["folder"])
                assert state is not None
                self.assertEqual({"broken"}, state.skipped_paths)

                result = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
            self.assertTrue(result["pull"]["sync_state_saved"])
            state = find_sync_state(folder_id, data["url"], data["folder"])
            assert state is not None
            self.assertEqual({"broken"}, state.skipped_paths)
            self.assertIsNone(DocEntry.find_by_path(f"{remote}/broken"))
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_sync_keeps_a_remote_document_that_the_pull_skips(self):
        """A remote document that this TIM cannot import is not deleted
        there by the next sync, though this side does not have it."""
        self.login_test1()
        local = self.get_personal_item_path("skip-pull-local")
        remote = self.get_personal_item_path("skip-pull-remote")
        self.try_create_doc(f"{local}/doc", initial_par="ok")
        self.create_folder(remote)
        folder_id = self.folder_at(local).id
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "skip-pull",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        server, thread, data = self.start_remote(remote, created["key"])
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
                broken = self.try_create_doc(f"{remote}/broken")
                # An invalid paragraph id is a critical error of the structure.
                broken.document.add_paragraph("alku", par_id="notvalid1234")
                first = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
                self.assertEqual(
                    ["broken"], [s["path"] for s in first["pull"]["skipped"]]
                )
                second = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
                third = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
            for result in (second, third):
                self.assertEqual([], result["push"]["deleted"])
            self.assertIsNotNone(DocEntry.find_by_path(f"{remote}/broken"))
            self.assertIsNone(DocEntry.find_by_path(f"{local}/broken"))
            state = find_sync_state(folder_id, data["url"], data["folder"])
            assert state is not None
            self.assertEqual({"broken"}, state.skipped_paths)
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def sync_setup(self, name: str) -> tuple[str, str, int, str]:
        """Make a local and a remote folder and an API key for a sync.

        :param name: Prefix of the folder names.
        :return: Local and remote path, local folder id and the API key.
        """
        self.login_test1()
        local = self.get_personal_item_path(f"{name}-local")
        remote = self.get_personal_item_path(f"{name}-remote")
        self.create_folder(local)
        self.create_folder(remote)
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": name,
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        return local, remote, self.folder_at(local).id, created["key"]

    def test_sync_pull_leaves_alone_what_the_push_skipped(self):
        """A local document that the push of a sync skips is neither deleted
        nor reverted by the pull of the same sync."""
        local, remote, folder_id, key = self.sync_setup("push-skip")
        self.try_create_doc(f"{local}/x", initial_par="ok")
        server, thread, data = self.start_remote(remote, key)
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
                # Local: a new document and an edit, both with an invalid
                # paragraph id, which the push skips. Remote: another edit of x.
                new = self.try_create_doc(f"{local}/uusi")
                new.document.add_paragraph("alku", par_id="notvalid1234")
                x = DocEntry.find_by_path(f"{local}/x")
                assert x is not None
                x.document.add_paragraph("paikallinen", par_id="notvalid1234")
                remote_x = DocEntry.find_by_path(f"{remote}/x")
                assert remote_x is not None
                remote_x.document.add_paragraph("etä")
                remote_x.update_last_modified()
                db.session.commit()
                result = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
            self.assertEqual(
                {"uusi", "x"}, {s["path"] for s in result["push"]["skipped"]}
            )
            self.assertEqual([], result["pull"]["deleted"])
            # The remote TIM does not have the new one, so only x is listed.
            self.assertEqual(["x"], [s["path"] for s in result["pull"]["skipped"]])
            self.assertIsNotNone(DocEntry.find_by_path(f"{local}/uusi"))
            x = DocEntry.find_by_path(f"{local}/x")
            assert x is not None
            text = x.document.export_markdown()
            self.assertIn("paikallinen", text)
            self.assertNotIn("etä", text)
            state = find_sync_state(folder_id, data["url"], data["folder"])
            assert state is not None
            self.assertEqual({"uusi", "x"}, state.skipped_paths)
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_sync_gives_the_language_of_an_unchanged_document(self):
        """The language is not in the text, so a sync gives it to the other
        side also when the text has not changed since the last sync."""
        local, remote, folder_id, key = self.sync_setup("sync-lang")
        self.try_create_doc(f"{local}/d", initial_par="d")
        server, thread, data = self.start_remote(remote, key)
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
                remote_d = DocEntry.find_by_path(f"{remote}/d")
                assert remote_d is not None
                remote_d.lang_id = "fi"
                db.session.commit()
                self.json_post(f"/manage/zip-push/{folder_id}/pull", data)
            local_d = DocEntry.find_by_path(f"{local}/d")
            assert local_d is not None
            self.assertEqual("fi", local_d.lang_id)
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_sync_merges_again_what_was_edited_during_it(self):
        """A local document saved during a sync is merged again by the next
        sync; one that the import itself saved is not."""
        local, remote, folder_id, key = self.sync_setup("meanwhile")
        self.try_create_doc(f"{local}/d", initial_par="d")
        self.try_create_doc(f"{local}/r", initial_par="r")
        remote_id = self.folder_at(remote).id
        server, thread, data = self.start_remote(remote, key)
        real_import = import_zip_result

        def edit(path: str) -> None:
            """Save a block to a document as another user would.

            :param path: The document.
            """
            doc = DocEntry.find_by_path(path)
            assert doc is not None
            doc.document.add_paragraph("muokattu")
            doc.update_last_modified()
            db.session.commit()

        def importing(folder: int, *args: Any, **kwargs: Any) -> dict[str, Any]:
            """Import, with a save to a document of the folder meanwhile.

            :param folder: The folder imported to.
            :param args: Positional arguments of the import.
            :param kwargs: Keyword arguments of the import.
            :return: The import result.
            """
            # On the remote TIM after the push started, and here after the
            # push, before the pull imports.
            edit(f"{remote}/r" if folder == remote_id else f"{local}/d")
            return real_import(folder, *args, **kwargs)

        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
                with (
                    patch("timApp.item.zip_push.import_zip_result", importing),
                    patch("timApp.item.zip_import.import_zip_result", importing),
                ):
                    result = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
            self.assertIn("r", result["pull"]["updated_documents"])
            self.assertEqual(["d"], result["pull"]["edited_meanwhile"])
            state = find_sync_state(folder_id, data["url"], data["folder"])
            assert state is not None
            self.assertEqual({"d"}, state.skipped_paths)
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_only_a_manager_saves_the_sync_state(self):
        """A force pull by a user who can only view the folder saves no
        state, which would tell the other users what is the same."""
        local, remote, folder_id, key = self.sync_setup("view-only")
        self.try_create_doc(f"{remote}/doc", initial_par="x")
        local_folder = self.folder_at(local)
        self.test_user_2.grant_access(local_folder, AccessType.view)
        db.session.commit()
        server, thread, data = self.start_remote(remote, key)
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                self.login_test2()
                result = self.json_post(
                    f"/manage/zip-push/{folder_id}/pull", {**data, "force": True}
                )
            self.assertFalse(result.get("sync_state_saved", False))
            self.assertIsNone(find_sync_state(folder_id, data["url"], data["folder"]))
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_sync_keeps_a_document_of_two_paths_as_one(self):
        """A document of two paths stays one document on the other TIM, and
        a sync with no changes changes nothing."""
        self.login_test1()
        local = self.get_personal_item_path("alias-local")
        remote = self.get_personal_item_path("alias-remote")
        doc = self.try_create_doc(f"{local}/a/doc", initial_par="kaksi")
        self.create_folder(f"{local}/b")
        self.json_put(f"/alias/{doc.id}/{local}/b/doc")
        self.create_folder(remote)
        folder_id = self.folder_at(local).id
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "alias",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        server, thread, data = self.start_remote(remote, created["key"])
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
                result = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
            first = DocEntry.try_find_by_path(f"{remote}/a/doc")
            second = DocEntry.try_find_by_path(f"{remote}/b/doc")
            self.assertEqual(first.id, second.id)
            for side in ("push", "pull"):
                self.assertEqual([], result[side]["skipped"], side)
                self.assertEqual([], result[side]["updated_documents"], side)
                self.assertEqual([], result[side]["deleted"], side)
            # The local document keeps its two paths.
            self.assertEqual(2, len(DocEntry.find_all_by_id(doc.id)))
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_transfer_tells_its_progress_to_its_user(self):
        """The last step of a transfer can be asked with its progress id,
        but only by the user who transfers."""
        self.login_test1()
        local = self.get_personal_item_path("progress-local")
        remote = self.get_personal_item_path("progress-remote")
        self.try_create_doc(f"{local}/doc", initial_par="ok")
        self.create_folder(remote)
        folder_id = self.folder_at(local).id
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "progress",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        server, thread, data = self.start_remote(remote, created["key"])
        # The cache outlives a test run, so each run has its own id.
        progress = f"progress-{uuid.uuid4().hex}"
        try:
            self.get("/manage/zip-progress/bad", expect_status=400)
            self.assertEqual({}, self.get(f"/manage/zip-progress/{progress}"))
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                self.json_post(
                    f"/manage/zip-push/{folder_id}/sync",
                    {**data, "progress": progress},
                )
            told = self.get(f"/manage/zip-progress/{progress}")
            self.assertEqual(
                "Checking what was deleted on the other side", told["text"]
            )
            self.login_test2()
            self.assertEqual({}, self.get(f"/manage/zip-progress/{progress}"))
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_sync_deletes_many_documents_only_when_allowed(self):
        """The deletion brake stops a sync between TIMs, and the option of
        the manage page lets it delete."""
        self.login_test1()
        local = self.get_personal_item_path("brake-local")
        remote = self.get_personal_item_path("brake-remote")
        names = [f"d{i}" for i in range(12)]
        for name in names:
            self.try_create_doc(f"{local}/{name}", initial_par=name)
        self.create_folder(remote)
        folder_id = self.folder_at(local).id
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "brake",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        server, thread, data = self.start_remote(remote, created["key"])
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
                for name in names[1:]:
                    self.json_delete(
                        f"/documents/{DocEntry.try_find_by_path(f'{remote}/{name}').id}"
                    )
                braked = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
                self.assertEqual([], braked["pull"]["deleted"])
                self.assertEqual(11, len(braked["pull"]["skipped"]))
                self.assertIsNotNone(DocEntry.find_by_path(f"{local}/d5"))
                # The brake is not a skip of the sync state: the next sync
                # brakes again, and the option deletes.
                again = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
                self.assertEqual([], again["pull"]["deleted"])
                allowed = self.json_post(
                    f"/manage/zip-push/{folder_id}/sync",
                    {**data, "allow_deletions": True},
                )
            self.assertEqual(sorted(names[1:]), sorted(allowed["pull"]["deleted"]))
            self.assertIsNone(DocEntry.find_by_path(f"{local}/d5"))
            self.assertIsNotNone(DocEntry.find_by_path(f"{local}/d0"))
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_sync_uses_last_sync_as_base(self):
        """A block deleted locally stays deleted, and a remote change comes back.

        Without a Base, the remote kept the deleted block with a TODO note and
        the pull brought it back.
        """
        self.login_test1()
        local = self.get_personal_item_path("base-local")
        remote = self.get_personal_item_path("base-remote")
        doc = self.try_create_doc(f"{local}/doc")
        a, b, c = (doc.document.add_paragraph(t) for t in ("a", "b", "c"))
        self.create_folder(remote)
        folder = self.folder_at(local)
        folder_id = folder.id
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "base",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        server, thread, data = self.start_remote(remote, created["key"])
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                result = self.json_post(
                    f"/manage/zip-push/{folder_id}", {**data, "force": True}
                )
                self.assertTrue(result["sync_state_saved"])

                DocEntry.try_find_by_path(f"{local}/doc").document.delete_paragraph(
                    b.id
                )
                DocEntry.try_find_by_path(f"{remote}/doc").document.modify_paragraph(
                    c.id, "c remote"
                )

                result = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
            self.assertEqual([], result["push"]["marked"])
            self.assertEqual([], result["pull"]["marked"])
            self.assertTrue(result["pull"]["sync_state_saved"])
            for path in (local, remote):
                pars = DocEntry.try_find_by_path(
                    f"{path}/doc"
                ).document.get_paragraphs()
                self.assertEqual(
                    [(a.id, "a"), (c.id, "c remote")],
                    [(p.id, p.get_markdown()) for p in pars],
                    path,
                )
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_import_rejects_invalid_base_time(self):
        self.login_test1()
        root = self.get_personal_item_path("bad-base-time")
        self.try_create_doc(f"{root}/doc")
        folder = self.folder_at(root)
        archive = self.json_post(f"/zip/{folder.id}", {"exclude": ""})
        self.post(
            f"/unzip/{folder.id}",
            data={"file": (BytesIO(archive), "z.zip"), "base_time": "yesterday"},
            expect_status=400,
            expect_content={"error": "Invalid base_time option."},
        )

    def test_sync_deletes_documents_deleted_on_the_other_side(self):
        """Document deletions follow the 3-way rule, like block deletions."""
        self.login_test1()
        local = self.get_personal_item_path("del-local")
        remote = self.get_personal_item_path("del-remote")
        for name in ("keep", "gone", "conflict", "gone-remote"):
            self.try_create_doc(f"{local}/{name}", initial_par=name)
        self.create_folder(remote)
        folder_id = self.folder_at(local).id
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "del",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        server, thread, data = self.start_remote(remote, created["key"])
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
                # Deleted locally and unchanged remotely: deleted remotely too.
                self.json_delete(
                    f"/documents/{DocEntry.try_find_by_path(f'{local}/gone').id}"
                )
                # Deleted locally but changed remotely: kept and restored here.
                self.json_delete(
                    f"/documents/{DocEntry.try_find_by_path(f'{local}/conflict').id}"
                )
                DocEntry.try_find_by_path(f"{remote}/conflict").document.add_paragraph(
                    "remote change"
                )
                # Deleted remotely and unchanged locally: not created again there.
                self.json_delete(
                    f"/documents/{DocEntry.try_find_by_path(f'{remote}/gone-remote').id}"
                )
                # Created remotely after the last sync: comes here, is not deleted.
                self.try_create_doc(f"{remote}/new", initial_par="new remote")

                result = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)

            self.assertEqual(["gone"], result["push"]["deleted"])
            self.assertEqual(["gone-remote"], result["push"]["not_recreated"])
            self.assertEqual(["gone-remote"], result["pull"]["deleted"])
            self.assertEqual(
                ["conflict"], [item["path"] for item in result["push"]["skipped"]]
            )
            for path in (local, remote):
                self.assertIsNone(DocEntry.find_by_path(f"{path}/gone"), path)
                self.assertIsNone(DocEntry.find_by_path(f"{path}/gone-remote"), path)
                self.assertIsNotNone(DocEntry.find_by_path(f"{path}/keep"), path)
                self.assertIsNotNone(DocEntry.find_by_path(f"{path}/new"), path)
                self.assertIn(
                    "remote change",
                    DocEntry.try_find_by_path(
                        f"{path}/conflict"
                    ).document.export_markdown(),
                    path,
                )
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_sync_keeps_a_deleted_document_with_its_own_files(self):
        """A document deleted on the other side is kept here if it has files
        that no other document has, and it is not created there again."""
        self.login_test1()
        local = self.get_personal_item_path("own-files-local")
        remote = self.get_personal_item_path("own-files-remote")
        for name in ("files", "plain", "stays"):
            self.try_create_doc(f"{local}/{name}", initial_par=name)
        self.upload_file(
            DocEntry.try_find_by_path(f"{local}/files"), b"only here", "only.txt"
        )
        self.create_folder(remote)
        folder_id = self.folder_at(local).id
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "own-files",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        server, thread, data = self.start_remote(remote, created["key"])
        try:
            with self.temp_config(
                {
                    "ZIP_PUSH_ALLOW_HTTP": True,
                    "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                }
            ):
                self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
                for name in ("files", "plain"):
                    self.json_delete(
                        f"/documents/{DocEntry.try_find_by_path(f'{remote}/{name}').id}"
                    )

                result = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
                again = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)
            self.assertEqual(["plain"], result["pull"]["deleted"])
            self.assertEqual(
                [("files", "kept")],
                [(i["path"], i.get("kind")) for i in result["pull"]["skipped"]],
            )
            self.assertIsNotNone(DocEntry.find_by_path(f"{local}/files"))
            self.assertIsNone(DocEntry.find_by_path(f"{local}/plain"))
            state = find_sync_state(folder_id, data["url"], data["folder"])
            assert state is not None
            self.assertEqual(set(), state.skipped_paths)
            self.assertIsNone(DocEntry.find_by_path(f"{remote}/files"))
            self.assertEqual([], again["push"]["created_documents"])
        finally:
            server.shutdown()
            thread.join()
            server.server_close()

    def test_tim_sync_keeps_a_deleted_document_with_its_own_files(self):
        """A document deleted locally is kept in TIM if it has files that no
        other document has."""
        self.login_test1()
        path = self.get_personal_item_path("sync-own-files")
        for name in ("files", "plain"):
            self.try_create_doc(f"{path}/{name}", initial_par=name)
        self.upload_file(
            DocEntry.try_find_by_path(f"{path}/files"), b"only here", "only.txt"
        )
        folder_id = self.folder_at(path).id
        archive = self.json_post(f"/zip/{folder_id}", {"exclude": ""})

        result = self.tim_sync_upload(folder_id, archive, drop=("files", "plain"))

        self.assertEqual(["plain"], result["deleted"])
        self.assertEqual(
            [("files", "kept")],
            [(i["path"], i.get("kind")) for i in result["skipped"]],
        )
        self.assertIsNotNone(DocEntry.find_by_path(f"{path}/files"))

    def http_sync_server(self):
        """Start this TIM on a local HTTP port as the remote TIM of a test."""
        server = make_server("127.0.0.1", 0, app, threaded=True)
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()

        def stop():
            server.shutdown()
            thread.join()
            server.server_close()

        self.addCleanup(stop)
        return server.server_port

    def test_sync_conflict_leaves_folders_the_same(self):
        """The pull of a sync takes the remote merge result instead of merging again.

        Before, the pull saw the same conflict the other way round, added a
        second marker and kept its own version, so the folders differed.
        """
        self.login_test1()
        local = self.get_personal_item_path("conflict-local")
        remote = self.get_personal_item_path("conflict-remote")
        doc = self.try_create_doc(f"{local}/doc")
        p1 = doc.document.add_paragraph("## title")
        self.create_folder(remote)
        folder_id = self.folder_at(local).id
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "conflict",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]
        data = {
            "url": f"http://127.0.0.1:{self.http_sync_server()}",
            "folder": remote,
            "username": "testuser1",
            "key": key,
            "pin": "test",
        }
        with self.temp_config(
            {"ZIP_PUSH_ALLOW_HTTP": True, "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"]}
        ):
            self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
            DocEntry.try_find_by_path(f"{local}/doc").document.modify_paragraph(
                p1.id, "## local title"
            )
            DocEntry.try_find_by_path(f"{remote}/doc").document.modify_paragraph(
                p1.id, "## remote title"
            )
            result = self.json_post(f"/manage/zip-push/{folder_id}/sync", data)

        self.assertEqual(["doc"], result["push"]["marked"])
        texts = {
            path: [
                p.get_markdown()
                for p in DocEntry.try_find_by_path(
                    f"{path}/doc"
                ).document.get_paragraphs()
            ]
            for path in (local, remote)
        }
        self.assertEqual(texts[remote], texts[local])
        self.assertEqual(1, len(texts[local]))
        self.assertEqual("## remote title", strip_conflict_notes(texts[local][0]))
        self.assertIn("\n## local title", texts[local][0])
        # The note names both folders, so it reads right in both of them.
        self.assertIn(f"the version of `localhost/{remote}`", texts[local][0])
        self.assertIn(
            f"after ======= the version of `localhost/{local}`", texts[local][0]
        )
        # The class names the other TIM, which is here the same host.
        for path in (local, remote):
            par = DocEntry.try_find_by_path(f"{path}/doc").document.get_paragraphs()[0]
            self.assertTrue(par.has_class("tim-conflict-from-localhost"), path)

    def first_push(
        self, name: str, remote_docs: tuple[str, ...] = ()
    ) -> tuple[str, str, str, dict[str, str]]:
        """Push a folder with a document of two blocks, a and b, without force.

        The server of the remote TIM stays on until the end of the test.

        :param name: Prefix of the folder names.
        :param remote_docs: Documents that the remote folder has before the push.
        :return: Local and remote path, the push URL and the request data.
        """
        local, remote, folder_id, key = self.sync_setup(name)
        doc = self.try_create_doc(f"{local}/doc")
        for text in ("a", "b"):
            doc.document.add_paragraph(text)
        for path in remote_docs:
            self.try_create_doc(f"{remote}/{path}", initial_par=path)
        data = {
            "url": f"http://127.0.0.1:{self.http_sync_server()}",
            "folder": remote,
            "username": "testuser1",
            "key": key,
            "pin": "test",
        }
        url = f"/manage/zip-push/{folder_id}"
        with self.temp_config(HTTP_PUSH_CONFIG):
            result = self.json_post(url, data)
        self.assertEqual(["doc"], result["created_documents"])
        self.assertEqual(not remote_docs, result.get("sync_state_saved", False))
        return local, remote, url, data

    @staticmethod
    def edit_block(path: str, index: int, text: str) -> None:
        """Change a block of a document.

        :param path: Path of the document.
        :param index: Index of the block.
        :param text: The new text.
        """
        document = DocEntry.try_find_by_path(path).document
        document.modify_paragraph(document.get_paragraphs()[index].id, text)

    def test_sync_merges_after_a_first_push(self):
        """Edits of both sides are merged by a sync after an ordinary push.

        Before, only a sync and a force push saved the common version, so the
        sync told that the ZIP is older and left the sides different.
        """
        local, remote, url, data = self.first_push("first-push")
        self.edit_block(f"{local}/doc", 0, "a local")
        self.edit_block(f"{remote}/doc", 1, "b remote")
        with self.temp_config(HTTP_PUSH_CONFIG):
            result = self.json_post(f"{url}/sync", data)
        for step in ("push", "pull"):
            self.assertEqual([], result[step]["partial"])
            self.assertEqual([], result[step]["marked"])
        for path in (local, remote):
            pars = DocEntry.try_find_by_path(f"{path}/doc").document.get_paragraphs()
            self.assertEqual(
                ["a local", "b remote"], [p.get_markdown() for p in pars], path
            )

    def test_first_push_does_not_make_a_sync_delete_remote_documents(self):
        """A push to a folder with documents saves no common version: the sync
        would take the documents that are only there as deleted here."""
        local, remote, url, data = self.first_push("push-others", ("other",))
        with self.temp_config(HTTP_PUSH_CONFIG):
            result = self.json_post(f"{url}/sync", data)
        self.assertEqual([], result["push"]["deleted"])
        self.assertEqual(["other"], result["pull"]["created_documents"])
        for path in (local, remote):
            self.assertIsNotNone(DocEntry.find_by_path(f"{path}/other"), path)

    def test_second_push_keeps_the_common_version(self):
        """A later push does not save the time: remote edits were not pulled,
        so the sides differ, and the next sync must still see those edits."""
        local, remote, url, data = self.first_push("second-push")
        self.edit_block(f"{remote}/doc", 1, "b remote")
        self.edit_block(f"{local}/doc", 0, "a local")
        with self.temp_config(HTTP_PUSH_CONFIG):
            result = self.json_post(url, data)
            self.assertNotIn("sync_state_saved", result)
            self.json_post(f"{url}/sync", data)
        for path in (local, remote):
            pars = DocEntry.try_find_by_path(f"{path}/doc").document.get_paragraphs()
            self.assertEqual(
                ["a local", "b remote"], [p.get_markdown() for p in pars], path
            )

    def test_push_after_a_first_push_deletes_as_after_a_sync(self):
        """A block deleted here is deleted there too, not marked with a note. A
        document made there after the first push stays."""
        local, remote, url, data = self.first_push("push-deletes")
        document = DocEntry.try_find_by_path(f"{local}/doc").document
        document.delete_paragraph(document.get_paragraphs()[0].id)
        self.try_create_doc(f"{remote}/only-there", initial_par="new")
        with self.temp_config(HTTP_PUSH_CONFIG):
            result = self.json_post(url, data)
        self.assertEqual([], result["marked"])
        self.assertEqual([], result["deleted"])
        pars = DocEntry.try_find_by_path(f"{remote}/doc").document.get_paragraphs()
        self.assertEqual(["b"], [p.get_markdown() for p in pars])
        self.assertIsNotNone(DocEntry.find_by_path(f"{remote}/only-there"))

    def test_sync_merges_after_a_first_pull(self):
        """Edits of both sides are merged by a sync after an ordinary pull to an
        empty folder, whichever side was edited first."""
        for first in ("local", "remote"):
            with self.subTest(first=first):
                self.check_sync_after_pull(first)

    def check_sync_after_pull(self, first: str) -> None:
        """Pull a document of two blocks, edit it on both sides and sync.

        :param first: The side that is edited first: local or remote.
        """
        local, remote, folder_id, key = self.sync_setup(f"first-pull-{first}")
        doc = self.try_create_doc(f"{remote}/doc")
        for text in ("a", "b"):
            doc.document.add_paragraph(text)
        data = {
            "url": f"http://127.0.0.1:{self.http_sync_server()}",
            "folder": remote,
            "username": "testuser1",
            "key": key,
            "pin": "test",
        }
        url = f"/manage/zip-push/{folder_id}"
        edits = [(local, 0, "a local"), (remote, 1, "b remote")]
        with self.temp_config(HTTP_PUSH_CONFIG):
            result = self.json_post(f"{url}/pull", data)
            self.assertEqual(["doc"], result["created_documents"])
            self.assertTrue(result["sync_state_saved"])
            for path, index, text in edits if first == "local" else edits[::-1]:
                self.edit_block(f"{path}/doc", index, text)
            self.json_post(f"{url}/sync", data)
        for path in (local, remote):
            pars = DocEntry.try_find_by_path(f"{path}/doc").document.get_paragraphs()
            self.assertEqual(
                ["a local", "b remote"], [p.get_markdown() for p in pars], path
            )

    def test_first_pull_saves_nothing_if_the_folder_had_documents(self):
        """Then a sync would delete there the documents that are only here."""
        local, remote, folder_id, key = self.sync_setup("pull-others")
        self.try_create_doc(f"{remote}/doc", initial_par="doc")
        self.try_create_doc(f"{local}/other", initial_par="other")
        data = {
            "url": f"http://127.0.0.1:{self.http_sync_server()}",
            "folder": remote,
            "username": "testuser1",
            "key": key,
            "pin": "test",
        }
        url = f"/manage/zip-push/{folder_id}"
        with self.temp_config(HTTP_PUSH_CONFIG):
            result = self.json_post(f"{url}/pull", data)
            self.assertNotIn("sync_state_saved", result)
            result = self.json_post(f"{url}/sync", data)
        self.assertEqual(["other"], result["push"]["created_documents"])
        self.assertEqual([], result["pull"]["deleted"])
        for path in (local, remote):
            self.assertIsNotNone(DocEntry.find_by_path(f"{path}/other"), path)

    def edit_and_sync_from_remote(
        self, name: str, edits: list[tuple[str, int, str]]
    ) -> tuple[dict[str, Any], list[list[str]]]:
        """Push a folder, edit both sides and sync from the other side.

        The other side does not know of the push, so for it this is a first sync.

        :param name: Prefix of the folder names.
        :param edits: The side, index of the block and new text of each edit.
        :return: The result, and the texts of the pushing side and the other.
        """
        local, remote, _url, data = self.first_push(name)
        paths = {"local": local, "remote": remote}
        for side, index, text in edits:
            self.edit_block(f"{paths[side]}/doc", index, text)
            # A ZIP has the time in seconds, and the document came here just now.
            doc = DocEntry.try_find_by_path(f"{paths[side]}/doc")
            doc.block.modified = get_current_time() + timedelta(seconds=2)
            db.session.commit()
        url = f"/manage/zip-push/{self.folder_at(remote).id}/sync"
        with self.temp_config(HTTP_PUSH_CONFIG):
            result = self.json_post(url, {**data, "folder": local})
        return result, [
            [
                p.get_markdown()
                for p in DocEntry.try_find_by_path(
                    f"{path}/doc"
                ).document.get_paragraphs()
            ]
            for path in (local, remote)
        ]

    def test_first_sync_from_the_other_side_merges(self):
        """The history of the blocks tells which side changed each block."""
        edits = [("local", 0, "a local"), ("remote", 1, "b remote")]
        for i, order in enumerate((edits, edits[::-1])):
            with self.subTest(order=i):
                result, texts = self.edit_and_sync_from_remote(f"other-side{i}", order)
                self.assertEqual([], result["push"]["marked"])
                self.assertEqual([["a local", "b remote"]] * 2, texts)

    def test_first_sync_from_the_other_side_marks_a_conflict(self):
        """The same block is changed on both sides: both folders get the same
        conflict, and the pull does not mark it again."""
        result, texts = self.edit_and_sync_from_remote(
            "other-conflict", [("local", 0, "a local"), ("remote", 0, "a remote")]
        )
        self.assertEqual(["doc"], result["push"]["marked"])
        self.assertEqual(texts[0], texts[1])
        self.assertEqual(2, len(texts[0]))
        self.assertEqual(1, texts[0][0].count("\n=======\n"))
        self.assertIn("\na local\n", texts[0][0])
        self.assertIn("\na remote\n", texts[0][0])

    def test_only_new_documents(self):
        """A document that the TIM had already may differ after the import."""
        self.assertTrue(only_new_documents({"created_documents": ["a"]}))
        for name in ("updated_documents", "unchanged_documents", "marked"):
            self.assertFalse(only_new_documents({name: ["a"]}), name)
        self.assertFalse(
            only_new_documents({"partial": [{"path": "a", "reason": "r"}]})
        )

    def test_sync_asks_about_a_side_without_documents(self):
        """A folder emptied after the last sync looks like a new one. The sync
        changes nothing before the user tells which is meant."""
        for side in ("here", "remote"):
            for choice in ("restore", "delete"):
                with self.subTest(side=side, choice=choice):
                    self.check_empty_side(side, choice)

    def check_empty_side(self, side: str, choice: str) -> None:
        """Sync, delete all the documents of one side, sync and answer.

        :param side: The side that is emptied: here or remote.
        :param choice: The answer: restore or delete.
        """
        local, remote, folder_id, key = self.sync_setup(f"empty-{side}-{choice}")
        for name in ("a", "sub/b"):
            self.try_create_doc(f"{local}/{name}", initial_par=name)
        data = {
            "url": f"http://127.0.0.1:{self.http_sync_server()}",
            "folder": remote,
            "username": "testuser1",
            "key": key,
            "pin": "test",
        }
        url = f"/manage/zip-push/{folder_id}"
        query = urlencode({"url": data["url"], "folder": remote})

        def documents() -> list[int]:
            """Count the documents of both sides, first here."""
            db.session.expire_all()
            return [
                len(self.folder_at(path).get_all_documents(include_subdirs=True))
                for path in (local, remote)
            ]

        with self.temp_config(
            {"ZIP_PUSH_ALLOW_HTTP": True, "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"]}
        ):
            self.assertIsNone(self.get(f"{url}/state?{query}")["synced_at"])
            self.assertIn("push", self.json_post(f"{url}/sync", data))
            synced_at = self.get(f"{url}/state?{query}")["synced_at"]
            self.assertIsNotNone(synced_at)
            emptied = local if side == "here" else remote
            for name in ("a", "sub/b"):
                doc = DocEntry.try_find_by_path(f"{emptied}/{name}")
                self.json_delete(f"/documents/{doc.id}")
            before = documents()
            self.assertEqual([0, 2] if side == "here" else [2, 0], before)

            self.assertEqual(
                {"empty_side": side, "documents": 2, "synced_at": synced_at},
                self.json_post(f"{url}/sync", data),
            )
            self.assertEqual(before, documents())
            self.assertEqual(synced_at, self.get(f"{url}/state?{query}")["synced_at"])

            answer = {**data, "when_empty": choice}
            self.assertIn("push", self.json_post(f"{url}/sync", answer))
            self.assertEqual([2, 2] if choice == "restore" else [0, 0], documents())
            # Nothing more to ask or do.
            self.assertIn("push", self.json_post(f"{url}/sync", data))
            self.assertEqual([2, 2] if choice == "restore" else [0, 0], documents())
            self.json_post(
                f"{url}/sync", {**data, "when_empty": "x"}, expect_status=400
            )

    def test_pull_does_not_recreate_document_deleted_here(self):
        self.login_test1()
        local = self.get_personal_item_path("pull-del-local")
        remote = self.get_personal_item_path("pull-del-remote")
        self.try_create_doc(f"{local}/doc", initial_par="text")
        self.create_folder(remote)
        folder_id = self.folder_at(local).id
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "pull-del",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]
        data = {
            "url": f"http://127.0.0.1:{self.http_sync_server()}",
            "folder": remote,
            "username": "testuser1",
            "key": key,
            "pin": "test",
        }
        with self.temp_config(
            {"ZIP_PUSH_ALLOW_HTTP": True, "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"]}
        ):
            self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
            self.json_delete(
                f"/documents/{DocEntry.try_find_by_path(f'{local}/doc').id}"
            )
            result = self.json_post(f"/manage/zip-push/{folder_id}/pull", data)

        self.assertEqual(["doc"], result["not_recreated"])
        self.assertIsNone(DocEntry.find_by_path(f"{local}/doc"))
        self.assertIsNotNone(DocEntry.find_by_path(f"{remote}/doc"))

    def test_markers_use_the_language_of_the_importing_user(self):
        """The remote TIM writes markers in the API key owner's language."""
        self.login_test1()
        prefs = self.test_user_1.get_prefs()
        prefs.language = "fi"
        self.test_user_1.set_prefs(prefs)
        db.session.commit()
        local = self.get_personal_item_path("fi-local")
        remote = self.get_personal_item_path("fi-remote")
        doc = self.try_create_doc(f"{local}/doc")
        p1 = doc.document.add_paragraph("## title")
        self.create_folder(remote)
        folder_id = self.folder_at(local).id
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "fi",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]
        data = {
            "url": f"http://127.0.0.1:{self.http_sync_server()}",
            "folder": remote,
            "username": "testuser1",
            "key": key,
            "pin": "test",
        }
        with self.temp_config(
            {"ZIP_PUSH_ALLOW_HTTP": True, "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"]}
        ):
            self.json_post(f"/manage/zip-push/{folder_id}", {**data, "force": True})
            DocEntry.try_find_by_path(f"{local}/doc").document.modify_paragraph(
                p1.id, "## local title"
            )
            DocEntry.try_find_by_path(f"{remote}/doc").document.modify_paragraph(
                p1.id, "## remote title"
            )
            self.json_post(f"/manage/zip-push/{folder_id}", data)
            # Another push in English does not add a second marker.
            prefs.language = "en-US"
            self.test_user_1.set_prefs(prefs)
            db.session.commit()
            self.json_post(f"/manage/zip-push/{folder_id}", data)

        md = DocEntry.try_find_by_path(f"{remote}/doc").document.export_markdown()
        self.assertIn(
            f"RISTIRIITA: rivit |||||||-riviin asti ovat kohteen `localhost/{remote}`",
            md,
        )
        self.assertIn(f"=======-rivin jälkeiset kohteen `localhost/{local}`", md)
        self.assertEqual(1, md.count("<<<<<<< [conflict]"))

    def transfer_names(
        self, key: str, dest: str, route: str, zip_data: bytes | None, **extra
    ) -> set[str]:
        """Call a ZIP transfer route as tim_sync does, with the PIN "test".

        :param key: The API key.
        :param dest: The folder in TIM.
        :param route: pull, push or sync.
        :param zip_data: The ZIP to send, if any.
        :param extra: More form fields.
        :return: The names in the returned ZIP; none for a push.
        """
        fields: dict[str, object] = {
            "username": "testuser1",
            "key": key,
            "pin": "test",
            "folder": dest,
            **extra,
        }
        if zip_data is not None:
            fields["file"] = (BytesIO(zip_data), "t.zip")
        archive = self.post(f"/api/zip-transfer/{route}", data=fields)
        if route == "push":
            return set()
        with zipfile.ZipFile(BytesIO(archive)) as received:
            return set(received.namelist())

    @staticmethod
    def start_remote(remote: str, key: str) -> tuple[Any, threading.Thread, dict]:
        """Serve this TIM over HTTP, as a remote TIM of a push.

        :param remote: The folder in the remote TIM.
        :param key: The API key there.
        :return: The server and its thread, to stop, and the push fields.
        """
        server = make_server("127.0.0.1", 0, app, threaded=True)
        thread = threading.Thread(target=server.serve_forever, daemon=True)
        thread.start()
        data = {
            "url": f"http://127.0.0.1:{server.server_port}",
            "folder": remote,
            "username": "testuser1",
            "key": key,
            "pin": "test",
        }
        return server, thread, data

    def tim_sync_upload(self, folder_id, archive, drop=(), replace=None):
        """Upload an exported ZIP as tim_sync pushes it after local edits.

        :param folder_id: The folder that the ZIP was exported from.
        :param archive: The exported ZIP.
        :param drop: Files deleted locally; their metadata items stay.
        :param replace: New contents of files edited locally.
        """
        replace = replace or {}
        source = zipfile.ZipFile(BytesIO(archive))
        out = BytesIO()
        with zipfile.ZipFile(out, "w") as zf:
            for info in source.infolist():
                if info.filename in drop:
                    continue
                zf.writestr(info, replace.get(info.filename, source.read(info)))
        return self.post(
            f"/unzip/{folder_id}",
            data={
                "file": (BytesIO(out.getvalue()), "sync.zip"),
                "sync_deletions": "true",
            },
        )

    def test_tim_sync_deletes_documents_deleted_locally(self):
        self.login_test1()
        path = self.get_personal_item_path("sync-local-delete")
        for name in ("keep", "gone", "changed"):
            self.try_create_doc(f"{path}/{name}", initial_par=name)
        folder_id = self.folder_at(path).id
        archive = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        DocEntry.try_find_by_path(f"{path}/changed").document.add_paragraph(
            "changed in TIM"
        )

        result = self.tim_sync_upload(folder_id, archive, drop=("gone", "changed"))

        self.assertEqual(["gone"], result["deleted"])
        self.assertEqual(["changed"], [item["path"] for item in result["skipped"]])
        self.assertIsNone(DocEntry.find_by_path(f"{path}/gone"))
        self.assertIsNotNone(DocEntry.find_by_path(f"{path}/changed"))
        self.assertIsNotNone(DocEntry.find_by_path(f"{path}/keep"))

    def test_import_is_logged_as_made_by_the_user(self):
        """The changelog of a changed document tells who imported the ZIP."""
        self.login_test1()
        path = self.get_personal_item_path("sync-changer")
        self.try_create_doc(f"{path}/a", initial_par="old")
        folder_id = self.folder_at(path).id
        archive = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            text = zf.read("a").replace(b"old", b"new")
        self.tim_sync_upload(folder_id, archive, replace={"a": text})
        document = DocEntry.try_find_by_path(f"{path}/a").document
        self.assertIn("new", document.export_markdown())
        entry = document.get_changelog().entries[0]
        self.assertEqual("Modified", entry.op.op.value)
        self.assertEqual(self.test_user_1.get_personal_group().id, entry.group_id)

    def test_zip_upload_without_sync_deletions_deletes_nothing(self):
        self.login_test1()
        path = self.get_personal_item_path("upload-no-delete")
        self.try_create_doc(f"{path}/a", initial_par="a")
        self.try_create_doc(f"{path}/b", initial_par="b")
        folder_id = self.folder_at(path).id
        archive = zipfile.ZipFile(
            BytesIO(self.json_post(f"/zip/{folder_id}", {"exclude": ""}))
        )
        out = BytesIO()
        with zipfile.ZipFile(out, "w") as zf:
            for info in archive.infolist():
                if info.filename != "b":
                    zf.writestr(info, archive.read(info))
        result = self.post(
            f"/unzip/{folder_id}", data={"file": (BytesIO(out.getvalue()), "x.zip")}
        )
        self.assertEqual([], result["deleted"])
        self.assertIsNotNone(DocEntry.find_by_path(f"{path}/b"))

    def test_sync_deletions_keep_excluded_and_other_paths(self):
        """A document left out by the exclusion pattern (.timignore) is not
        deleted, and one with a path outside the folder loses only this one."""
        self.login_test1()
        path = self.get_personal_item_path("sync-delete-excluded")
        outside = self.get_personal_item_path("sync-delete-outside")
        for name in ("a", "ignored", "alias"):
            self.try_create_doc(f"{path}/{name}", initial_par=name)
        alias = DocEntry.find_by_path(f"{path}/alias")
        assert alias is not None
        self.json_put(f"/alias/{alias.id}/{outside}/alias")
        folder_id = self.folder_at(path).id
        archive = zipfile.ZipFile(
            BytesIO(self.json_post(f"/zip/{folder_id}", {"exclude": ""}))
        )
        metadata = json.loads(archive.read(".tim-metadata.json"))
        metadata["exclude"] = f"^{re.escape(path)}/ignored$"
        out = BytesIO()
        with zipfile.ZipFile(out, "w") as zf:
            for info in archive.infolist():
                if info.filename == ".tim-metadata.json":
                    zf.writestr(info, json.dumps(metadata))
                elif info.filename not in ("ignored", "alias"):
                    zf.writestr(info, archive.read(info))
        result = self.post(
            f"/unzip/{folder_id}",
            data={
                "file": (BytesIO(out.getvalue()), "x.zip"),
                "sync_deletions": "true",
            },
        )
        self.assertEqual(["alias"], result["deleted"])
        self.assertIsNotNone(DocEntry.find_by_path(f"{path}/ignored"))
        self.assertIsNone(DocEntry.find_by_path(f"{path}/alias"))
        kept = DocEntry.find_by_path(f"{outside}/alias")
        assert kept is not None
        self.assertEqual(alias.id, kept.id)

    def test_sync_that_would_delete_most_documents_deletes_nothing(self):
        """The deletion brake keeps the documents of a sync that would trash
        most of the folder, until the deletions are allowed."""
        self.login_test1()
        path = self.get_personal_item_path("sync-delete-brake")
        names = [f"d{i:02}" for i in range(14)]
        for name in names:
            self.try_create_doc(f"{path}/{name}", initial_par=name)
        folder_id = self.folder_at(path).id
        archive = zipfile.ZipFile(
            BytesIO(self.json_post(f"/zip/{folder_id}", {"exclude": ""}))
        )
        out = BytesIO()
        with zipfile.ZipFile(out, "w") as zf:
            for info in archive.infolist():
                if info.filename not in names[2:]:
                    zf.writestr(info, archive.read(info))

        def sync(**fields: str) -> dict:
            """Sync the ZIP of two documents with the folder.

            :param fields: More form fields.
            :return: The import result.
            """
            return self.post(
                f"/unzip/{folder_id}",
                data={
                    "file": (BytesIO(out.getvalue()), "x.zip"),
                    "sync_deletions": "true",
                    **fields,
                },
            )

        result = sync()
        self.assertEqual([], result["deleted"])
        self.assertEqual(names[2:], sorted(s["path"] for s in result["skipped"]))
        self.assertIn("12 of the 14", result["skipped"][0]["reason"])
        for name in names:
            self.assertIsNotNone(DocEntry.find_by_path(f"{path}/{name}"))
        result = sync(allow_deletions="true")
        self.assertEqual(names[2:], sorted(result["deleted"]))
        self.assertIsNone(DocEntry.find_by_path(f"{path}/{names[2]}"))

    def test_tim_sync_does_not_recreate_documents_deleted_in_tim(self):
        self.login_test1()
        path = self.get_personal_item_path("sync-tim-delete")
        for name in ("gone", "edited"):
            self.try_create_doc(f"{path}/{name}", initial_par=name)
        folder_id = self.folder_at(path).id
        archive = self.json_post(f"/zip/{folder_id}", {"exclude": ""})
        for name in ("gone", "edited"):
            self.json_delete(
                f"/documents/{DocEntry.try_find_by_path(f'{path}/{name}').id}"
            )
        edited = zipfile.ZipFile(BytesIO(archive)).read("edited").decode()

        result = self.tim_sync_upload(
            folder_id,
            archive,
            replace={"edited": (edited + "\n#- \nedited locally\n").encode()},
        )

        self.assertEqual(["gone"], result["not_recreated"])
        self.assertIsNone(DocEntry.find_by_path(f"{path}/gone"))
        doc = DocEntry.find_by_path(f"{path}/edited")
        assert doc is not None
        self.assertIn("edited locally", doc.document.export_markdown())

    def test_known_files(self):
        """TIM tells which files of a push it has with the same content."""
        import hashlib
        import json

        self.login_test1()
        dest = self.get_personal_item_path("push-known")
        folder = self.create_folder(dest)
        png = b"\x89PNG\r\n\x1a\n" + b"\0" * 16
        buf = BytesIO()
        with zipfile.ZipFile(buf, "w") as zf:
            zf.writestr("a", "![k](/images/%%docpath%%/kuva.png)\n")
            zf.writestr("kuva.png", png)
        buf.seek(0)
        self.post(f"/unzip/{folder['id']}", data={"file": (buf, "t.zip")})
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "files",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        files = [
            {"path": "kuva.png", "sha1": hashlib.sha1(png).hexdigest()},
            {"path": "muu.png", "sha1": hashlib.sha1(png).hexdigest()},
            {"path": "sub/kuva.png", "sha1": hashlib.sha1(png).hexdigest()},
            {"path": "vanha.png", "sha1": "0" * 40},
        ]
        result = self.post(
            "/api/zip-transfer/files",
            data={
                "username": "testuser1",
                "key": created["key"],
                "pin": "test",
                "folder": dest,
                "files": json.dumps(files),
            },
        )
        self.assertEqual(
            {
                "known": ["kuva.png"],
                "max_file_size": 20 * 1024 * 1024,
                "max_upload_size": 2 * 1024 * 1024 * 1024,
                "max_request_size": 50 * 1024 * 1024,
                "max_unpacked_size": 100 * 1024 * 1024,
                "documents": 1,
            },
            result,
        )
        self.post(
            "/api/zip-transfer/files",
            data={
                "username": "testuser1",
                "key": created["key"],
                "pin": "test",
                "folder": dest,
                "files": json.dumps([{"path": "../x.png", "sha1": "0" * 40}]),
            },
            expect_status=400,
        )

        def pull(local: list[dict]) -> set[str]:
            archive = self.post(
                "/api/zip-transfer/pull",
                data={
                    "username": "testuser1",
                    "key": created["key"],
                    "pin": "test",
                    "folder": dest,
                    "files": json.dumps(local),
                },
            )
            with zipfile.ZipFile(BytesIO(archive)) as pulled:
                return set(pulled.namelist())

        sha1 = hashlib.sha1(png).hexdigest()
        name = "local.files/a/kuva.png"
        self.assertIn(name, pull([]))
        # Also if the other side has it beside the document or in the folder of
        # another document.
        for path in (name, "kuva.png", "local.files/b/kuva.png"):
            with self.subTest(path=path):
                known = {"path": path, "sha1": sha1, "size": len(png)}
                self.assertNotIn(name, pull([known]))
                self.assertIn(name, pull([{**known, "size": 1}]))
        for path in ("muu.png", "sub/kuva.png"):
            with self.subTest(path=path):
                self.assertIn(
                    name, pull([{"path": path, "sha1": sha1, "size": len(png)}])
                )

    def test_sync_leaves_out_and_keeps_excluded_items(self):
        import json

        self.login_test1()
        dest = self.get_personal_item_path("push-exclude")
        self.create_folder(dest)
        self.try_create_doc(f"{dest}/public", initial_par="Public")
        self.try_create_doc(f"{dest}/secret", initial_par="Secret")
        self.create_folder(f"{dest}/drafts")
        self.try_create_doc(f"{dest}/drafts/d", initial_par="Draft")
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "exclude",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        root = self.folder_at(dest)
        assert root is not None
        exclude = "secret|drafts"
        data = self.json_post(f"/zip/{root.id}", {"exclude": exclude})
        with zipfile.ZipFile(BytesIO(data)) as zf:
            names = set(zf.namelist())
            metadata = json.loads(zf.read(".tim-metadata.json"))
        self.assertEqual(exclude, metadata["exclude"])
        self.assertIn("public", names)
        self.assertFalse({"secret", "drafts/d"} & names)

        def request(route: str, zip_data: bytes | None, **extra) -> set[str]:
            return self.transfer_names(created["key"], dest, route, zip_data, **extra)

        # The pattern of the metadata is sent with the pull and the sync.
        self.assertNotIn("secret", request("pull", None, exclude=exclude))
        self.assertIn("secret", request("pull", None))
        self.assertNotIn("secret", request("sync", data, exclude=exclude))
        # A forced push makes the folder like the ZIP, but keeps what the
        # ZIP left out on purpose.
        request("push", data, force="true")
        self.assertIsNotNone(DocEntry.find_by_path(f"{dest}/secret"))
        self.assertIsNotNone(DocEntry.find_by_path(f"{dest}/drafts/d"))
        self.assertIsNotNone(DocEntry.find_by_path(f"{dest}/public"))

    def test_timignore_items_stay_in_tim_and_out_of_a_pull(self):
        import json
        import tempfile
        from pathlib import Path

        from timApp.item import tim_sync

        self.login_test1()
        dest = self.get_personal_item_path("push-timignore")
        self.create_folder(dest)
        self.try_create_doc(f"{dest}/public", initial_par="Public")
        self.try_create_doc(f"{dest}/muistio", initial_par="Notes")
        self.try_create_doc(f"{dest}/other", initial_par="Other")
        self.create_folder(f"{dest}/luonnokset")
        self.try_create_doc(f"{dest}/luonnokset/d", initial_par="Draft")
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "timignore",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        with tempfile.TemporaryDirectory() as tmp:
            local = Path(tmp)
            (local / ".tim-metadata.json").write_text(
                json.dumps({"version": 1, "items": []}), encoding="utf-8"
            )
            (local / ".timignore").write_text(
                "/MUISTIO\nluonnokset/\n", encoding="utf-8"
            )
            (local / "public").write_text("#- \nPublic", encoding="utf-8")
            exclude = tim_sync.push_exclude(local, dest)
            assert exclude is not None
            data = tim_sync.build_push_zip(local, exclude=exclude)

        def request(route: str, zip_data: bytes | None) -> set[str]:
            return self.transfer_names(
                created["key"], dest, route, zip_data, exclude=exclude
            )

        names = request("pull", None)
        self.assertIn("public", names)
        self.assertFalse({"muistio", "luonnokset/d"} & names)
        # A forced push trashes what the local folder lacks, but not the
        # items that .timignore leaves out.
        self.post(
            "/api/zip-transfer/push",
            data={
                "username": "testuser1",
                "key": created["key"],
                "pin": "test",
                "folder": dest,
                "force": "true",
                "file": (BytesIO(data), "t.zip"),
            },
        )
        self.assertIsNone(DocEntry.find_by_path(f"{dest}/other"))
        self.assertIsNotNone(DocEntry.find_by_path(f"{dest}/muistio"))
        self.assertIsNotNone(DocEntry.find_by_path(f"{dest}/luonnokset/d"))
        self.assertIsNotNone(DocEntry.find_by_path(f"{dest}/public"))

    def test_sync_pushes_and_returns_the_pull(self):
        import hashlib
        import json

        self.login_test1()
        dest = self.get_personal_item_path("push-sync")
        self.create_folder(dest)
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "sync",
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        png = b"\x89PNG\r\n\x1a\n" + b"\0" * 16
        local = [
            {
                "path": "kuva.png",
                "sha1": hashlib.sha1(png).hexdigest(),
                "size": len(png),
            }
        ]
        buf = BytesIO()
        with zipfile.ZipFile(buf, "w") as zf:
            zf.writestr("a", "![k](/images/%%docpath%%/kuva.png)\n")
            zf.writestr("kuva.png", png)
        buf.seek(0)
        archive = self.post(
            "/api/zip-transfer/sync",
            data={
                "username": "testuser1",
                "key": created["key"],
                "pin": "test",
                "folder": dest,
                "files": json.dumps(local),
                "file": (buf, "t.zip"),
            },
        )
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            names = set(zf.namelist())
            result = json.loads(zf.read(".tim-push-result.json"))
            since = json.loads(zf.read(".tim-metadata.json"))["files_exported_at"]
        self.assertEqual(["a"], result["created_documents"])
        self.assertEqual(
            [{"path": "kuva.png", "document": "a"}], result["attached_files"]
        )
        self.assertIn("a", names)
        self.assertIn(".tim-metadata.json", names)
        # The local folder has the file, so the pull leaves it out.
        self.assertNotIn("kuva.png", names)

        # Another sync attaches a file after the first one got the files.
        uusi = b"\x89PNG\r\n\x1a\n" + b"\1" * 16
        buf = BytesIO()
        with zipfile.ZipFile(buf, "w") as zf:
            zf.writestr("a", "![k](/images/%%docpath%%/kuva.png)\n")
            zf.writestr("b", "![k](/images/%%docpath%%/uusi.png)\n")
            zf.writestr("uusi.png", uusi)
        buf.seek(0)
        self.post(
            "/api/zip-transfer/sync",
            data={
                "username": "testuser1",
                "key": created["key"],
                "pin": "test",
                "folder": dest,
                "files": json.dumps(local),
                "file": (buf, "t.zip"),
            },
        )
        # A fast sync sends only the document and gets no files, also when
        # the local side lists none; the file stays attached in TIM. It
        # tells the files attached after the first sync.
        buf = BytesIO()
        with zipfile.ZipFile(buf, "w") as zf:
            zf.writestr("a", "![k](/images/%%docpath%%/kuva.png)\n\nlisää\n")
        buf.seek(0)
        archive = self.post(
            "/api/zip-transfer/sync",
            data={
                "username": "testuser1",
                "key": created["key"],
                "pin": "test",
                "folder": dest,
                "fast": "true",
                "files_since": since,
                "file": (buf, "t.zip"),
            },
        )
        with zipfile.ZipFile(BytesIO(archive)) as zf:
            names = set(zf.namelist())
            result = json.loads(zf.read(".tim-push-result.json"))
            metadata = json.loads(zf.read(".tim-metadata.json"))
        self.assertEqual(["a"], result["updated_documents"])
        self.assertEqual([], result["attached_files"])
        self.assertEqual([], result["missing_files"])
        self.assertIn("a", names)
        self.assertFalse([n for n in names if n.endswith(".png")])
        self.assertNotIn(".tim-files.json", names)
        self.assertNotIn("left_out_files", metadata)
        self.assertNotIn("files_exported_at", metadata)
        self.assertEqual(
            [{"path": "local.files/b/uusi.png", "document": "b"}],
            result["new_files_in_tim"],
        )
        doc = DocEntry.find_by_path(f"{dest}/a")
        if doc is None:
            self.fail("The document is missing.")
        self.assertIn("lisää", doc.document.export_markdown())
        self.assertEqual(
            ["kuva.png"],
            [
                upload.filename
                for child in doc.block.children
                if (upload := UploadedFile.find_by_id(child.id)) is not None
            ],
        )


class TransferFilesTest(TimRouteTest):
    """Attachments of a transfer between two TIMs from the folder page."""

    def start_transfer(self, name: str, files: dict[str, bytes | str]) -> None:
        """Make a remote folder with files and an empty local folder.

        The remote TIM is this TIM over HTTP.

        :param name: Prefix of the folder names.
        :param files: Contents of the ZIP that is imported to the remote;
            none to leave the remote folder empty.
        """
        self.login_test1()
        self.remote = self.get_personal_item_path(f"{name}-remote")
        self.local = self.get_personal_item_path(f"{name}-local")
        self.create_folder(self.remote)
        self.create_folder(self.local)
        self.local_id = self.folder_at(self.local).id
        if files:
            self.add_files(self.remote, files)
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": name,
                "pin": "test",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]
        server, thread, self.data = ZipPushTest.start_remote(self.remote, key)

        def stop() -> None:
            """Stop the test server of the remote TIM."""
            server.shutdown()
            thread.join()
            server.server_close()

        self.addCleanup(stop)

    def add_files(self, path: str, files: dict[str, bytes | str]) -> None:
        """Import files to a folder as a ZIP.

        :param path: TIM path of the folder.
        :param files: Contents of the documents and files by name.
        """
        buffer = BytesIO()
        with zipfile.ZipFile(buffer, "w") as zf:
            for name, content in files.items():
                zf.writestr(name, content)
        buffer.seek(0)
        self.post(f"/unzip/{self.folder_at(path).id}", data={"file": (buffer, "t.zip")})

    def transfer(self, action: str = "", **extra: Any) -> Any:
        """Transfer the local folder and check that no temporary file stays.

        :param action: "" for a push, "/pull" or "/sync".
        :param extra: More fields of the request, such as force.
        :return: The result of the transfer.
        """
        with self.temp_config(
            {
                "ZIP_PUSH_ALLOW_HTTP": True,
                "ZIP_PUSH_ALLOWED_NETWORKS": ["127.0.0.1"],
                "ZIP_TRANSFER_MAX_FILE_SIZE": 1000,
            }
        ):
            result = self.json_post(
                f"/manage/zip-push/{self.local_id}{action}", {**self.data, **extra}
            )
        self.assertEqual([], list(transfer_storage().glob(".transfer-*")))
        return result

    @staticmethod
    def contents(path: str) -> dict[str, list[bytes]]:
        """Return the uploads of a document.

        :param path: TIM path of the document.
        :return: Contents by file name, the newest first.
        """
        result: dict[str, list[bytes]] = {}
        doc = DocEntry.try_find_by_path(path)
        for upload in UploadedFile.find_all_children(doc.block):
            result.setdefault(upload.filename, []).append(upload.data)
        return result

    @staticmethod
    def six_large_files() -> tuple[list[str], dict[str, bytes | str]]:
        """Make a document that refers to six files over the limit of one file.

        :return: Names of the files, and the contents of all by name.
        """
        names = [f"iso{i}.png" for i in range(6)]
        files: dict[str, bytes | str] = {
            "a": "".join(f"![k](/images/%%docpath%%/{n})\n" for n in names)
        }
        for i, name in enumerate(names):
            files[name] = bytes([i]) * 2000
        return names, files

    def check_large_file(self, result: dict[str, Any], path: str) -> None:
        """Check a forced transfer in which only iso.png was new.

        :param result: Import result.
        :param path: TIM path of the destination.
        """
        self.assertEqual([], result["skipped"])
        self.assertEqual([], result["missing_files"])
        self.assertEqual([], result["deleted"])
        self.assertEqual(
            [{"path": "local.files/a/iso.png", "document": "a"}],
            result["attached_files"],
        )
        self.assertEqual([b"i" * 5000], self.contents(f"{path}/a")["iso.png"])
        self.assertEqual(
            {"irrallinen.png": [b"irrallinen"]}, self.contents(f"{path}/files")
        )

    def check_only_first_file(
        self, result: dict[str, Any], path: str, names: list[str]
    ) -> None:
        """Check a transfer of six_large_files in which the first file came.

        :param result: Import result.
        :param path: TIM path of the destination.
        :param names: Names of the files.
        """
        self.assertEqual(["a"], result["created_documents"])
        self.assertEqual({"iso0.png": [bytes([0]) * 2000]}, self.contents(f"{path}/a"))
        self.assertEqual(
            [(f"local.files/a/{name}", "file") for name in names[1:]],
            [(s["path"], s["kind"]) for s in result["skipped"]],
        )

    def test_pull_fetches_only_the_files_that_are_needed(self):
        """Known files do not move, and those that do not fit come alone."""
        middle = {f"keski{i}.png": bytes([i]) * 900 for i in range(10)}
        names = [*middle, "iso.png"]
        self.start_transfer(
            "pull-files",
            {
                "a": "".join(f"![k](/images/%%docpath%%/{n})\n" for n in names),
                **middle,
                "iso.png": b"i" * 5000,
                "irrallinen.png": b"irrallinen",
            },
        )
        original_pull, original_fetch = RemoteTim.pull, RemoteTim.fetch_file
        sent: set[str] = set()
        fetched: list[int] = []

        def pull(remote, sink, *args, **kwargs):
            """Pull, and note the files that came in the ZIP.

            :param remote: The RemoteTim.
            :param sink: The file that gets the ZIP.
            :param args: The other arguments of RemoteTim.pull.
            :param kwargs: The keyword arguments of RemoteTim.pull.
            """
            original_pull(remote, sink, *args, **kwargs)
            with zipfile.ZipFile(sink) as zf:
                sent.clear()
                sent.update(n for n in zf.namelist() if n.endswith(".png"))

        def fetch(remote, file_id, sink, size):
            """Fetch a file alone, and note its size.

            :param remote: The RemoteTim.
            :param file_id: The id of the file.
            :param sink: The file that gets the content.
            :param size: The expected size.
            """
            fetched.append(size)
            original_fetch(remote, file_id, sink, size)

        with (
            patch("timApp.item.zip_push.MAX_UNCOMPRESSED_SIZE", 12000),
            patch.object(RemoteTim, "pull", autospec=True, side_effect=pull),
            patch.object(RemoteTim, "fetch_file", autospec=True, side_effect=fetch),
        ):
            # The files that do not fit in the ZIP are fetched alone, but
            # not the one that is too large by itself.
            result = self.transfer("/pull", force=True)
            self.assertIn("local.files/files/irrallinen.png", sent)
            self.assertGreater(len(sent), 2)
            self.assertGreater(len(fetched), 1)
            self.assertEqual({900}, set(fetched))
            self.assertEqual(11, len(sent) + len(fetched))
            self.assertEqual(
                [("local.files/a/iso.png", "file")],
                [(s["path"], s["kind"]) for s in result["skipped"]],
            )
            self.assertTrue(result["sync_state_saved"])
            self.assertEqual(
                {name: [data] for name, data in middle.items()},
                self.contents(f"{self.local}/a"),
            )

            # Only the large file moves now; the others are known.
            fetched.clear()
            result = self.transfer("/pull", force=True, large_files=True)
            self.assertEqual((set(), [5000]), (sent, fetched))
            self.check_large_file(result, self.local)

            # Nothing moves, also when a new document refers to a known file.
            fetched.clear()
            self.add_files(
                self.remote,
                {"b": "![k](/images/%%docpath%%/iso.png)\n", "iso.png": b"i" * 5000},
            )
            result = self.transfer("/pull", large_files=True)
            self.assertEqual((set(), []), (sent, fetched))
            self.assertEqual(
                [{"path": "local.files/b/iso.png", "document": "b"}],
                result["attached_files"],
            )
            self.assertEqual(
                {"iso.png": [b"i" * 5000]}, self.contents(f"{self.local}/b")
            )

    def test_failed_fetch_does_not_stop_a_pull(self):
        """Documents and the other files come, and the failures are told."""
        names, files = self.six_large_files()
        self.start_transfer("pull-fail", files)
        original_fetch = RemoteTim.fetch_file
        calls: list[int] = []

        def fetch(remote, file_id, sink, size):
            """Fetch the first file, and fail on the others after a part.

            :param remote: The RemoteTim.
            :param file_id: The id of the file.
            :param sink: The file that gets the content.
            :param size: The expected size.
            :raises RouteException: For every file but the first.
            """
            calls.append(file_id)
            if len(calls) > 1:
                sink.write(b"part")
                raise RouteException("Could not connect to remote TIM.")
            original_fetch(remote, file_id, sink, size)

        with patch.object(RemoteTim, "fetch_file", autospec=True, side_effect=fetch):
            result = self.transfer("/pull", large_files=True)
        # After three failures the rest are not tried.
        self.assertEqual(4, len(calls))
        self.check_only_first_file(result, self.local, names)
        self.assertTrue(
            all(
                s["reason"].endswith(": Could not connect to remote TIM.")
                for s in result["skipped"]
            )
        )

    def test_pulled_large_files_of_the_same_name(self):
        """Each document gets its own also when they are fetched alone."""
        reference = "![k](/images/%%docpath%%/iso.png)\n"
        self.start_transfer("pull-own", {"x": reference, "iso.png": b"x" * 2000})
        self.add_files(self.remote, {"y": reference, "iso.png": b"y" * 2000})
        result = self.transfer("/pull", large_files=True)
        self.assertEqual({"iso.png": [b"x" * 2000]}, self.contents(f"{self.local}/x"))
        self.assertEqual({"iso.png": [b"y" * 2000]}, self.contents(f"{self.local}/y"))
        self.assertEqual([], result["skipped"])

    def test_push_sends_only_the_files_that_are_needed(self):
        """Known files do not move, and those that do not fit go alone."""
        self.start_transfer("push-files", {})
        middle = {f"keski{i}.png": bytes([i]) * 900 for i in range(10)}
        names = [*middle, "iso.png"]
        self.add_files(
            self.local,
            {
                "a": "".join(f"![k](/images/%%docpath%%/{n})\n" for n in names),
                **middle,
                "iso.png": b"i" * 5000,
                "irrallinen.png": b"irrallinen",
            },
        )
        original_push, original_upload = RemoteTim.push, RemoteTim.upload_file
        in_zip: set[str] = set()
        uploaded: list[str] = []

        def push(remote, archive, **kwargs):
            """Note the files in the ZIP, and push it.

            :param remote: The RemoteTim.
            :param archive: The ZIP file.
            :param kwargs: The keyword arguments of RemoteTim.push.
            :return: The result of the push.
            """
            with zipfile.ZipFile(archive) as zf:
                in_zip.clear()
                in_zip.update(n for n in zf.namelist() if n.endswith(".png"))
            return original_push(remote, archive, **kwargs)

        def upload(remote, path, *args):
            """Note the file, and send it alone.

            :param remote: The RemoteTim.
            :param path: The path of the file.
            :param args: The other arguments of RemoteTim.upload_file.
            :return: The answer of the remote TIM.
            """
            uploaded.append(path)
            return original_upload(remote, path, *args)

        with (
            patch("timApp.item.zip_push.MAX_UNCOMPRESSED_SIZE", 12000),
            patch.object(RemoteTim, "push", autospec=True, side_effect=push),
            patch.object(RemoteTim, "upload_file", autospec=True, side_effect=upload),
        ):
            result = self.transfer(force=True)
            self.assertIn("local.files/files/irrallinen.png", in_zip)
            self.assertGreater(len(in_zip), 2)
            self.assertGreater(len(uploaded), 1)
            self.assertEqual(
                {
                    *(f"local.files/a/{name}" for name in middle),
                    "local.files/files/irrallinen.png",
                },
                in_zip.union(uploaded),
            )
            self.assertEqual(11, len(in_zip) + len(uploaded))
            # Only the file that did not go is told, and only once.
            self.assertEqual(
                [("local.files/a/iso.png", "file")],
                [(s["path"], s["kind"]) for s in result["skipped"]],
            )
            self.assertEqual([], result["missing_files"])
            self.assertEqual(11, len(result["attached_files"]))
            self.assertTrue(result["sync_state_saved"])
            self.assertEqual(
                {name: [data] for name, data in middle.items()},
                self.contents(f"{self.remote}/a"),
            )

            uploaded.clear()
            result = self.transfer(force=True, large_files=True)
            self.assertEqual((set(), ["local.files/a/iso.png"]), (in_zip, uploaded))
            self.check_large_file(result, self.remote)

            # Nothing moves, also when a new document refers to a known file
            # by its id.
            uploaded.clear()
            doc = DocEntry.try_find_by_path(f"{self.local}/a")
            image = UploadedFile.find_first_child(doc.block, "keski0.png")
            assert image is not None
            self.add_files(
                self.local,
                {
                    "b": "![k](/images/%%docpath%%/iso.png)\n",
                    "c": f"![k](/images/{image.id}/keski0.png)\n",
                    "iso.png": b"i" * 5000,
                },
            )
            result = self.transfer(large_files=True)
            self.assertEqual((set(), []), (in_zip, uploaded))
            self.assertEqual(
                [{"path": "local.files/b/iso.png", "document": "b"}],
                result["attached_files"],
            )
            self.assertEqual([], result["skipped"])

    def test_failed_upload_does_not_stop_a_push(self):
        """Documents and the other files go, and the failures are told."""
        self.start_transfer("push-fail", {})
        names, files = self.six_large_files()
        self.add_files(self.local, files)
        original_upload = RemoteTim.upload_file
        calls: list[str] = []

        def upload(remote, path, *args):
            """Send the first file, and fail on the others.

            :param remote: The RemoteTim.
            :param path: The path of the file.
            :param args: The other arguments of RemoteTim.upload_file.
            :return: The answer of the remote TIM.
            :raises RouteException: For every file but the first.
            """
            calls.append(path)
            if len(calls) > 1:
                raise RouteException("Could not connect to remote TIM.")
            return original_upload(remote, path, *args)

        with patch.object(RemoteTim, "upload_file", autospec=True, side_effect=upload):
            result = self.transfer(large_files=True)
        self.assertEqual([f"local.files/a/{name}" for name in names[:4]], calls)
        self.check_only_first_file(result, self.remote, names)
        self.assertEqual(names[1:], [m["path"] for m in result["missing_files"]])

    def test_pushed_large_files_of_the_same_name(self):
        """Each document gets its own also when they are sent alone, and a file
        that documents share goes to all of them."""
        self.start_transfer("push-own", {})
        reference = "![k](/images/%%docpath%%/iso.png)\n"
        for name in ("x", "y"):
            self.add_files(
                self.local, {name: reference, "iso.png": name.encode() * 2000}
            )
        shared = "![k](/images/%%docpath%%/yhteinen.png)\n"
        self.add_files(
            self.local, {"u": shared, "v": shared, "yhteinen.png": b"s" * 2000}
        )
        result = self.transfer(large_files=True)
        self.assertEqual([], result["skipped"])
        self.assertEqual([], result["missing_files"])
        self.assertEqual({"iso.png": [b"x" * 2000]}, self.contents(f"{self.remote}/x"))
        self.assertEqual({"iso.png": [b"y" * 2000]}, self.contents(f"{self.remote}/y"))
        for name in ("u", "v"):
            self.assertEqual(
                {"yhteinen.png": [b"s" * 2000]}, self.contents(f"{self.remote}/{name}")
            )

    def test_sync_moves_large_files_both_ways(self):
        """After a sync both folders have the files, and the next moves none."""
        reference = "![k](/images/%%docpath%%/{}.png)\n"
        self.start_transfer(
            "sync-files", {"r": reference.format("eta"), "eta.png": b"r" * 2000}
        )
        self.add_files(
            self.local, {"l": reference.format("oma"), "oma.png": b"l" * 2000}
        )
        result = self.transfer("/sync", large_files=True)
        self.assertEqual([], result["push"]["skipped"])
        self.assertEqual([], result["pull"]["skipped"])
        self.assertTrue(result["pull"]["sync_state_saved"])
        for path in (self.local, self.remote):
            with self.subTest(path=path):
                self.assertEqual({"eta.png": [b"r" * 2000]}, self.contents(f"{path}/r"))
                self.assertEqual({"oma.png": [b"l" * 2000]}, self.contents(f"{path}/l"))
        result = self.transfer("/sync", large_files=True)
        self.assertEqual([], result["push"]["attached_files"])
        self.assertEqual([], result["pull"]["attached_files"])
