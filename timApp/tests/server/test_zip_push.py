from datetime import timedelta
from io import BytesIO
import threading
from unittest.mock import patch

from werkzeug.serving import make_server
from timApp.auth.api_key import PersonalApiKey
from timApp.document.docentry import DocEntry
from timApp.folder.folder import Folder
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.tim_app import app
from timApp.util.utils import get_current_time


class ZipPushTest(TimRouteTest):
    def test_local_http_push_end_to_end(self):
        self.login_test1()
        source = self.get_personal_item_path("http-source")
        dest = self.get_personal_item_path("http-destination")
        self.try_create_doc(f"{source}/doc", initial_par="End to end")
        self.create_folder(dest)
        folder = Folder.find_by_path(source)
        created = self.json_post(
            "/settings/personalApiKeys", {"name": "local", "pin": "test"}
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
                self.try_create_doc(f"{dest}/remote", initial_par="Return trip")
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
                    p.get_attr("zip_missing_par") == removed_id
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
        source_folder = Folder.find_by_path(source)
        archive = self.json_post(f"/zip/{source_folder.id}", {"exclude": ""})
        created = self.json_post(
            "/settings/personalApiKeys", {"name": "push", "pin": "test"}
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
        push("testuser1", key, "test", "does-not-exist", 404)
        unlock()
        push("testuser1", key, "test", other_dest, 403)

    def test_source_requires_manage_and_forwards_zip(self):
        self.login_test1()
        source = self.get_personal_item_path("push-origin")
        self.try_create_doc(f"{source}/doc", initial_par="contents")
        folder = Folder.find_by_path(source)
        data = {
            "url": "https://example.com",
            "folder": "some/destination",
            "username": "remote",
            "key": "key",
            "pin": "secret",
        }
        with patch(
            "timApp.item.zip_push.send_zip_push",
            return_value={"created_documents": ["doc"]},
        ) as send:
            response = self.json_post(f"/manage/zip-push/{folder.id}", data)
            self.assertEqual(response["created_documents"], ["doc"])
            self.assertTrue(send.call_args.args[5].startswith(b"PK"))
            self.login_test2()
            self.json_post(f"/manage/zip-push/{folder.id}", data, expect_status=403)
            self.assertEqual(send.call_count, 1)

    def test_api_without_browser_login_or_csrf_token(self):
        self.login_test1()
        source = self.get_personal_item_path("api-source")
        dest = self.get_personal_item_path("api-destination")
        self.try_create_doc(f"{source}/doc", initial_par="API test")
        self.create_folder(dest)
        folder = Folder.find_by_path(source)
        archive = self.json_post(f"/zip/{folder.id}", {"exclude": ""})
        key = self.json_post(
            "/settings/personalApiKeys", {"name": "api", "pin": "test"}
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

    def test_pull_requires_remote_manage_and_valid_credentials(self):
        self.login_test1()
        source = self.get_personal_item_path("pull-source")
        self.try_create_doc(f"{source}/doc", initial_par="Private")
        created = self.json_post(
            "/settings/personalApiKeys", {"name": "pull", "pin": "test"}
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
            self.assertEqual(pull("missing/folder").status_code, 404)
            unlock()
            result = pull(source)
            self.assertEqual(result.status_code, 200)
            self.assertEqual(result.mimetype, "application/zip")
            self.assertTrue(result.data.startswith(b"PK"))
            with client.session_transaction() as browser_session:
                self.assertFalse(browser_session.get("user_id"))

    def test_pull_checks_local_access_before_remote_request(self):
        self.login_test1()
        self.create_folder(self.get_personal_item_path("private-pull"))
        folder = Folder.find_by_path(self.get_personal_item_path("private-pull"))
        self.login_test2()
        with patch("timApp.item.zip_push.pull_zip") as pull:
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
