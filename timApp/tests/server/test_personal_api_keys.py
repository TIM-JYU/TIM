import hashlib
from datetime import timedelta

from timApp.auth.api_key import (
    MAX_KEY_NAME_LENGTH,
    MAX_PIN_LENGTH,
    MIN_PIN_LENGTH,
    PersonalApiKey,
    ZIP_PUSH_SCOPE,
    verify_api_key,
)
from timApp.tests.server.timroutetest import TimRouteTest
from timApp.timdb.sqa import db
from timApp.user.userutils import check_password_hash
from timApp.util.flask.requesthelper import get_request_message
from timApp.util.utils import get_current_time


class PersonalApiKeyTest(TimRouteTest):
    def test_api_key_request_body_is_not_logged(self):
        from timApp.tim_app import app

        with app.test_request_context(
            "/settings/personalApiKeys",
            method="POST",
            json={"name": "example", "pin": "secret-pin"},
        ):
            self.assertNotIn("secret-pin", get_request_message(include_body=True))

    def test_api_key_verification(self):
        self.login_test1()
        created = self.json_post(
            "/settings/personalApiKeys", {"name": "Transfer", "pin": "kissa"}
        )
        key = created["key"]
        key_id = created["id"]
        user_id = self.test_user_1.id
        self.assertIsNone(verify_api_key("testuser2", key, "kissa", ZIP_PUSH_SCOPE))
        self.assertIsNone(verify_api_key("testuser1", key, "kissa", "other"))
        self.assertIsNone(
            verify_api_key("testuser1", key + "A", "kissa", ZIP_PUSH_SCOPE)
        )
        self.assertIsNone(verify_api_key("testuser1", key, "wrong", ZIP_PUSH_SCOPE))
        self.assertIsNone(verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE))
        stored = db.session.get(PersonalApiKey, key_id)
        db.session.refresh(stored)
        stored.last_auth_attempt = get_current_time() - timedelta(seconds=6)
        db.session.commit()
        self.assertEqual(
            verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE), user_id
        )
        self.assertEqual(
            verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE), user_id
        )
        self.assertIsNone(verify_api_key("testuser1", key, "wrong", ZIP_PUSH_SCOPE))
        self.assertIsNone(verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE))
        self.delete(f"/settings/personalApiKeys/{key_id}")
        self.assertIsNone(verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE))

    def test_create_list_and_delete(self):
        self.get("/settings/personalApiKeys", expect_status=403)
        self.login_test1()
        data = self.get("/settings/personalApiKeys")
        self.assertEqual(data["keys"], [])
        self.assertEqual(data["minPinLength"], MIN_PIN_LENGTH)
        self.json_post(
            "/settings/personalApiKeys",
            {"name": " ", "pin": "1234"},
            expect_status=400,
        )
        self.json_post(
            "/settings/personalApiKeys",
            {"name": "Test", "pin": "123"},
            expect_status=400,
        )
        self.json_post(
            "/settings/personalApiKeys",
            {"name": "Test", "pin": "a" * (MAX_PIN_LENGTH + 1)},
            expect_status=400,
        )
        response = self.json_post(
            "/settings/personalApiKeys",
            {"name": " Test ", "pin": "kissa"},
            as_response=True,
        )
        self.assertEqual(response.headers["Cache-Control"], "no-store")
        created = response.get_json()
        key_id = created["id"]
        secret = created["key"].split("_", 1)[1]
        self.assertEqual(created["key"], f"{key_id}_{secret}")
        self.assertEqual(len(secret), 64)
        stored = db.session.get(PersonalApiKey, key_id)
        self.assertEqual(stored.prefix, secret[:5])
        self.assertTrue(
            check_password_hash(
                hashlib.sha256(f"{secret}:kissa".encode()).hexdigest(),
                stored.secret_hash,
            )
        )
        self.assertNotIn(secret, stored.secret_hash)
        self.assertFalse(
            check_password_hash(
                hashlib.sha256(f"{secret}:wrong".encode()).hexdigest(),
                stored.secret_hash,
            )
        )
        self.assertEqual(
            self.get("/settings/personalApiKeys")["keys"],
            [{"id": key_id, "name": "Test", "created": created["created"]}],
        )
        original_hash = stored.secret_hash
        self.json_put(
            f"/settings/personalApiKeys/{key_id}", {"name": " "}, expect_status=400
        )
        self.json_put(
            f"/settings/personalApiKeys/{key_id}",
            {"name": "x" * (MAX_KEY_NAME_LENGTH + 1)},
            expect_status=400,
        )
        self.login_test2()
        self.assertEqual(self.get("/settings/personalApiKeys")["keys"], [])
        self.json_put(
            f"/settings/personalApiKeys/{key_id}",
            {"name": "Other user's key"},
            expect_status=404,
        )
        self.delete(f"/settings/personalApiKeys/{key_id}", expect_status=404)
        self.login_test1()
        self.json_put(
            f"/settings/personalApiKeys/{key_id}",
            {"name": " Renamed "},
            expect_content={"name": "Renamed"},
        )
        self.assertEqual(
            self.get("/settings/personalApiKeys")["keys"],
            [{"id": key_id, "name": "Renamed", "created": created["created"]}],
        )
        stored = db.session.get(PersonalApiKey, key_id)
        self.assertEqual(stored.secret_hash, original_hash)
        self.assertEqual(stored.prefix, secret[:5])
        self.delete(f"/settings/personalApiKeys/{key_id}")
        self.assertEqual(self.get("/settings/personalApiKeys")["keys"], [])
