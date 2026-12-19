import base64
import hashlib
import json
from datetime import timedelta

from timApp.auth.api_key import (
    MAX_KEY_NAME_LENGTH,
    MAX_PIN_LENGTH,
    PersonalApiKey,
    SCOPES,
    ZIP_PUSH_SCOPE,
    create_api_key,
    parse_exported_api_key,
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
            "/settings/personalApiKeys",
            {
                "name": "Transfer",
                "pin": "kissa",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        key = created["key"]
        key_id = created["id"]
        user_id = self.test_user_1.id
        root = self.get_personal_item_path("").rstrip("/")
        self.assertEqual(root, created["target"])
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
            verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE),
            (user_id, root),
        )
        self.assertEqual(
            verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE),
            (user_id, root),
        )
        self.assertIsNone(verify_api_key("testuser1", key, "wrong", ZIP_PUSH_SCOPE))
        self.assertIsNone(verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE))
        self.delete(f"/settings/personalApiKeys/{key_id}")
        self.assertIsNone(verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE))

    def test_folder_target_from_address(self):
        parse = SCOPES[ZIP_PUSH_SCOPE].parse_target
        for given in (
            "kurssit/uinti",
            "/kurssit/uinti/",
            "http://localhost/view/kurssit/uinti",
            "https://tim.jyu.fi/manage/kurssit/uinti?x=1#y",
            "https://tim.jyu.fi/kurssit/uinti",
            "/teacher/kurssit/uinti",
            "view/kurssit/uinti",
        ):
            self.assertEqual(parse(given), "kurssit/uinti", given)
        self.assertEqual(parse("http://x/view/%C3%A4"), "\u00e4")
        for bad in ("http://localhost/view/", "http://localhost/view/a/../b", "manage"):
            with self.assertRaises(ValueError):
                parse(bad)
        self.login_test1()
        root = self.get_personal_item_path("").rstrip("/")
        created = self.json_post(
            "/settings/personalApiKeys",
            {"name": "Url", "pin": "kissa", "target": f"http://localhost/view/{root}"},
        )
        self.assertEqual(created["target"], root)

    def test_create_list_and_delete(self):
        self.get("/settings/personalApiKeys", expect_status=403)
        self.login_test1()
        data = self.get("/settings/personalApiKeys")
        self.assertEqual(data["keys"], [])
        root = self.get_personal_item_path("").rstrip("/")
        # A key needs a folder that the user can manage.
        for bad in ("", "/", "users/../x", "users/test-user-2", "no/such/folder"):
            self.json_post(
                "/settings/personalApiKeys",
                {"name": "Test", "pin": "kissa", "target": bad},
                expect_status=400,
            )
        self.json_post(
            "/settings/personalApiKeys",
            {"name": "Test", "pin": "kissa", "target": root, "scope": "other"},
            expect_status=400,
        )
        # Each use of keys tells what its target is.
        self.assertEqual(
            [
                {
                    "name": "zip_push",
                    "title": "ZIP synchronization",
                    "targetLabel": "Folder",
                    "targetHelp": "The key works only in these folders and their "
                    "subfolders. Separate several folders with commas. You need "
                    "manage access to each folder. You can also paste the "
                    "address of a folder.",
                }
            ],
            data["scopes"],
        )
        # testconfig.py sets API_KEY_MIN_PIN_LENGTH; the default is 6.
        self.assertEqual(data["minPinLength"], 4)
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
            {"name": " Test ", "pin": "kissa", "target": f"/{root}/"},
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
                hashlib.sha256(f"testuser1:{secret}:kissa".encode()).hexdigest(),
                stored.secret_hash,
            )
        )
        self.assertNotIn(secret, stored.secret_hash)
        self.assertFalse(
            check_password_hash(
                hashlib.sha256(f"testuser1:{secret}:wrong".encode()).hexdigest(),
                stored.secret_hash,
            )
        )
        self.assertEqual(
            self.get("/settings/personalApiKeys")["keys"],
            [
                {
                    "id": key_id,
                    "name": "Test",
                    "prefix": secret[:5],
                    "created": created["created"],
                    "scope": "zip_push",
                    "target": root,
                }
            ],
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
            expect_content={"name": "Renamed", "target": root},
        )
        self.assertEqual(
            self.get("/settings/personalApiKeys")["keys"],
            [
                {
                    "id": key_id,
                    "name": "Renamed",
                    "prefix": secret[:5],
                    "created": created["created"],
                    "scope": "zip_push",
                    "target": root,
                }
            ],
        )
        stored = db.session.get(PersonalApiKey, key_id)
        self.assertEqual(stored.secret_hash, original_hash)
        self.assertEqual(stored.prefix, secret[:5])
        self.delete(f"/settings/personalApiKeys/{key_id}")
        self.assertEqual(self.get("/settings/personalApiKeys")["keys"], [])

    def test_copy_key_to_another_tim(self):
        """A copied key works with the same secret and PIN but another ID."""
        self.login_test1()
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "Exam",
                "pin": "kissa",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )
        key, key_id = created["key"], created["id"]
        response = self.get(
            f"/settings/personalApiKeys/{key_id}/export", as_response=True
        )
        self.assertEqual(response.headers["Cache-Control"], "no-store")
        text = response.get_json()["text"]
        self.assertTrue(text.startswith("Exam:"))
        self.assertNotIn(key.split("_", 1)[1], text)

        self.login_test2()
        self.get(f"/settings/personalApiKeys/{key_id}/export", expect_status=404)
        self.json_post(
            "/settings/personalApiKeys/import",
            {"text": text[:-4]},
            expect_status=400,
        )
        self.json_post(
            "/settings/personalApiKeys/import",
            {"text": "something else"},
            expect_status=400,
        )
        # Another user cannot add the key ...
        self.json_post(
            "/settings/personalApiKeys/import",
            {"text": text},
            expect_status=400,
            expect_content={
                "error": "This key belongs to the user testuser1; log in as that "
                "user to add it."
            },
        )
        # ... and an edited copy is accepted but does not work for them,
        # because the hash is bound to the owner's username.
        label, encoded = text.split(":", 1)
        data = json.loads(base64.urlsafe_b64decode(encoded + "=" * (-len(encoded) % 4)))
        data["owner"] = "testuser2"
        forged = (
            label
            + ":"
            + base64.urlsafe_b64encode(json.dumps(data).encode()).decode().rstrip("=")
        )
        stolen = self.json_post("/settings/personalApiKeys/import", {"text": forged})
        self.assertIsNone(verify_api_key("testuser2", key, "kissa", ZIP_PUSH_SCOPE))
        self.delete(f"/settings/personalApiKeys/{stolen['id']}")

        # Another TIM is simulated by deleting the key and adding the copy.
        self.login_test1()
        self.delete(f"/settings/personalApiKeys/{key_id}")
        imported = self.json_post(
            "/settings/personalApiKeys/import", {"text": f" {text}\n"}
        )
        self.assertEqual("Exam", imported["name"])
        self.assertEqual(key.split("_", 1)[1][:5], imported["prefix"])
        self.assertNotEqual(key_id, imported["id"])
        self.json_post(
            "/settings/personalApiKeys/import", {"text": text}, expect_status=400
        )
        self.assertEqual(
            (self.test_user_1.id, created["target"]),
            verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE),
        )
        self.assertEqual(created["target"], imported["target"])
        self.delete(f"/settings/personalApiKeys/{imported['id']}")
        self.assertIsNone(verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE))

        # The label is only for the user; the name comes from the encoded part.
        relabeled = self.json_post(
            "/settings/personalApiKeys/import",
            {"text": "anything" + text[len("Exam") :]},
        )
        self.assertEqual("Exam", relabeled["name"])
        self.delete(f"/settings/personalApiKeys/{relabeled['id']}")
        renamed = self.json_post(
            "/settings/personalApiKeys/import", {"text": text, "name": " Copy "}
        )
        self.assertEqual("Copy", renamed["name"])
        self.delete(f"/settings/personalApiKeys/{renamed['id']}")

    def test_keys_with_the_same_prefix_are_all_checked(self):
        self.login_test1()
        user_id = self.test_user_1.id
        first, first_key = create_api_key(self.test_user_1, "first", "kissa", "a")
        second, _ = create_api_key(self.test_user_1, "second", "koira", "a")
        second.prefix = first.prefix
        db.session.commit()
        self.assertEqual(
            (user_id, "a"),
            verify_api_key("testuser1", first_key, "kissa", ZIP_PUSH_SCOPE),
        )
        self.assertIsNone(
            verify_api_key("testuser1", first_key, "koira", ZIP_PUSH_SCOPE)
        )
        for key in (first, second):
            db.session.delete(key)
        db.session.commit()

    def test_export_label_is_one_word(self):
        self.login_test1()
        key, _ = create_api_key(self.test_user_1, "my exam: room 2", "kissa", "a")
        db.session.commit()
        text = self.get(f"/settings/personalApiKeys/{key.id}/export")["text"]
        self.assertTrue(text.startswith("my_exam_room_2:"), text)
        self.assertEqual("my exam: room 2", parse_exported_api_key(text)["name"])
        db.session.delete(key)
        db.session.commit()

    def test_copy_without_a_root_is_refused(self):
        self.login_test1()
        key, _ = create_api_key(self.test_user_1, "old", "kissa", "a")
        db.session.commit()
        text = self.get(f"/settings/personalApiKeys/{key.id}/export")["text"]
        self.assertEqual("a", parse_exported_api_key(text)["target"])
        label, encoded = text.split(":", 1)
        data = json.loads(base64.urlsafe_b64decode(encoded + "=" * (-len(encoded) % 4)))
        del data["target"]
        old = (
            label
            + ":"
            + base64.urlsafe_b64encode(json.dumps(data).encode()).decode().rstrip("=")
        )
        self.json_post(
            "/settings/personalApiKeys/import",
            {"text": old},
            expect_status=400,
            expect_contains="has no target",
        )
        db.session.delete(key)
        db.session.commit()

    def test_key_with_several_folders_that_are_edited(self):
        """A key works in each of its folders, which its owner can change."""
        from io import BytesIO
        import zipfile

        self.login_test1()
        base = self.get_personal_item_path("keyfolders")
        for name in ("a/sub", "b", "c"):
            self.create_folder(f"{base}/{name}")
        parse = SCOPES[ZIP_PUSH_SCOPE].parse_target
        self.assertEqual("x/y,z", parse(" x/y , http://localhost/view/z,/x/y/ "))
        for bad in ("a,,b", "a,", ",a"):
            with self.assertRaises(ValueError):
                parse(bad)
        # Each folder needs manage access.
        self.json_post(
            "/settings/personalApiKeys",
            {"name": "k", "pin": "kissa", "target": f"{base}/a,users/test-user-2"},
            expect_status=400,
            expect_contains="users/test-user-2",
        )
        created = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "k",
                "pin": "kissa",
                "target": f"{base}/a, http://localhost/view/{base}/b",
            },
        )
        self.assertEqual(f"{base}/a,{base}/b", created["target"])

        def pull(folder: str, **kwargs):
            stored = db.session.get(PersonalApiKey, created["id"])
            db.session.refresh(stored)
            stored.last_auth_attempt = None
            db.session.commit()
            return self.post(
                "/api/zip-transfer/pull",
                data={
                    "username": "testuser1",
                    "key": created["key"],
                    "pin": "kissa",
                    "folder": folder,
                },
                **kwargs,
            )

        for folder in (f"{base}/a", f"{base}/a/sub", f"{base}/b"):
            with zipfile.ZipFile(BytesIO(pull(folder))) as zf:
                self.assertIn(".tim-metadata.json", zf.namelist())
        pull(
            f"{base}/c",
            expect_status=403,
            expect_contains=f"works only in the folder {base}/a, {base}/b and",
        )

        url = f"/settings/personalApiKeys/{created['id']}"
        for bad in ("", "users/test-user-2", f"{base}/c,no/such"):
            self.json_put(url, {"name": "k", "target": bad}, expect_status=400)
        self.json_put(
            url,
            {"name": "k2", "target": f"{base}/c"},
            expect_content={"name": "k2", "target": f"{base}/c"},
        )
        pull(f"{base}/c")
        pull(f"{base}/a", expect_status=403)
        # Without a target only the name changes.
        self.json_put(
            url, {"name": "k3"}, expect_content={"name": "k3", "target": f"{base}/c"}
        )
        self.login_test2()
        self.json_put(url, {"name": "k", "target": f"{base}/a"}, expect_status=404)

    def test_key_works_only_in_its_root(self):
        """A transfer outside the key's folder is refused before anything else."""
        from io import BytesIO
        import zipfile

        self.login_test1()
        base = self.get_personal_item_path("keyroot")
        self.create_folder(f"{base}/inside/sub")
        self.create_folder(f"{base}/insider")
        created = self.json_post(
            "/settings/personalApiKeys",
            {"name": "root", "pin": "kissa", "target": f"{base}/inside"},
        )

        def pull(folder: str, **kwargs):
            # A successful authentication resets the attempt time.
            stored = db.session.get(PersonalApiKey, created["id"])
            db.session.refresh(stored)
            stored.last_auth_attempt = None
            db.session.commit()
            return self.post(
                "/api/zip-transfer/pull",
                data={
                    "username": "testuser1",
                    "key": created["key"],
                    "pin": "kissa",
                    "folder": folder,
                },
                **kwargs,
            )

        for folder in (f"{base}/inside", f"{base}/inside/sub"):
            with zipfile.ZipFile(BytesIO(pull(folder))) as zf:
                self.assertIn(".tim-metadata.json", zf.namelist())
        for folder in (base, f"{base}/insider", "users"):
            pull(
                folder,
                expect_status=403,
                expect_contains=f"works only in the folder {base}/inside",
            )
        # A key made before keys had a folder works nowhere.
        stored = db.session.get(PersonalApiKey, created["id"])
        stored.target = ""
        db.session.commit()
        pull(f"{base}/inside", expect_status=403, expect_contains="has no folder")
        self.delete(f"/settings/personalApiKeys/{created['id']}")
