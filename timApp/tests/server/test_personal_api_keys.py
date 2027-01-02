import base64
import hashlib
import json
from concurrent.futures import ThreadPoolExecutor
from datetime import timedelta

from timApp.auth.api_key import (
    ApiKeyDisabled,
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
from timApp.tim_app import app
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

    def test_requests_at_the_same_time(self):
        """Requests with the same key at the same time wait for each other, as
        the progress query and the next request of tim_sync."""
        self.login_test1()
        key = self.json_post(
            "/settings/personalApiKeys",
            {
                "name": "same time",
                "pin": "kissa",
                "target": self.get_personal_item_path("").rstrip("/"),
            },
        )["key"]

        def verify(_number: int) -> bool:
            """Check the key in a thread of its own.

            :param _number: Not used.
            :return: Whether it was accepted.
            """
            with app.app_context():
                verified = verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE)
                return verified is not None

        with ThreadPoolExecutor(3) as pool:
            self.assertEqual([True] * 3, list(pool.map(verify, range(3))))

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
                    "subfolders. Separate several folders with commas. The key "
                    "gives no more rights than you have in them. You can also "
                    "paste the address of a folder.",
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
                    "origin": None,
                    "enabled": True,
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
                    "origin": None,
                    "enabled": True,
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
        # A hash whose check would take minutes or hours is not accepted.
        slow = {**data, "hash": data["hash"].replace("$12$", "$31$", 1)}
        self.assertNotEqual(data["hash"], slow["hash"])
        slow_text = base64.urlsafe_b64encode(json.dumps(slow).encode()).decode()
        self.json_post(
            "/settings/personalApiKeys/import",
            {"text": f"{label}:{slow_text.rstrip('=')}"},
            expect_status=400,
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

    def test_disabled_key_works_again_when_enabled(self):
        """A disabled key is refused, but told so only with the right PIN."""
        self.login_test1()
        target = self.get_personal_item_path("").rstrip("/")
        created = self.json_post(
            "/settings/personalApiKeys",
            {"name": "Loan", "pin": "kissa", "target": target},
        )
        key_id, key = created["id"], created["key"]
        url = f"/settings/personalApiKeys/{key_id}/enabled"

        def is_enabled() -> bool:
            """Return the state of the key in the list of keys."""
            keys = self.get("/settings/personalApiKeys")["keys"]
            return next(k["enabled"] for k in keys if k["id"] == key_id)

        def pull(pin: str, **expected):
            """Make a pull request with the key."""
            form = {"username": "testuser1", "key": key, "pin": pin, "folder": target}
            self.post("/api/zip-transfer/pull", data=form, **expected)

        self.assertTrue(is_enabled())
        # Only the owner may change the state.
        self.login_test2()
        self.json_put(url, {"enabled": False}, expect_status=404)
        self.login_test1()
        self.json_put(url, {"enabled": False}, expect_content={"enabled": False})
        self.assertFalse(is_enabled())
        # A right attempt frees its slot, so the next one need not wait.
        for _ in range(2):
            with self.assertRaises(ApiKeyDisabled):
                verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE)
        pull("kissa", expect_status=403, expect_contains="This API key is disabled.")
        self.json_put(url, {"enabled": True}, expect_content={"enabled": True})
        self.assertEqual(
            (self.test_user_1.id, target),
            verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE),
        )
        self.json_put(url, {"enabled": False})
        pull("wrong", expect_status=403, expect_contains="Invalid API credentials")
        self.delete(f"/settings/personalApiKeys/{key_id}")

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
        # Each folder must be visible to the user.
        self.json_post(
            "/settings/personalApiKeys",
            {"name": "k", "pin": "kissa", "target": f"{base}/a,users/test-user-2"},
            expect_status=400,
            expect_contains="users/test-user-2",
        )
        # A document is named as such, but only to those who can see it.
        self.try_create_doc(f"{base}/c/doc")
        self.json_post(
            "/settings/personalApiKeys",
            {"name": "k", "pin": "kissa", "target": f"{base}/c/doc"},
            expect_status=400,
            expect_content={
                "error": f"{base}/c/doc is a document, not a folder. Give the "
                "folder that contains it, or move the document into a folder of "
                "its own."
            },
        )
        self.login_test2()
        hidden = self.try_create_doc(self.get_personal_item_path("keyfolders/doc"))
        self.login_test1()
        self.json_post(
            "/settings/personalApiKeys",
            {"name": "k", "pin": "kissa", "target": hidden.path},
            expect_status=400,
            expect_contains="not found, or you do not have access",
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

        for folder in (f"{base}/a", f"{base}/a/sub", f"{base}/b"):
            with zipfile.ZipFile(BytesIO(self.pull_with(created, folder))) as zf:
                self.assertIn(".tim-metadata.json", zf.namelist())
        self.pull_with(
            created,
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
        self.pull_with(created, f"{base}/c")
        self.pull_with(created, f"{base}/a", expect_status=403)
        # Without a target only the name changes.
        self.json_put(
            url, {"name": "k3"}, expect_content={"name": "k3", "target": f"{base}/c"}
        )
        self.login_test2()
        self.json_put(url, {"name": "k", "target": f"{base}/a"}, expect_status=404)

    def pull_with(self, created: dict, folder: str, **kwargs):
        """Pull a folder with the key "kissa" that json_post created.

        A successful authentication resets the attempt time, so the last
        attempt is cleared first: the delay after a refused pull would
        refuse the next one.
        """
        stored = db.session.get(PersonalApiKey, created["id"])
        assert stored is not None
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

        for folder in (f"{base}/inside", f"{base}/inside/sub"):
            with zipfile.ZipFile(BytesIO(self.pull_with(created, folder))) as zf:
                self.assertIn(".tim-metadata.json", zf.namelist())
        for folder in (base, f"{base}/insider", "users"):
            self.pull_with(
                created,
                folder,
                expect_status=403,
                expect_contains=f"works only in the folder {base}/inside",
            )
        # A key made before keys had a folder works nowhere.
        stored = db.session.get(PersonalApiKey, created["id"])
        assert stored is not None
        stored.target = ""
        db.session.commit()
        self.pull_with(
            created,
            f"{base}/inside",
            expect_status=403,
            expect_contains="has no folder",
        )
        self.delete(f"/settings/personalApiKeys/{created['id']}")

    # Borrowed keys: a key copied from a trusted home TIM asks that TIM for
    # its folders. In the same class, so that the database is not set up
    # again while a session of a test above is open.

    HOME = "https://home.example"

    def use_origins_file(self):
        import os
        import tempfile

        handle, self.origins_file = tempfile.mkstemp(suffix=".txt")
        with os.fdopen(handle, "w", encoding="utf-8") as f:
            f.write(f"# trusted\n{self.HOME}/  # home TIM\n")
        app.config["API_KEY_ORIGINS_FILE"] = self.origins_file
        self.addCleanup(os.remove, self.origins_file)
        self.addCleanup(lambda: app.config.update(API_KEY_ORIGINS_FILE=None))

    def make_key(self) -> tuple[dict, str, dict]:
        """Make a key and return it, its copy text from HOME and its data."""
        self.use_origins_file()
        self.login_test1()
        root = self.get_personal_item_path("").rstrip("/")
        created = self.json_post(
            "/settings/personalApiKeys",
            {"name": "Exam", "pin": "kissa", "target": root},
        )
        text = self.get(f"/settings/personalApiKeys/{created['id']}/export")["text"]
        label, encoded = text.split(":", 1)
        data = json.loads(base64.urlsafe_b64decode(encoded + "=" * (-len(encoded) % 4)))
        self.assertEqual(app.config["TIM_HOST"].rstrip("/"), data["origin"])
        data["origin"] = self.HOME
        text = (
            label
            + ":"
            + base64.urlsafe_b64encode(json.dumps(data).encode()).decode().rstrip("=")
        )
        return created, text, data

    def test_status_of_a_key_made_here(self):
        created, _text, data = self.make_key()
        query = {k: data[k] for k in ("owner", "prefix", "hash", "scope")}
        self.json_post(
            "/api/personal-key/status",
            query,
            expect_content={"target": created["target"]},
        )
        self.json_post(
            "/api/personal-key/status",
            dict(query, owner="testuser2"),
            expect_content={"target": None},
        )
        self.json_post("/api/personal-key/status", {"owner": 1}, expect_status=400)
        # A disabled key is not valid for the TIMs that borrow it either.
        url = f"/settings/personalApiKeys/{created['id']}/enabled"
        for enabled, target in ((False, None), (True, created["target"])):
            self.json_put(url, {"enabled": enabled})
            self.json_post(
                "/api/personal-key/status", query, expect_content={"target": target}
            )
        self.delete(f"/settings/personalApiKeys/{created['id']}")
        self.json_post(
            "/api/personal-key/status", query, expect_content={"target": None}
        )

    def test_borrowed_key_follows_its_home_tim(self):
        from unittest.mock import patch

        created, text, _data = self.make_key()
        key, target = created["key"], created["target"]
        # Another TIM is simulated by deleting the key here.
        self.delete(f"/settings/personalApiKeys/{created['id']}")
        answers: list[str | None] = []

        def ask(origin, data):
            self.assertEqual(self.HOME, origin)
            self.assertEqual("testuser1", data["owner"])
            return answers.pop(0)

        with patch("timApp.auth.api_key.fetch_origin_status", side_effect=ask):
            # A key text that the home TIM does not know is refused.
            answers.append("")
            self.json_post(
                "/settings/personalApiKeys/import",
                {"text": text},
                expect_status=400,
                expect_contains="does not have this key",
            )
            answers.append(None)
            self.json_post(
                "/settings/personalApiKeys/import",
                {"text": text},
                expect_status=400,
                expect_contains="Could not reach",
            )
            answers.append(target)
            imported = self.json_post(
                "/settings/personalApiKeys/import", {"text": text}
            )
            self.assertEqual(self.HOME, imported["origin"])
            self.assertEqual(target, imported["target"])

            def verify():
                stored = db.session.get(PersonalApiKey, imported["id"])
                db.session.refresh(stored)
                stored.last_auth_attempt = None
                db.session.commit()
                return verify_api_key("testuser1", key, "kissa", ZIP_PUSH_SCOPE)

            def age(**delta):
                stored = db.session.get(PersonalApiKey, imported["id"])
                db.session.refresh(stored)
                stored.origin_checked = get_current_time() - timedelta(**delta)
                db.session.commit()

            # A recent answer is used without asking.
            self.assertEqual((self.test_user_1.id, target), verify())
            # Later the home TIM is asked; a changed target is kept.
            age(minutes=11)
            answers.append(f"{target}/sub")
            self.assertEqual((self.test_user_1.id, f"{target}/sub"), verify())
            # Without an answer the last one is used ...
            age(hours=30)
            answers.append(None)
            self.assertEqual((self.test_user_1.id, f"{target}/sub"), verify())
            # ... for at most API_KEY_ORIGIN_GRACE_HOURS if it is set.
            app.config["API_KEY_ORIGIN_GRACE_HOURS"] = 24
            try:
                answers.append(None)
                self.assertIsNone(verify())
            finally:
                app.config["API_KEY_ORIGIN_GRACE_HOURS"] = None
            # A key deleted on the home TIM stops working.
            answers.append("")
            self.assertIsNone(verify())
            self.assertEqual([], answers)
            # A recent "not valid" answer is used without asking.
            self.assertIsNone(verify())

        # Its folders are changed on the home TIM, its name here.
        url = f"/settings/personalApiKeys/{imported['id']}"
        self.json_put(url, {"name": "x", "target": target}, expect_status=400)
        self.json_put(
            url, {"name": "Lainattu"}, expect_content={"name": "Lainattu", "target": ""}
        )
        # A TIM that is no longer trusted is not asked.
        with open(self.origins_file, "w", encoding="utf-8") as f:
            f.write("https://other.example\n")
        import os

        os.utime(self.origins_file, (0, 0))
        age(hours=1)
        self.assertIsNone(verify())
        self.delete(url)

    def test_key_from_an_untrusted_tim_is_copied(self):
        from unittest.mock import patch

        created, text, _data = self.make_key()
        self.delete(f"/settings/personalApiKeys/{created['id']}")
        with open(self.origins_file, "w", encoding="utf-8") as f:
            f.write("")
        import os

        os.utime(self.origins_file, (1, 1))
        with patch("timApp.auth.api_key.fetch_origin_status") as ask:
            imported = self.json_post(
                "/settings/personalApiKeys/import", {"text": text}
            )
            ask.assert_not_called()
        self.assertIsNone(imported["origin"])
        self.assertEqual(
            (self.test_user_1.id, created["target"]),
            verify_api_key("testuser1", created["key"], "kissa", ZIP_PUSH_SCOPE),
        )
        self.delete(f"/settings/personalApiKeys/{imported['id']}")

    def test_answer_of_the_home_tim_is_checked(self):
        from unittest.mock import Mock, patch

        from timApp.auth.api_key import fetch_origin_status

        data = {"owner": "u", "prefix": "ABCDE", "hash": "h", "scope": ZIP_PUSH_SCOPE}
        with patch("timApp.auth.api_key.requests.post") as post:
            for status, body, expected in (
                (200, {"target": "a/b,c"}, "a/b,c"),
                (200, {"target": None}, ""),
                (200, {"target": "../x"}, None),
                (200, {"target": 1}, None),
                (200, ["x"], None),
                (500, {"target": "a"}, None),
            ):
                post.return_value = Mock(
                    status_code=status, json=Mock(return_value=body)
                )
                self.assertEqual(expected, fetch_origin_status(self.HOME, data), body)
            self.assertEqual(
                self.HOME + "/api/personal-key/status", post.call_args.args[0]
            )
            # Plain HTTP only where transfers may use it.
            post.reset_mock()
            self.assertIsNone(fetch_origin_status("http://home.example", data))
            post.assert_not_called()
