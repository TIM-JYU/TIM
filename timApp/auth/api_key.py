"""Personal API key storage and verification."""

import base64
import binascii
import hashlib
import json
import os
import re
import secrets
import time
from dataclasses import dataclass
from datetime import datetime, timedelta
from typing import Callable
from urllib.parse import unquote, urlsplit

import requests
from flask import current_app
from flask_babel import gettext as _, lazy_gettext
from flask_babel.speaklater import LazyString  # type: ignore[import-untyped]
from sqlalchemy import (
    BigInteger,
    DateTime,
    ForeignKey,
    String,
    and_,
    func,
    or_,
    select,
    true,
    update,
)
from sqlalchemy.orm import Mapped, mapped_column

from timApp.document.viewcontext import ITEM_ROUTE_NAMES
from timApp.timdb.sqa import db
from timApp.user.user import User
from timApp.user.userutils import check_password_hash, create_password_hash
from timApp.util.utils import get_current_time

MAX_PIN_LENGTH = 128
MAX_KEY_NAME_LENGTH = 200
KEY_PREFIX_LENGTH = 5
MIN_AUTH_ATTEMPT_INTERVAL_SECONDS = 5
AUTH_SLOT_WAIT_SECONDS = 2.0
"""How long a request waits while another one is checked with the same key."""
ZIP_PUSH_SCOPE = "zip_push"
KEY_PATTERN = re.compile(r"([1-9][0-9]{0,9})[-_]([0-9A-F]{64})\Z")
TRANSFER_VERSION = 1
PREFIX_PATTERN = re.compile(r"[0-9A-F]{%d}\Z" % KEY_PREFIX_LENGTH)
# The cost is limited, as each step of it doubles the time of a check. TIM uses 12.
BCRYPT_PATTERN = re.compile(r"\$2[aby]\$1[0-4]\$[./A-Za-z0-9]{53}\Z")
MAX_TRANSFER_TEXT_LENGTH = 2000
MAX_TARGET_LENGTH = 1024
MAX_ORIGIN_LENGTH = 512
ORIGIN_STATUS_ROUTE = "/api/personal-key/status"
# How long a borrowed key uses the answer of its home TIM before asking again.
ORIGIN_CHECK_INTERVAL = timedelta(minutes=10)
ORIGIN_PATTERN = re.compile(r"https?://[A-Za-z0-9.-]+(:[0-9]{1,5})?\Z")


@dataclass(frozen=True)
class ApiKeyScope:
    """A use of personal API keys, which tells what its target is.

    A key has one scope and a target in it, such as a folder. The scope
    checks the target when a key is made and when it is used.
    """

    name: str
    """Stored in the key."""
    title: LazyString
    """Shown in the settings."""
    target_label: LazyString
    """Label of the target field in the settings."""
    target_help: LazyString
    """Help below the target field."""
    parse_target: Callable[[str], str]
    """Check the syntax of a target and normalize it; raises ValueError."""
    check_target: Callable[[User, str], None]
    """Check that the user may make a key for a parsed target, on this TIM;
    raises ValueError. A key copied from another TIM is not checked, because
    the target may not exist here yet."""
    allows: Callable[[str, str], bool]
    """Tell whether a key with a target may be used for a requested object."""


def folder_targets(target: str) -> list[str]:
    """Return the folders of a key's target.

    :param target: Target from _folder_target: folders separated by commas.
    :return: The folder paths; empty for an empty target.
    """
    return [p for p in target.split(",") if p]


def _folder_target(paths: str) -> str:
    """Return the folders of a key, separated by commas.

    A key may work in several folders, so that it need not be made for a
    folder above them all. TIM names cannot have commas.

    :param paths: Folder paths or addresses separated by commas.
    :return: The paths as given by _one_folder, without repeats.
    :raises ValueError: If a path is invalid or the paths are too long.
    """
    folders = list(dict.fromkeys(_one_folder(p) for p in paths.split(",")))
    target = ",".join(folders)
    if len(target) > MAX_TARGET_LENGTH:
        raise ValueError(_("Invalid folder for the API key."))
    return target


def _one_folder(path: str) -> str:
    """Return a folder path without surrounding slashes.

    A TIM address such as https://tim.jyu.fi/view/a/b gives a/b: the server
    and the route are left out, so the key works the same in every TIM.
    The route is left out also from view/a/b and /manage/a/b, because no
    top-level item may have a route as its name.

    :param path: Folder path or address, maybe with surrounding slashes.
    :return: The path.
    :raises ValueError: If the path is empty or has empty, dot or parent
        segments.
    """
    path = path.strip()
    if "://" in path:
        path = unquote(urlsplit(path).path)
    route, _slash, rest = path.strip("/").partition("/")
    if route in ITEM_ROUTE_NAMES:
        path = rest
    path = path.strip("/")
    if (
        not path
        or len(path) > MAX_TARGET_LENGTH
        or any(part in ("", ".", "..") for part in path.split("/"))
    ):
        raise ValueError(_("Invalid folder for the API key."))
    return path


def _check_folder_target(user: User, target: str) -> None:
    """Require existing folders that the user can see.

    More is not needed, as a key gives no rights that its owner does not have:
    pushing checks them for each document.

    :raises ValueError: If a folder is missing, is a document, or is not
        visible to the user.
    """
    from timApp.document.docentry import DocEntry
    from timApp.folder.folder import Folder

    for path in folder_targets(target):
        folder = Folder.find_by_path(path)
        if folder is None:
            # Say so only to a user who can see the document anyway.
            doc = DocEntry.find_by_path(path, try_translation=False)
            if doc is not None and user.has_view_access(doc):
                raise ValueError(
                    _(
                        "%(folder)s is a document, not a folder. Give the folder "
                        "that contains it, or move the document into a folder "
                        "of its own."
                    )
                    % {"folder": path}
                )
        if folder is None or not user.has_view_access(folder):
            raise ValueError(
                _("Folder %(folder)s not found, or you do not have access to it.")
                % {"folder": path}
            )


def in_folder_target(target: str, path: str) -> bool:
    """Tell whether a folder path is a folder of a key or under one.

    :param target: Target of the key, folders separated by commas; empty
        for a key made before keys had one, which is valid nowhere.
    :param path: Folder path without surrounding slashes.
    :return: True if the key may be used for the folder.
    """
    return any(
        path == folder or path.startswith(folder + "/")
        for folder in folder_targets(target)
    )


ZIP_PUSH = ApiKeyScope(
    name=ZIP_PUSH_SCOPE,
    title=lazy_gettext("ZIP synchronization"),
    target_label=lazy_gettext("Folder"),
    target_help=lazy_gettext(
        "The key works only in these folders and their subfolders. Separate "
        "several folders with commas. The key gives no more rights than you have "
        "in them. You can also paste the address of a folder."
    ),
    parse_target=_folder_target,
    check_target=_check_folder_target,
    allows=in_folder_target,
)
SCOPES: dict[str, ApiKeyScope] = {scope.name: scope for scope in (ZIP_PUSH,)}


def min_pin_length() -> int:
    """Return the minimum PIN length of new keys (API_KEY_MIN_PIN_LENGTH)."""
    return int(current_app.config.get("API_KEY_MIN_PIN_LENGTH", 6))


def _digest(username: str, secret: str, pin: str) -> str:
    """Return the value that is hashed with bcrypt for a key.

    The owner's username is included, so a key added to another user's
    account, even from an edited copy, never authenticates as that user.

    :param username: Key owner's TIM username.
    :param secret: Secret part of the key.
    :param pin: PIN of the key.
    :return: SHA-256 hex digest.
    """
    return hashlib.sha256(f"{username}:{secret}:{pin}".encode("utf-8")).hexdigest()


class ApiKeyDisabled(Exception):
    """A right key and PIN were given, but the owner has disabled the key."""


class PersonalApiKey(db.Model):
    """A user's named API key, storing only a prefix and a PIN-bound hash."""

    __tablename__ = "personal_api_key"

    id: Mapped[int] = mapped_column(BigInteger, primary_key=True)
    user_id: Mapped[int] = mapped_column(
        ForeignKey("useraccount.id", ondelete="CASCADE"), index=True
    )
    name: Mapped[str] = mapped_column(String(MAX_KEY_NAME_LENGTH))
    prefix: Mapped[str] = mapped_column(String(KEY_PREFIX_LENGTH))
    secret_hash: Mapped[str] = mapped_column(String(60))
    scope: Mapped[str] = mapped_column(String(40))
    # What the key may be used for in its scope, such as the folder of a ZIP
    # transfer key. For a folder a path and not an ID, because a key copied
    # to another TIM must work there too.
    target: Mapped[str] = mapped_column(String(MAX_TARGET_LENGTH))
    # The TIM where a borrowed key was made, such as https://tim.jyu.fi; None
    # for a key made here or copied without one. That TIM tells whether the
    # key is valid and its target, which is then kept in target; an empty
    # target means that the key was not valid there.
    origin: Mapped[str | None] = mapped_column(String(MAX_ORIGIN_LENGTH))
    # When the home TIM last answered.
    origin_checked: Mapped[datetime | None] = mapped_column(DateTime(timezone=True))
    last_auth_attempt: Mapped[datetime | None] = mapped_column(DateTime(timezone=True))
    # A disabled key is refused until its owner enables it again.
    enabled: Mapped[bool] = mapped_column(default=True, server_default=true())
    created: Mapped[datetime] = mapped_column(
        DateTime(timezone=True), default=get_current_time
    )


def create_api_key(
    user: User, name: str, pin: str, target: str, scope: str = ZIP_PUSH_SCOPE
) -> tuple[PersonalApiKey, str]:
    """Create and flush a ZIP-transfer key without committing the transaction.

    :param user: Owner of the key; the username is bound to the hash.
    :param name: Validated display name.
    :param pin: Validated PIN combined with the random secret for hashing.
    :param target: Target checked by the scope.
    :param scope: Name of the scope (see SCOPES).
    :return: The stored key record and the full key, which cannot be retrieved later.
    """
    secret = secrets.token_hex(32).upper()
    key = PersonalApiKey(
        user_id=user.id,
        name=name,
        prefix=secret[:KEY_PREFIX_LENGTH],
        secret_hash=create_password_hash(_digest(user.name, secret, pin)),
        scope=scope,
        target=target,
    )
    db.session.add(key)
    db.session.flush()
    return key, f"{key.id}_{secret}"


def export_api_key(key: PersonalApiKey, owner: str) -> str:
    """Return the text that adds the same key to another TIM.

    The text contains the name, the prefix and the PIN-bound hash, not the
    secret. Like the database row, it does not let anyone use the key, but
    it lets them test guesses of the PIN offline only if they also have the
    secret. The key keeps its PIN on the other TIM.

    The text starts with the key name and a colon, so that the user sees
    which key it is. The name there is only a label: the importer reads the
    name from the encoded part.

    :param key: Key to copy.
    :param owner: Username of the key owner, to which the hash is bound.
    :return: Text such as rec:eyJ2Ijox...
    """
    label = "_".join(key.name.replace(":", "").split()) or "key"
    data = {
        "v": TRANSFER_VERSION,
        "owner": owner,
        "name": key.name,
        "prefix": key.prefix,
        "hash": key.secret_hash,
        "scope": key.scope,
        "target": key.target,
        "origin": key.origin or own_origin(),
    }
    raw = json.dumps(data, ensure_ascii=False, separators=(",", ":")).encode()
    return f"{label}:" + base64.urlsafe_b64encode(raw).decode().rstrip("=")


def parse_exported_api_key(text: str) -> dict[str, str]:
    """Parse and validate a text made by export_api_key.

    :param text: Pasted text.
    :return: Dictionary with owner, name, prefix, hash, scope and target.
    :raises ValueError: If the text is not a valid exported key.
    """
    text = "".join(text.split())
    if len(text) > MAX_TRANSFER_TEXT_LENGTH or ":" not in text:
        raise ValueError("Not a TIM API key copied from another TIM.")
    # The label before the last colon is ignored; base64url has no colons.
    encoded = text.rsplit(":", 1)[1]
    try:
        data = json.loads(
            base64.urlsafe_b64decode(encoded + "=" * (-len(encoded) % 4)).decode()
        )
    except (binascii.Error, UnicodeDecodeError, json.JSONDecodeError) as e:
        raise ValueError("The copied API key is damaged.") from e
    if (
        not isinstance(data, dict)
        or data.get("v", TRANSFER_VERSION) != TRANSFER_VERSION
        or not all(
            isinstance(data.get(f), str) for f in ("owner", "name", "prefix", "hash")
        )
        or data.get("scope") not in SCOPES
        or not PREFIX_PATTERN.fullmatch(data["prefix"])
        or not BCRYPT_PATTERN.fullmatch(data["hash"])
    ):
        raise ValueError("The copied API key is damaged.")
    if not isinstance(data.get("target"), str) or not data["target"]:
        raise ValueError(
            "The copied API key has no target. Copy a key that was made with "
            "one, such as a folder."
        )
    data["target"] = SCOPES[data["scope"]].parse_target(data["target"])
    origin = data.get("origin", "")
    if not isinstance(origin, str) or (
        origin and not ORIGIN_PATTERN.fullmatch(origin.rstrip("/"))
    ):
        raise ValueError("The copied API key is damaged.")
    data["origin"] = origin.rstrip("/")
    return {
        k: data[k]
        for k in ("owner", "name", "prefix", "hash", "scope", "target", "origin")
    }


def import_api_key(user: User, name: str, data: dict[str, str]) -> PersonalApiKey:
    """Add a key copied from another TIM for its owner and flush it.

    The owner check only gives a clear error. The key would not work for
    another user anyway, because the hash is bound to the owner's username.

    :param user: Current user, who must have the owner's username.
    :param name: Validated display name.
    :param data: Key from parse_exported_api_key.
    :return: The stored key record.
    :raises ValueError: If the user is not the owner or already has this key.
    """
    if data["owner"] != user.name:
        raise ValueError(
            f"This key belongs to the user {data['owner']}; log in as that user "
            "to add it."
        )
    user_id = user.id
    exists = db.session.scalar(
        select(PersonalApiKey.id).filter_by(
            user_id=user_id, prefix=data["prefix"], secret_hash=data["hash"]
        )
    )
    if exists is not None:
        raise ValueError("You already have this API key.")
    home = data.get("origin") or ""
    # A key from this TIM or from an untrusted one is copied as before: it
    # is kept here as it is, with no origin.
    origin = (
        home if home and home != own_origin() and home in trusted_origins() else None
    )
    target = data["target"]
    checked = None
    if origin is not None:
        # The home TIM must know the key, so that a key text made up by
        # someone else is not accepted.
        status = fetch_origin_status(origin, data)
        if status is None:
            raise ValueError(
                f"Could not reach {origin}, where the key was made. Try again later."
            )
        if not status:
            raise ValueError(
                f"{origin}, where the key was made, does not have this key "
                "or it is disabled there."
            )
        target = status
        checked = get_current_time()
    key = PersonalApiKey(
        user_id=user_id,
        name=name,
        prefix=data["prefix"],
        secret_hash=data["hash"],
        scope=data["scope"],
        target=target,
        origin=origin,
        origin_checked=checked,
    )
    db.session.add(key)
    db.session.flush()
    return key


def own_origin() -> str:
    """Return the address of this TIM, as other TIMs know it (TIM_HOST)."""
    return str(current_app.config.get("TIM_HOST") or "").rstrip("/")


_trusted_cache: tuple[str, float, frozenset[str]] = ("", -1.0, frozenset())


def trusted_origins() -> frozenset[str]:
    """Return the TIMs whose keys are borrowed rather than copied.

    The file API_KEY_ORIGINS_FILE has one address per line, such as
    https://tim.jyu.fi; # starts a comment. It is read again when it
    changes, so that no restart is needed. Without the file, no TIM is
    trusted and keys are copied.

    :return: The addresses without a trailing slash.
    """
    global _trusted_cache
    path = current_app.config.get("API_KEY_ORIGINS_FILE") or os.path.join(
        current_app.config.get("FILES_PATH", "/tim_files"), "api_key_origins.txt"
    )
    try:
        mtime = os.stat(path).st_mtime
    except OSError:
        return frozenset()
    if _trusted_cache[:2] != (path, mtime):
        try:
            with open(path, encoding="utf-8") as f:
                lines = f.read().splitlines()
        except OSError:
            return frozenset()
        origins = frozenset(
            line.split("#", 1)[0].strip().rstrip("/")
            for line in lines
            if line.split("#", 1)[0].strip()
        )
        _trusted_cache = (path, mtime, origins)
    return _trusted_cache[2]


def key_status(owner: str, prefix: str, secret_hash: str, scope: str) -> str | None:
    """Return the target of a key made on this TIM, for a TIM that borrows it.

    Only keys made here are told; a key borrowed from elsewhere is not.

    :param owner: Username of the key owner.
    :param prefix: Prefix of the key.
    :param secret_hash: Stored hash of the key.
    :param scope: Scope of the key.
    :return: The target, or None if there is no such key or it is disabled.
    """
    return db.session.scalar(
        select(PersonalApiKey.target)
        .join(User, User.id == PersonalApiKey.user_id)
        .where(
            User.name == owner,
            PersonalApiKey.prefix == prefix,
            PersonalApiKey.secret_hash == secret_hash,
            PersonalApiKey.scope == scope,
            PersonalApiKey.origin.is_(None),
            PersonalApiKey.enabled,
        )
    )


def fetch_origin_status(origin: str, data: dict[str, str]) -> str | None:
    """Ask the home TIM of a borrowed key for its target.

    :param origin: Address of the home TIM.
    :param data: owner, prefix, hash and scope of the key.
    :return: The target; "" if the home TIM does not have the key or the key
        has no target there; None if the home TIM did not answer properly.
    """
    # Plain HTTP only where the configuration allows it, as in tests.
    # noinspection HttpUrlsUsage
    if origin.startswith("http://") and not current_app.config.get(
        "ZIP_PUSH_ALLOW_HTTP"
    ):
        return None
    try:
        response = requests.post(
            origin + ORIGIN_STATUS_ROUTE,
            json={k: data[k] for k in ("owner", "prefix", "hash", "scope")},
            timeout=(5, 10),
            allow_redirects=False,
        )
        if response.status_code != 200:
            return None
        target = response.json().get("target")
    except (requests.RequestException, ValueError, AttributeError):
        return None
    if target is None:
        return ""
    if not isinstance(target, str):
        return None
    try:
        return SCOPES[data["scope"]].parse_target(target) if target else ""
    except ValueError:
        return None


def borrowed_target(key: PersonalApiKey, owner: str) -> str:
    """Return the target of a borrowed key, asking its home TIM when needed.

    The answer is used for ORIGIN_CHECK_INTERVAL. If the home TIM does not
    answer, the last answer is used, for at most API_KEY_ORIGIN_GRACE_HOURS
    if that is set.

    :param key: Borrowed key.
    :param owner: Username of the key owner.
    :return: The target; "" if the key is not valid.
    """
    assert key.origin is not None
    if key.origin not in trusted_origins():
        return ""
    now = get_current_time()
    checked = key.origin_checked
    if checked is not None and now - checked < ORIGIN_CHECK_INTERVAL:
        return key.target
    status = fetch_origin_status(
        key.origin,
        {
            "owner": owner,
            "prefix": key.prefix,
            "hash": key.secret_hash,
            "scope": key.scope,
        },
    )
    if status is None:
        grace = current_app.config.get("API_KEY_ORIGIN_GRACE_HOURS")
        if grace is not None and (
            checked is None or now - checked > timedelta(hours=grace)
        ):
            return ""
        return key.target
    with db.engine.begin() as conn:
        conn.execute(
            update(PersonalApiKey)
            .where(PersonalApiKey.id == key.id)
            .values(target=status, origin_checked=now)
        )
    return status


def verify_api_key(
    username: str, presented_key: str, pin: str, scope: str
) -> tuple[int, str] | None:
    """Authenticate a key and reserve its attempt slot in a separate transaction.

    The key is found by the user, scope and prefix, not by the ID in the key:
    a key copied to another TIM has another ID there. If several keys of the
    user have the same prefix, each is checked. Attempts on matching keys are
    rate-limited even when the PIN is incorrect. The hash includes the
    username, so a key added to another user's account does not match.

    A right attempt frees its slot at once, so a request made at the same time
    with the same key, such as the progress query of a transfer, waits for it a
    moment. After a wrong attempt the slot stays reserved and the wait ends in vain.

    :param username: Key owner's TIM username.
    :param presented_key: Full key in ID-secret format.
    :param pin: PIN supplied with the key.
    :param scope: Required key scope.
    :return: Owner's user ID and the key's target on success, otherwise None.
    :raises ApiKeyDisabled: If the key and PIN are right but the key is
        disabled. Others are not told about the state of the key.
    """
    match = KEY_PATTERN.fullmatch(presented_key)
    if not match or len(pin) > MAX_PIN_LENGTH:
        return None
    secret = match[2]
    now = func.clock_timestamp()
    user_id = select(User.id).where(User.name == username).scalar_subquery()
    is_candidate = and_(
        PersonalApiKey.user_id == user_id,
        PersonalApiKey.scope == scope,
        PersonalApiKey.prefix == secret[:KEY_PREFIX_LENGTH],
    )
    give_up = time.monotonic() + AUTH_SLOT_WAIT_SECONDS
    while True:
        with db.engine.begin() as conn:
            rows = conn.execute(
                update(PersonalApiKey)
                .where(
                    is_candidate,
                    or_(
                        PersonalApiKey.last_auth_attempt.is_(None),
                        PersonalApiKey.last_auth_attempt
                        <= now - timedelta(seconds=MIN_AUTH_ATTEMPT_INTERVAL_SECONDS),
                    ),
                )
                .values(last_auth_attempt=now)
                .returning(
                    PersonalApiKey.id,
                    PersonalApiKey.user_id,
                    PersonalApiKey.secret_hash,
                    PersonalApiKey.target,
                    PersonalApiKey.origin,
                    PersonalApiKey.enabled,
                )
            ).all()
            if rows or time.monotonic() >= give_up:
                break
            if (
                conn.execute(select(PersonalApiKey.id).where(is_candidate)).first()
                is None
            ):
                return None
        time.sleep(0.05)
    digest = _digest(username, secret, pin)
    row = next((r for r in rows if check_password_hash(digest, r.secret_hash)), None)
    if row is None:
        return None
    user = db.session.get(User, row.user_id)
    if user is None or user.is_deleted:
        return None
    target = row.target
    if row.enabled and row.origin is not None:
        key = db.session.get(PersonalApiKey, row.id)
        assert key is not None
        db.session.refresh(key)
        target = borrowed_target(key, username)
        if not target:
            return None
    with db.engine.begin() as conn:
        conn.execute(
            update(PersonalApiKey)
            .where(PersonalApiKey.id == row.id)
            .values(last_auth_attempt=None)
        )
    if not row.enabled:
        raise ApiKeyDisabled()
    return row.user_id, target
