"""Personal API key storage and verification."""

import base64
import binascii
import hashlib
import json
import re
import secrets
from datetime import datetime, timedelta

from flask import current_app
from sqlalchemy import DateTime, ForeignKey, String, func, or_, select, update
from sqlalchemy.orm import Mapped, mapped_column

from timApp.timdb.sqa import db
from timApp.user.user import User
from timApp.user.userutils import check_password_hash, create_password_hash
from timApp.util.utils import get_current_time

MAX_PIN_LENGTH = 128
MAX_KEY_NAME_LENGTH = 200
KEY_PREFIX_LENGTH = 5
MIN_AUTH_ATTEMPT_INTERVAL_SECONDS = 5
ZIP_PUSH_SCOPE = "zip_push"
KEY_PATTERN = re.compile(r"([1-9][0-9]{0,9})[-_]([0-9A-F]{64})\Z")
TRANSFER_VERSION = 1
PREFIX_PATTERN = re.compile(r"[0-9A-F]{%d}\Z" % KEY_PREFIX_LENGTH)
BCRYPT_PATTERN = re.compile(r"\$2[aby]\$[0-9]{2}\$[./A-Za-z0-9]{53}\Z")
MAX_TRANSFER_TEXT_LENGTH = 2000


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


class PersonalApiKey(db.Model):
    """A user's named API key, storing only a prefix and a PIN-bound hash."""

    __tablename__ = "personal_api_key"

    id: Mapped[int] = mapped_column(primary_key=True)
    user_id: Mapped[int] = mapped_column(
        ForeignKey("useraccount.id", ondelete="CASCADE"), index=True
    )
    name: Mapped[str] = mapped_column(String(MAX_KEY_NAME_LENGTH))
    prefix: Mapped[str] = mapped_column(String(KEY_PREFIX_LENGTH))
    secret_hash: Mapped[str] = mapped_column(String(60))
    scope: Mapped[str] = mapped_column(String(40))
    last_auth_attempt: Mapped[datetime | None] = mapped_column(DateTime(timezone=True))
    created: Mapped[datetime] = mapped_column(
        DateTime(timezone=True), default=get_current_time
    )


def create_api_key(user: User, name: str, pin: str) -> tuple[PersonalApiKey, str]:
    """Create and flush a ZIP-transfer key without committing the transaction.

    :param user: Owner of the key; the username is bound to the hash.
    :param name: Validated display name.
    :param pin: Validated PIN combined with the random secret for hashing.
    :return: The stored key record and the full key, which cannot be retrieved later.
    """
    secret = secrets.token_hex(32).upper()
    key = PersonalApiKey(
        user_id=user.id,
        name=name,
        prefix=secret[:KEY_PREFIX_LENGTH],
        secret_hash=create_password_hash(_digest(user.name, secret, pin)),
        scope=ZIP_PUSH_SCOPE,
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
    }
    raw = json.dumps(data, ensure_ascii=False, separators=(",", ":")).encode()
    return f"{label}:" + base64.urlsafe_b64encode(raw).decode().rstrip("=")


def parse_exported_api_key(text: str) -> dict[str, str]:
    """Parse and validate a text made by export_api_key.

    :param text: Pasted text.
    :return: Dictionary with owner, name, prefix, hash and scope.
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
        or data.get("scope") != ZIP_PUSH_SCOPE
        or not PREFIX_PATTERN.fullmatch(data["prefix"])
        or not BCRYPT_PATTERN.fullmatch(data["hash"])
    ):
        raise ValueError("The copied API key is damaged.")
    return {k: data[k] for k in ("owner", "name", "prefix", "hash", "scope")}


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
    key = PersonalApiKey(
        user_id=user_id,
        name=name,
        prefix=data["prefix"],
        secret_hash=data["hash"],
        scope=data["scope"],
    )
    db.session.add(key)
    db.session.flush()
    return key


def verify_api_key(
    username: str, presented_key: str, pin: str, scope: str
) -> int | None:
    """Authenticate a key and reserve its attempt slot in a separate transaction.

    The key is found by the user, scope and prefix, not by the ID in the key:
    a key copied to another TIM has another ID there. If several keys of the
    user have the same prefix, each is checked. Attempts on matching keys are
    rate-limited even when the PIN is incorrect. The hash includes the
    username, so a key added to another user's account does not match.

    :param username: Key owner's TIM username.
    :param presented_key: Full key in ID-secret format.
    :param pin: PIN supplied with the key.
    :param scope: Required key scope.
    :return: Owner's user ID on success, otherwise None.
    """
    match = KEY_PATTERN.fullmatch(presented_key)
    if not match or len(pin) > MAX_PIN_LENGTH:
        return None
    secret = match[2]
    now = func.clock_timestamp()
    user_id = select(User.id).where(User.name == username).scalar_subquery()
    with db.engine.begin() as conn:
        rows = conn.execute(
            update(PersonalApiKey)
            .where(
                PersonalApiKey.user_id == user_id,
                PersonalApiKey.scope == scope,
                PersonalApiKey.prefix == secret[:KEY_PREFIX_LENGTH],
                or_(
                    PersonalApiKey.last_auth_attempt.is_(None),
                    PersonalApiKey.last_auth_attempt
                    <= now - timedelta(seconds=MIN_AUTH_ATTEMPT_INTERVAL_SECONDS),
                ),
            )
            .values(last_auth_attempt=now)
            .returning(
                PersonalApiKey.id, PersonalApiKey.user_id, PersonalApiKey.secret_hash
            )
        ).all()
    digest = _digest(username, secret, pin)
    row = next((r for r in rows if check_password_hash(digest, r.secret_hash)), None)
    if row is None:
        return None
    user = db.session.get(User, row.user_id)
    if user is None or user.is_deleted:
        return None
    with db.engine.begin() as conn:
        conn.execute(
            update(PersonalApiKey)
            .where(PersonalApiKey.id == row.id)
            .values(last_auth_attempt=None)
        )
    return row.user_id
