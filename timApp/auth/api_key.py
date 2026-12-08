"""Personal API key storage and verification."""

import hashlib
import re
import secrets
from datetime import datetime, timedelta

from sqlalchemy import DateTime, ForeignKey, String, func, or_, select, update
from sqlalchemy.orm import Mapped, mapped_column

from timApp.timdb.sqa import db
from timApp.user.user import User
from timApp.user.userutils import check_password_hash, create_password_hash
from timApp.util.utils import get_current_time

MIN_PIN_LENGTH = 4
MAX_PIN_LENGTH = 128
MAX_KEY_NAME_LENGTH = 200
KEY_PREFIX_LENGTH = 5
MIN_AUTH_ATTEMPT_INTERVAL_SECONDS = 5
ZIP_PUSH_SCOPE = "zip_push"
KEY_PATTERN = re.compile(r"([1-9][0-9]{0,9})[-_]([0-9A-F]{64})\Z")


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


def create_api_key(user_id: int, name: str, pin: str) -> tuple[PersonalApiKey, str]:
    """Create and flush a ZIP-transfer key without committing the transaction.

    :param user_id: Owner of the key.
    :param name: Validated display name.
    :param pin: Validated PIN combined with the random secret for hashing.
    :return: The stored key record and the full key, which cannot be retrieved later.
    """
    secret = secrets.token_hex(32).upper()
    digest = hashlib.sha256((secret + ":" + pin).encode("utf-8")).hexdigest()
    key = PersonalApiKey(
        user_id=user_id,
        name=name,
        prefix=secret[:KEY_PREFIX_LENGTH],
        secret_hash=create_password_hash(digest),
        scope=ZIP_PUSH_SCOPE,
    )
    db.session.add(key)
    db.session.flush()
    return key, f"{key.id}_{secret}"


def verify_api_key(
    username: str, presented_key: str, pin: str, scope: str
) -> int | None:
    """Authenticate a key and reserve its attempt slot in a separate transaction.

    Attempts matching the key ID, user, scope and prefix are rate-limited even
    when the PIN is incorrect.

    :param username: Key owner's TIM username.
    :param presented_key: Full key in ID-secret format.
    :param pin: PIN supplied with the key.
    :param scope: Required key scope.
    :return: Owner's user ID on success, otherwise None.
    """
    match = KEY_PATTERN.fullmatch(presented_key)
    if not match or len(pin) > MAX_PIN_LENGTH:
        return None
    key_id = int(match[1])
    if key_id > 2147483647:
        return None
    secret = match[2]
    now = func.clock_timestamp()
    user_id = select(User.id).where(User.name == username).scalar_subquery()
    with db.engine.begin() as conn:
        row = conn.execute(
            update(PersonalApiKey)
            .where(
                PersonalApiKey.id == key_id,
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
            .returning(PersonalApiKey.user_id, PersonalApiKey.secret_hash)
        ).first()
    if row is None:
        return None
    digest = hashlib.sha256((secret + ":" + pin).encode("utf-8")).hexdigest()
    if not check_password_hash(digest, row.secret_hash):
        return None
    user = db.session.get(User, row.user_id)
    if user is None or user.is_deleted:
        return None
    with db.engine.begin() as conn:
        conn.execute(
            update(PersonalApiKey)
            .where(PersonalApiKey.id == key_id)
            .values(last_auth_attempt=None)
        )
    return row.user_id
