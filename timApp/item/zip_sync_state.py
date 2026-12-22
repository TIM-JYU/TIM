"""When a local folder and a remote TIM folder were last the same.

The manage page ZIP transfer uses these times as the Base of its 3-way
merge: each side finds the Base of a document from its own version history
by the document's path and the time on its own clock. So no document IDs of
the other TIM are needed.

The items that the last sync skipped, such as documents with errors in
their structure, were not the same then; they are merged again in the next
sync instead of being taken as unchanged.
"""

import json
from datetime import datetime

from sqlalchemy import (
    BigInteger,
    DateTime,
    ForeignKey,
    String,
    Text,
    UniqueConstraint,
    select,
)
from sqlalchemy.orm import Mapped, mapped_column

from timApp.timdb.sqa import db

MAX_URL_LENGTH = 2048
MAX_REMOTE_FOLDER_LENGTH = 1024


class ZipSyncState(db.Model):
    """The last time a local folder and a remote folder had the same content."""

    __tablename__ = "zip_sync_state"
    __table_args__ = (UniqueConstraint("folder_id", "url", "remote_folder"),)

    id: Mapped[int] = mapped_column(BigInteger, primary_key=True)
    folder_id: Mapped[int] = mapped_column(
        ForeignKey("block.id", ondelete="CASCADE"), index=True
    )
    url: Mapped[str] = mapped_column(String(MAX_URL_LENGTH))
    remote_folder: Mapped[str] = mapped_column(String(MAX_REMOTE_FOLDER_LENGTH))
    local_synced_at: Mapped[datetime] = mapped_column(DateTime(timezone=True))
    remote_synced_at: Mapped[datetime] = mapped_column(DateTime(timezone=True))
    # JSON list of the paths, relative to the folders, that the sync skipped.
    skipped: Mapped[str | None] = mapped_column(Text, nullable=True)

    @property
    def skipped_paths(self) -> set[str]:
        """Return the paths that the last sync skipped.

        :return: Paths relative to the folders.
        """
        try:
            paths = json.loads(self.skipped or "[]")
        except json.JSONDecodeError:
            return set()
        return (
            {p for p in paths if isinstance(p, str)}
            if isinstance(paths, list)
            else set()
        )


def normalize_remote_url(url: str) -> str:
    """Return the form of a remote TIM origin used to look up its sync state.

    :param url: Remote TIM origin as given by the user.
    :return: The origin without surrounding spaces and trailing slashes, in
        lower case.
    """
    return url.strip().rstrip("/").lower()


def find_sync_state(
    folder_id: int, url: str, remote_folder: str
) -> ZipSyncState | None:
    """Find the sync state of a local folder and a remote folder.

    :param folder_id: Local folder ID.
    :param url: Remote TIM origin.
    :param remote_folder: Remote folder path.
    :return: The state, or None if the folders have not been synced.
    """
    return db.session.scalars(
        select(ZipSyncState).filter_by(
            folder_id=folder_id,
            url=normalize_remote_url(url),
            remote_folder=remote_folder.strip("/"),
        )
    ).first()


def save_sync_state(
    folder_id: int,
    url: str,
    remote_folder: str,
    local_synced_at: datetime,
    remote_synced_at: datetime,
    skipped: set[str] | None = None,
) -> None:
    """Record that the folders had the same content at the given times.

    Commits the session.

    :param folder_id: Local folder ID.
    :param url: Remote TIM origin.
    :param remote_folder: Remote folder path.
    :param local_synced_at: The time on the local TIM's clock.
    :param remote_synced_at: The time on the remote TIM's clock.
    :param skipped: Paths that the sync skipped, which were not the same.
    """
    state = find_sync_state(folder_id, url, remote_folder)
    if state is None:
        state = ZipSyncState(
            folder_id=folder_id,
            url=normalize_remote_url(url),
            remote_folder=remote_folder.strip("/"),
        )
        db.session.add(state)
    state.local_synced_at = local_synced_at
    state.remote_synced_at = remote_synced_at
    state.skipped = json.dumps(sorted(skipped)) if skipped else None
    db.session.commit()
