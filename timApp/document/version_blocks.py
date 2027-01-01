from collections.abc import Iterable
from dataclasses import dataclass
from datetime import datetime, timezone
import json
from pathlib import Path
from typing import Any

from dateutil import parser as date_parser

from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.document.documentversion import DocumentVersion
from timApp.document.version import Version


def _parse_utc_timestamp(timestamp: datetime | str) -> datetime:
    """Normalize a datetime or timestamp string to UTC.

    :param timestamp: A datetime object or a timestamp string.
    :return: A timezone-aware datetime in UTC.
    """
    dt = (
        timestamp
        if isinstance(timestamp, datetime)
        else date_parser.isoparse(timestamp)
    )
    if dt.tzinfo is None:
        return dt.replace(tzinfo=timezone.utc)
    return dt.astimezone(timezone.utc)


def _parse_version(ver_raw: Any) -> Version:
    """Parse a raw version sequence into a (major, minor) integer tuple.

    :param ver_raw: Raw version data from a changelog JSON entry.
    :return: A (major, minor) Version tuple, or (0, 0) if invalid.
    """
    if isinstance(ver_raw, (list, tuple)) and len(ver_raw) >= 2:
        major_raw, minor_raw = ver_raw[0], ver_raw[1]
        if isinstance(major_raw, (int, str)) and isinstance(minor_raw, (int, str)):
            return int(major_raw), int(minor_raw)
    return 0, 0


def _copy_attrs(attrs: Any) -> dict[str, str | list[str]]:
    """Return a copy of paragraph attributes with the values as strings.

    The classes stay a list as in the other sides of a merge. As a string, each
    of its characters would be written as a class.

    :param attrs: Raw attributes object from a DocParagraph.
    :return: A dictionary mapping attribute keys to values.
    """
    if not isinstance(attrs, dict):
        return {}
    copied: dict[str, str | list[str]] = {}
    for k, v in attrs.items():
        if isinstance(v, list):
            copied[str(k)] = [str(item) for item in v]
        elif v is not None:
            copied[str(k)] = str(v)
    return copied


def _version_at(doc: Document, timestamp: datetime | str | None) -> Version | None:
    """Find the document version that was the newest one at a given time.

    The changelog has the newest change first, so it is read only down to the
    first change that is not after the given time, however old that is. The logs
    of old documents are long, and usually the first lines are enough.

    :param doc: Target Document instance.
    :param timestamp: Reference timestamp, or None to use the latest version.
    :return: Active (major, minor) Version tuple, or None if none applies.
    """
    if timestamp is None:
        return doc.get_version()

    log_path: Path = doc.getlogfilename()
    if not log_path.is_file():
        return None
    target_time = _parse_utc_timestamp(timestamp)
    with log_path.open("r", encoding="utf-8") as f:
        for line in f:
            if not line.strip():
                continue
            data = json.loads(line)
            if _parse_utc_timestamp(str(data["time"])) > target_time:
                continue
            version = _parse_version(data.get("ver"))
            if Document.version_exists(doc.doc_id, version):
                return version
    return None


def is_unchanged_since(doc_id: int, timestamp: datetime) -> bool:
    """Return whether a document had a version at a time and has not changed since.

    :param doc_id: Document identifier.
    :param timestamp: Reference time.
    :return: False if the document did not exist then, or has a newer version.
    """
    doc = Document(doc_id)
    if not doc.exists():
        return False
    version = _version_at(doc, timestamp)
    return version is not None and version == doc.get_version()


@dataclass(frozen=True)
class VersionBlocks:
    """The blocks of a document version."""

    blocks: list[dict[str, Any]]
    """Block dictionaries containing id, t, expected_t, md, and attrs, in the
    order of the document."""

    missing: frozenset[str]
    """Ids of the blocks whose text in that version is not on the disk. A copy
    of a TIM may have only the newest text of each block."""

    @property
    def found(self) -> bool:
        """Tell whether the version exists and has blocks, missing or not."""
        return bool(self.blocks or self.missing)


NO_BLOCKS = VersionBlocks([], frozenset())
"""The blocks of a version that does not exist."""


def get_base(
    doc_id: int,
    timestamp: datetime | str | None,
    par_ids: Iterable[str] | None = None,
) -> VersionBlocks:
    """Read the blocks of the Base (B), the document at a given timestamp.

    :param doc_id: Document identifier.
    :param timestamp: Timestamp representing the base state time, or None for latest.
    :param par_ids: Optional subset of paragraph IDs to include in document order.
    :return: The blocks, or NO_BLOCKS if the document did not exist then.
    """
    doc = Document(doc_id)
    if not doc.exists():
        return NO_BLOCKS

    version = _version_at(doc, timestamp)
    if version is None:
        return NO_BLOCKS
    return read_version(doc_id, version, par_ids)


def read_version(
    doc_id: int, version: Version, par_ids: Iterable[str] | None = None
) -> VersionBlocks:
    """Read the blocks of a document version.

    :param doc_id: Document identifier.
    :param version: Document version.
    :param par_ids: Optional subset of paragraph IDs to include in document order.
    :return: The blocks, or NO_BLOCKS if the version does not exist.
    """
    doc_ver = DocumentVersion(doc_id, version)
    if not doc_ver.exists():
        return NO_BLOCKS

    index = doc_ver.cache_index()
    requested_ids = set(par_ids) if par_ids is not None else None

    blocks: list[dict[str, Any]] = []
    missing: set[str] = set()
    for par_id, expected_hash in index.items():
        if requested_ids is not None and par_id not in requested_ids:
            continue
        if not DocParagraph.is_stored(doc_ver, par_id, expected_hash):
            # Reading it would give the newest text, or a text that tells
            # that the block is lost.
            missing.add(par_id)
            continue
        par = doc_ver.get_paragraph(par_id)
        blocks.append(
            # In the same order as in DocParagraph.dict, so that the blocks
            # are written in the same way as the manage page has them.
            {
                "attrs": _copy_attrs(par.attrs),
                "id": par.get_id(),
                "t": par.get_hash(),
                "expected_t": expected_hash,
                "md": par.get_markdown(),
            }
        )
    return VersionBlocks(blocks, frozenset(missing))


def get_version_blocks(doc_id: int, version: Version) -> list[dict[str, Any]]:
    """Return the blocks of a document version that are on the disk.

    :param doc_id: Document identifier.
    :param version: Document version.
    :return: Blocks as in VersionBlocks, or an empty list if the version
        does not exist.
    """
    return read_version(doc_id, version).blocks
