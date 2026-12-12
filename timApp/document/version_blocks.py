from collections.abc import Iterable
from datetime import datetime, timezone
import json
from pathlib import Path
from typing import Any

from dateutil import parser as date_parser

from timApp.document.changelog import Changelog
from timApp.document.changelogentry import ChangelogEntry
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


def _parse_group_id(group_raw: Any) -> int:
    """Parse a raw group ID from a changelog JSON entry into an integer.

    :param group_raw: Raw group_id value from a changelog JSON entry.
    :return: Parsed group ID integer, or 0 if unavailable.
    """
    if isinstance(group_raw, (int, str)):
        return int(group_raw)
    return 0


def _copy_attrs(attrs: Any) -> dict[str, str]:
    """Return a shallow copy of paragraph attributes as a string dictionary.

    :param attrs: Raw attributes object from a DocParagraph.
    :return: A dictionary mapping attribute keys to string values.
    """
    if not isinstance(attrs, dict):
        return {}
    copied: dict[str, str] = {}
    for k, v in attrs.items():
        if v is not None:
            copied[str(k)] = str(v)
    return copied


def _load_changelog(doc: Document) -> Changelog:
    """Load changelog entries from the document's changelog file.

    :param doc: Target Document instance.
    :return: Populated Changelog object.
    """
    changelog = Changelog()
    log_path: Path = doc.getlogfilename()
    if not log_path.is_file():
        return changelog

    with log_path.open("r", encoding="utf-8") as f:
        for line in f:
            raw = line.strip()
            if not raw:
                continue
            data = json.loads(raw)
            op_params_raw = data.get("op_params")
            op_params = op_params_raw if isinstance(op_params_raw, dict) else {}
            entry = ChangelogEntry(
                par_id=str(data.get("par_id") or ""),
                ver=_parse_version(data.get("ver")),
                op=str(data["op"]),
                time=str(data["time"]),
                group_id=_parse_group_id(data.get("group_id")),
                op_params=op_params,
            )
            changelog.append(entry)
    return changelog


def _resolve_version_for_timestamp(
    doc: Document,
    changelog: Changelog,
    timestamp: datetime | str | None,
) -> Version | None:
    """Resolve the document version active at or before the given timestamp.

    :param doc: Target Document instance.
    :param changelog: Loaded document changelog.
    :param timestamp: Reference timestamp, or None to use the latest version.
    :return: Active (major, minor) Version tuple, or None if none applies.
    """
    if timestamp is None:
        return doc.get_version()

    target_time = _parse_utc_timestamp(timestamp)
    matching_entries = [
        entry
        for entry in changelog.entries
        if entry.time <= target_time
        and Document.version_exists(doc.doc_id, entry.version)
    ]
    if not matching_entries:
        return None

    latest = max(matching_entries, key=lambda e: (e.time, e.version))
    return latest.version


def is_unchanged_since(doc_id: int, timestamp: datetime) -> bool:
    """Return whether a document had a version at a time and has not changed since.

    :param doc_id: Document identifier.
    :param timestamp: Reference time.
    :return: False if the document did not exist then, or has a newer version.
    """
    doc = Document(doc_id)
    if not doc.exists():
        return False
    version = _resolve_version_for_timestamp(doc, _load_changelog(doc), timestamp)
    return version is not None and version == doc.get_version()


def get_base_blocks(
    doc_id: int,
    timestamp: datetime | str | None,
    par_ids: Iterable[str] | None = None,
) -> list[dict[str, Any]]:
    """Build an ordered list of Base (B) block dictionaries at a given timestamp.

    :param doc_id: Document identifier.
    :param timestamp: Timestamp representing the base state time, or None for latest.
    :param par_ids: Optional subset of paragraph IDs to include in document order.
    :return: List of block dictionaries containing id, t, expected_t, md, and attrs.
    """
    doc = Document(doc_id)
    if not doc.exists():
        return []

    changelog = _load_changelog(doc)
    version = _resolve_version_for_timestamp(doc, changelog, timestamp)
    if version is None:
        return []
    return get_version_blocks(doc_id, version, par_ids)


def get_version_blocks(
    doc_id: int, version: Version, par_ids: Iterable[str] | None = None
) -> list[dict[str, Any]]:
    """Build an ordered list of block dictionaries of a document version.

    :param doc_id: Document identifier.
    :param version: Document version.
    :param par_ids: Optional subset of paragraph IDs to include in document order.
    :return: Blocks as in get_base_blocks, or an empty list if the version
        does not exist.
    """
    doc_ver = DocumentVersion(doc_id, version)
    if not doc_ver.exists():
        return []

    index = doc_ver.cache_index()
    requested_ids = set(par_ids) if par_ids is not None else None

    blocks: list[dict[str, Any]] = []
    for par_id, expected_hash in index.items():
        if requested_ids is not None and par_id not in requested_ids:
            continue
        par = doc_ver.get_paragraph(par_id)
        blocks.append(
            {
                "id": par.get_id(),
                "t": par.get_hash(),
                "expected_t": expected_hash,
                "md": par.get_markdown(),
                "attrs": _copy_attrs(par.attrs),
            }
        )
    return blocks
