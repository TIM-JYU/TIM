#!/usr/bin/env python3
"""Local synchronization script for TIM folder ZIP exports."""

# The script is run on the computers of users, also with Python 3.9, which
# cannot evaluate annotations such as str | None.
from __future__ import annotations

import argparse
import base64
import getpass
import hashlib
import html
import http.client
import io
import ipaddress
import json
import os
import re
import shutil
import socket
import struct
import subprocess
import sys
import tempfile
import threading
import time
import urllib.parse
import uuid
import zipfile
from contextlib import contextmanager
from dataclasses import dataclass, field
from datetime import datetime, timedelta
from pathlib import Path, PurePosixPath
from typing import Any, BinaryIO, Callable, Iterable, Iterator, TypeVar

try:
    import keyring  # type: ignore[import-not-found]
    from keyring.errors import KeyringError  # type: ignore[import-not-found]
except ImportError:
    keyring = None  # type: ignore[assignment]

    class KeyringError(Exception):  # type: ignore[no-redef]
        """Stands for the error of the package that is not installed."""


# Whether the package is installed but does not work (see stop_using_keyring).
keyring_failed = False

# Raise this whenever this script changes, so that TIM can update older
# copies (see update_script).
SCRIPT_VERSION = 73
# Seconds to wait for a TIM that is asked for a newer version of this script.
UPDATE_CHECK_TIMEOUT = 15
T = TypeVar("T")
METADATA_FILE = ".tim-metadata.json"
# The same as in timApp.item.zip_attachments, which the script cannot import.
FILES_MANIFEST_NAME = ".tim-files.json"
# The files of a document are beside it, or in a folder of its own here, as
# local.files/moniste/kuva.png (timApp.item.zip_file_places).
LOCAL_FILES_FOLDER = "local.files"
# Where the files that are new here are put: beside the documents or in the
# folders of the documents. This is the key in the metadata.
LAYOUT_KEY = "files_layout"
FLAT, FOLDERS = "flat", "folders"
LAYOUT_TEXTS = {
    FLAT: "beside the documents",
    FOLDERS: f"in {LOCAL_FILES_FOLDER}/<document>/, each document in its own folder",
}
# The push result in the ZIP that a sync returns (timApp.item.zip_push).
SYNC_RESULT_NAME = ".tim-push-result.json"
SCRIPT_FILE = Path(__file__).name
IGNORED_TOP_NAMES = {
    SCRIPT_FILE,
    ".git",
    "__pycache__",
    ".venv",
}
# .part: a large file being downloaded (fetch_large_files).
IGNORED_SUFFIXES = (".pyc", ".zip", ".part")
# Rules like those of .gitignore for items that are not synchronized at all.
IGNORE_FILE = ".timignore"
# Files that Windows writes into folders. "!desktop.ini" in .timignore
# synchronizes them after all.
DEFAULT_IGNORES = ("Thumbs.db", "desktop.ini")
# A translation is name[lang] or name[lang].md locally, and name/lang or
# name.md/lang in TIM.
TRANSLATION_NAME = re.compile(r"\[([\w-]+)](\.md)?$")
# TIM versions of documents that a push skipped, and previous local versions
# of documents that a push imported only partially. Hidden, so
# build_push_zip never sends them.
# SHA-1 of the local files by path, with the size and modification time of
# the file that each was computed from; shared by every TIM that the folder
# is synchronized with. It can be deleted at any time.
HASH_CACHE_FILE = ".tim-hashes.json"
REMOTE_COPY_DIR = ".tim-remote"
LOCAL_BACKUP_DIR = ".tim-local"
# The whole lists of the last transfer, in LOCAL_BACKUP_DIR.
REPORT_FILE = "last-transfer.txt"
# How many items of a list are shown, and how many names in a thing to do.
MAX_LISTED = 10
MAX_LISTED_IN_TASK = 5
# Each run that replaces local files makes its own folder of this name there.
BACKUP_NAME_FORMAT = "%Y-%m-%d_%H-%M-%S"
BACKUP_NAME = re.compile(r"(\d{4}-\d\d-\d\d_\d\d-\d\d-\d\d)(-\d+)?")
# A backup folder is deleted when it is older than this and there are at least
# this many newer ones.
BACKUP_DAYS = 30
BACKUPS_KEPT = 10


def _glob_regex(glob: str) -> str:
    """Translate a .timignore glob to a regular expression.

    * and ? do not match a slash, ** matches anything and **/ any folders.

    :param glob: The glob, without a leading or trailing slash.
    :return: The regular expression.
    """
    out: list[str] = []
    i = 0
    while i < len(glob):
        if glob.startswith("**/", i):
            out.append("(?:.*/)?")
            i += 3
            continue
        if glob.startswith("**", i):
            out.append(".*")
            i += 2
            continue
        c = glob[i]
        end = glob.find("]", i + 2) if c == "[" else -1
        if c == "*":
            out.append("[^/]*")
        elif c == "?":
            out.append("[^/]")
        elif end != -1:
            body = glob[i + 1 : end]
            if body.startswith("!"):
                body = "^" + body[1:]
            out.append("[" + body.replace("\\", "\\\\") + "]")
            i = end + 1
            continue
        else:
            out.append(re.escape(c))
        i += 1
    return "".join(out)


# The rules of a .timignore by the file's path, with the time and size of
# the file that they were read from.
_ignore_cache: dict[Path, tuple[tuple[int, int], list[tuple[str, bool, bool]]]] = {}


def ignore_rules(root: Path) -> list[tuple[str, bool, bool]]:
    """Return the rules of DEFAULT_IGNORES and the .timignore of root.

    A rule is (regular expression, directories only, negated). Lines are
    globs; # starts a comment, ! makes an exception, a leading slash or one
    inside the glob anchors it to root, and a trailing slash makes it match
    only folders.

    :param root: Root directory of the local TIM folder.
    :return: The rules in their order.
    """
    path = root / IGNORE_FILE
    try:
        stat = path.stat()
        stamp = (stat.st_mtime_ns, stat.st_size)
    except OSError:
        stamp = (0, -1)
    cached = _ignore_cache.get(path)
    if cached is not None and cached[0] == stamp:
        return cached[1]
    lines = list(DEFAULT_IGNORES)
    if stamp[1] >= 0:
        try:
            lines += path.read_text(encoding="utf-8-sig").splitlines()
        except (OSError, UnicodeDecodeError) as e:
            raise SystemExit(f"Cannot read {path}: {e}")
    rules: list[tuple[str, bool, bool]] = []
    for line in lines:
        line = line.strip()
        if not line or line.startswith("#"):
            continue
        negated = line.startswith("!")
        line = line[1:].strip() if negated else line
        dir_only = line.endswith("/")
        line = line.rstrip("/")
        anchored = "/" in line
        line = line.lstrip("/")
        if not line:
            continue
        prefix = "" if anchored else "(?:.*/)?"
        rules.append((prefix + _glob_regex(line), dir_only, negated))
    _ignore_cache[path] = (stamp, rules)
    return rules


# The documents that this run leaves alone, as if .timignore named them,
# because documents to work on were named on the command line.
_outside_work: set[str] = set()
# The documents named on the command line, if any.
_work: set[str] = set()


def find_root(start: Path) -> Path:
    """Find the synchronized folder that a folder is in, as Git does.

    :param start: The folder where the script was started.
    :return: The nearest folder with TIM metadata, start itself or one above
        it; start if there is none, so that a new folder can be set up.
    """
    for folder in (start, *start.parents):
        if (folder / METADATA_FILE).is_file():
            return folder
    return start


def set_work_documents(root: Path, names: list[str]) -> list[str]:
    """Synchronize only the named documents, with their translations.

    The other documents of the local metadata are left alone in this run,
    as if .timignore named them: they are not sent or deleted, and TIM
    leaves them out of the pull, as it does the documents and folders that
    the local folder does not know. Files go as usual; TIM sends a file of
    the named documents only if it is new or changed.

    :param root: Root directory of the local TIM folder.
    :param names: Paths of the documents or their translations, relative to
        root or absolute.
    :return: The documents as paths relative to root.
    :raises SystemExit: If a name is not a document of the folder.
    """
    known = document_hashes(read_metadata(root)).keys()
    resolved_root = root.resolve()
    work: list[str] = []
    for name in names:
        path = Path(name)
        if path.is_absolute() or (root / path).exists():
            try:
                rel = (root / path).resolve().relative_to(resolved_root).as_posix()
            except ValueError:
                raise SystemExit(f"Not in this folder: {name}") from None
        else:
            rel = name.replace("\\", "/").removeprefix("./")
        if rel not in known and not (root / rel).is_file():
            raise SystemExit(f"Not a document of this folder: {name}")
        # The translations go with their document, so the name of a
        # translation means the document.
        document = TRANSLATION_NAME.sub(r"\2", rel)
        if document not in work:
            work.append(document)
    _outside_work.clear()
    _outside_work.update(
        path for path in known if TRANSLATION_NAME.sub(r"\2", path) not in work
    )
    _work.clear()
    _work.update(work)
    return work


def is_ignored_by_rules(root: Path, rel_path: str, is_dir: bool = False) -> bool:
    """Tell whether .timignore (or DEFAULT_IGNORES) leaves out a path.

    A path is ignored if a rule matches it, or one of its folders, and no
    exception (!) matches that same path or folder. So "/*" and "!/moniste*"
    keep only the items named moniste* at the top, with all their contents,
    as in .gitignore. The same rules are sent to TIM by ignore_pattern.

    :param root: Root directory of the local TIM folder.
    :param rel_path: Path relative to root, with slashes; a translation
        name[lang] is matched as name/lang, as in TIM.
    :param is_dir: Whether the path is a folder.
    :return: True if the path is ignored, also if it is a document outside
        the documents of set_work_documents.
    """
    if not is_dir and rel_path in _outside_work:
        return True
    rules = ignore_rules(root)

    def matches(path: str, folder: bool) -> bool:
        """Tell whether the rules leave out a path itself.

        :param path: Path relative to root.
        :param folder: Whether the path is a folder.
        :return: True if a rule matches it and no exception does.
        """
        whole = kept = False
        for regex, dir_only, negated in rules:
            if (folder or not dir_only) and re.fullmatch(regex, path, re.IGNORECASE):
                if negated:
                    kept = True
                else:
                    whole = True
        return whole and not kept

    parts = path_for_rules(rel_path).split("/")
    if parts == [""]:
        return False
    return any(
        matches("/".join(parts[:i]), i < len(parts) or is_dir)
        for i in range(1, len(parts) + 1)
    )


def owner_path(rel_path: str) -> str | None:
    """Tell which document a file in local.files belongs to.

    :param rel_path: Path of the file relative to the root.
    :return: Such as sub/moniste for sub/local.files/moniste/kuva.png; None if
        the file is not right in the folder of a document there.
    """
    *folder, document, _name = ["", "", *rel_path.split("/")]
    if folder[-1] != LOCAL_FILES_FOLDER or LOCAL_FILES_FOLDER in (
        *folder[:-1],
        document,
    ):
        return None
    return "/".join([*(part for part in folder[:-1] if part), document])


def own_file_path(document: str, name: str) -> str:
    """Return the place in local.files of a file of a document.

    :param document: Relative path of the document.
    :param name: Name of the file.
    :return: Such as sub/local.files/moniste/kuva.png.
    """
    *folder, document_name = document.split("/")
    return "/".join([*folder, LOCAL_FILES_FOLDER, document_name, name])


def beside_document(rel_path: str) -> str:
    """Return the place of a file if it were beside its document.

    :param rel_path: Path of the file relative to the root.
    :return: Such as sub/kuva.png for sub/local.files/moniste/kuva.png.
    """
    owner = owner_path(rel_path)
    if owner is None:
        return rel_path
    return "/".join([*owner.split("/")[:-1], rel_path.rsplit("/", 1)[-1]])


def path_for_rules(rel_path: str) -> str:
    """Return the path by which the ignore rules look at an item.

    :param rel_path: Path relative to root.
    :return: The path in TIM. What is in local.files is as if its document were
        a folder, as sub/moniste/kuva.png for sub/local.files/moniste/kuva.png,
        so the files of an ignored document are ignored too.
    """
    parts = rel_path.split("/")
    if LOCAL_FILES_FOLDER not in parts:
        return TRANSLATION_NAME.sub(r"\2/\1", rel_path)
    i = parts.index(LOCAL_FILES_FOLDER)
    document = [TRANSLATION_NAME.sub(r"\2/\1", part) for part in parts[i + 1 : i + 2]]
    return "/".join([*parts[:i], *document, *parts[i + 2 :]])


# How many folder levels below an ignored folder ignore_pattern checks
# exactly; deeper, an exception for the folder does not keep its contents.
PATTERN_DEPTH = 20


def ignore_pattern(root: Path, folder: str) -> str | None:
    """Return a regular expression that matches the TIM paths of the ignored
    items: those of .timignore and the documents outside the documents of
    set_work_documents.

    :param root: Root directory of the local TIM folder.
    :param folder: The TIM folder that root is synchronized with.
    :return: The expression, or None if nothing is ignored.
    """
    prefix = re.escape(folder.strip("/")) + "/"
    outside = "|".join(
        re.escape(TRANSLATION_NAME.sub(r"\2/\1", path))
        for path in sorted(_outside_work)
    )
    patterns = [
        p
        for p in (
            rules_pattern(root, folder),
            f"^{prefix}(?:{outside})$" if outside else None,
        )
        if p
    ]
    if len(patterns) < 2:
        return patterns[0] if patterns else None
    return "|".join(f"(?:{p})" for p in patterns)


def rules_pattern(root: Path, folder: str) -> str | None:
    """Return a regular expression that matches the TIM paths that the
    .timignore rules leave out.

    TIM leaves these items out of a pull and keeps them in a push, also a
    forced one, as with the exclusion pattern of a ZIP. TIM does not know
    which items are folders, so a rule that ends with / matches documents too.

    :param root: Root directory of the local TIM folder.
    :param folder: The TIM folder that root is synchronized with.
    :return: The expression, or None without rules.
    """
    rules = ignore_rules(root)
    ignored = "|".join(r for r, _, negated in rules if not negated)
    kept = "|".join(r for r, _, negated in rules if negated)
    if not ignored:
        return None
    prefix = re.escape(folder.strip("/")) + "/"
    if not kept:
        return f"(?i:^{prefix}(?:{ignored})(?:/.+)?$)"
    # Inside a folder that a rule matches, unless an exception matches the
    # same folder: the number of levels below it fixes which folder it is.
    inside = "|".join(
        f"(?=(?:{ignored})/{rest}$)(?!(?:{kept})/{rest}$)"
        # Written out, as TIM refuses a repeat in a repeat, such as (?:/[^/]+){12}.
        for rest in ("[^/]+" + "/[^/]+" * levels for levels in range(PATTERN_DEPTH))
    )
    deep = f"(?:{ignored})/{'[^/]+/' * PATTERN_DEPTH}.+$"
    itself = f"(?!{prefix}(?:{kept})$){prefix}(?:{ignored})$"
    return f"(?i:^{prefix}(?:{inside}|{deep})|^{itself})"


def push_exclude(root: Path, folder: str) -> str | None:
    """Return the exclusion pattern of the metadata joined with .timignore.

    :param root: Root directory of the local TIM folder.
    :param folder: The TIM folder that root is synchronized with.
    :return: The pattern, or None if nothing is excluded.
    """
    exclude = read_metadata(root).get("exclude")
    patterns = [
        p for p in (exclude, ignore_pattern(root, folder)) if isinstance(p, str) and p
    ]
    if len(patterns) < 2:
        return patterns[0] if patterns else None
    return "|".join(f"(?:{p})" for p in patterns)


def exclude_fields(root: Path, folder: str) -> dict[str, str]:
    """Return the request fields that keep excluded items out of a pull.

    A ZIP exported with an exclusion pattern stores it in its metadata;
    TIM is asked to leave the same items out of later pulls, and the items
    that .timignore leaves out too. If documents were named, the pull is
    limited to them and to the folders known here, as the pattern does not
    match the items that only TIM has.

    :param root: Root directory of the extracted TIM folder.
    :param folder: The TIM folder that root is synchronized with.
    :return: The fields exclude and only, those that are needed.
    """
    exclude = push_exclude(root, folder)
    fields = {"exclude": exclude} if exclude else {}
    if _work:
        folders = [
            item["path"]
            for item in dicts_in(read_metadata(root), "items")
            if item.get("type") == "folder" and item.get("path")
        ]
        fields["only"] = json.dumps({"documents": sorted(_work), "folders": folders})
    return fields


def json_object(data: bytes) -> dict[str, Any] | None:
    """Parse a JSON object.

    :param data: The JSON as UTF-8.
    :return: The object, or None if the data is something else.
    """
    try:
        value = json.loads(data.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError):
        return None
    return value if isinstance(value, dict) else None


def dicts_in(data: dict[str, Any], key: str) -> list[dict[str, Any]]:
    """Return the objects of a list in metadata or in an answer of TIM.

    :param data: The metadata or the answer.
    :param key: Name of the list.
    :return: The objects; empty if there is no such list.
    """
    value = data.get(key)
    return [
        item
        for item in (value if isinstance(value, list) else [])
        if isinstance(item, dict)
    ]


def zip_metadata(zf: zipfile.ZipFile) -> dict[str, Any]:
    """Read the metadata of a pulled ZIP.

    :param zf: The pulled ZIP.
    :return: The metadata; empty if the ZIP has none or it is broken.
    """
    try:
        return json_object(zf.read(METADATA_FILE)) or {}
    except KeyError:
        return {}


def credentials(config: dict[str, str]) -> dict[str, str]:
    """Return the request fields that tell the user and the key.

    :param config: Sync configuration dictionary with the key and pin.
    :return: username, key and pin.
    """
    return {name: config[name] for name in ("username", "key", "pin")}


def read_metadata(root: Path) -> dict[str, Any]:
    """Read TIM ZIP metadata from the working directory if present.

    If .tim-metadata.json does not exist yet, return an initial metadata
    dictionary so synchronization can start from a local folder.

    :param root: Root directory of the local or extracted TIM folder.
    :return: Parsed metadata dictionary or an initial empty structure.
    """
    path = root / METADATA_FILE
    if not path.is_file():
        return {"version": 1, "items": []}
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except ValueError as e:
        raise SystemExit(
            f"{METADATA_FILE} in {root} is broken ({e}). Restore it from a backup, "
            "or delete it and run --setup."
        ) from e
    if not isinstance(data, dict):
        raise SystemExit(f"Invalid {METADATA_FILE} in {root}: expected JSON object.")
    return data


def write_file(path: Path, data: bytes) -> None:
    """Write a file so that an interruption leaves the old or the new content.

    :param path: The file.
    :param data: The new content.
    """
    # The suffix is one of IGNORED_SUFFIXES, so a push never sends a leftover.
    part = path.with_name(path.name + ".tim.part")
    try:
        part.write_bytes(data)
        if path.exists():
            shutil.copymode(path, part)
        try:
            os.replace(part, path)
        except PermissionError:
            # Windows does not replace a file that another program has open.
            path.write_bytes(data)
    finally:
        part.unlink(missing_ok=True)


def save_metadata(root: Path, metadata: dict[str, Any]) -> None:
    """Save metadata back to .tim-metadata.json.

    :param root: Root directory of the extracted TIM folder.
    :param metadata: Metadata dictionary to persist.
    """
    path = root / METADATA_FILE
    text = json.dumps(metadata, ensure_ascii=False, indent=2) + "\n"
    write_file(path, text.encode("utf-8"))


def get_source_config(metadata: dict[str, Any]) -> dict[str, str] | None:
    """Extract sync connection settings from .tim-metadata.json.

    :param metadata: Parsed .tim-metadata.json content.
    :return: Dictionary with url, folder, username or None if incomplete.
        url may hold several comma-separated URLs; see split_urls.
    """
    source = metadata.get("source")
    if not isinstance(source, dict):
        return None
    url = ",".join(split_urls(str(source.get("url") or "")))
    folder = normalize_remote_folder(str(source.get("folder") or ""))
    username = str(source.get("user") or "").strip()
    if not (url and folder and username):
        return None
    return {"url": url, "folder": folder, "username": username}


def keyring_service(url: str, folder: str) -> str:
    """Return the keyring service name for a folder of a TIM server.

    A key works only in its folder and the subfolders, so keys are kept
    by folder.

    :param url: Base URL of the TIM server.
    :param folder: TIM folder path.
    :return: Service identifier for keyring.
    """
    return f"tim-zip-sync:{url.rstrip('/')}|{folder.strip('/')}"


def folder_and_parents(folder: str) -> list[str]:
    """Return a folder and the folders above it, nearest first.

    :param folder: TIM folder path, such as a/b.
    :return: Such as ["a/b", "a", ""].
    """
    parts = [part for part in folder.strip("/").split("/") if part]
    return ["/".join(parts[:i]) for i in range(len(parts), -1, -1)]


def stop_using_keyring(error: KeyringError) -> None:
    """Go on without the OS keyring, as if the package was not installed.

    The package may be installed on a computer without a key store, as a Linux
    server often is, or the user may refuse to unlock the store.

    :param error: Why the keyring did not work.
    """
    global keyring, keyring_failed
    keyring = None
    keyring_failed = True
    reason = str(error).split(". ")[0].strip().rstrip(".") or type(error).__name__
    print(
        f"The OS keyring of this computer cannot be used ({reason}). "
        "The API key and PIN are not saved, so they are asked every time."
    )


def keyring_advice() -> str:
    """Tell how the API key and PIN could be saved.

    :return: The advice, or an empty text if the package is installed but the
        keyring does not work; stop_using_keyring has told it already.
    """
    if keyring_failed:
        return ""
    return (
        "Install 'keyring' (pip install keyring) to store API key and PIN "
        "in your OS keyring."
    )


def load_credentials(url: str, username: str, folder: str) -> tuple[str, str] | None:
    """Load the API key and PIN of a folder from the OS keyring if available.

    A key saved for a folder above is found too, as it works also here.

    :param url: Base URL of the TIM server.
    :param username: TIM username.
    :param folder: TIM folder path.
    :return: Tuple of (api_key, pin) or None.
    """
    if keyring is None:
        return None
    for candidate in folder_and_parents(folder):
        try:
            raw = keyring.get_password(keyring_service(url, candidate), username)
        except KeyringError as e:
            stop_using_keyring(e)
            return None
        if not raw:
            continue
        try:
            data = json.loads(raw)
        except json.JSONDecodeError:
            continue
        key = data.get("key")
        pin = data.get("pin")
        if (
            isinstance(key, str)
            and isinstance(pin, str)
            and is_possible_key(key)
            and pin
        ):
            return key, pin
    return None


def save_credentials(url: str, username: str, folder: str, key: str, pin: str) -> bool:
    """Store the API key and PIN of a folder in the OS keyring if available.

    :param url: Base URL of the TIM server.
    :param username: TIM username.
    :param folder: TIM folder path.
    :param key: Personal API key.
    :param pin: Key PIN.
    :return: True if saved to keyring, False if keyring is unavailable.
    """
    if keyring is None:
        return False
    payload = json.dumps({"key": key, "pin": pin})
    try:
        keyring.set_password(keyring_service(url, folder), username, payload)
    except KeyringError as e:
        stop_using_keyring(e)
        return False
    return True


# TIM refuses a longer key as invalid.
MAX_KEY_LENGTH = 80

WRONG_FOLDER_KEY_ERRORS = (
    "This API key works only in the folder",
    "This API key has no folder",
)


def is_wrong_folder_key(message: str) -> bool:
    """Tell whether TIM refused a key because it is for another folder.

    :param message: Error message of a failed request.
    :return: True for a key of another folder or without a folder.
    """
    return any(text in message for text in WRONG_FOLDER_KEY_ERRORS)


WRONG_SETTINGS_ERRORS = (
    "Invalid API credentials",
    "Invalid key.",
    "Invalid PIN.",
    "Invalid username.",
    "Invalid folder",
    "Remote folder not found",
)


class SetupNeeded(SystemExit):
    """TIM refused the saved settings, so the setup is to be done again."""


def is_wrong_settings(message: str) -> bool:
    """Tell whether TIM refused the settings, such as a removed key.

    :param message: Error message of a failed request.
    :return: True if TIM did not accept the key, PIN, username or folder.
    """
    return any(text in message for text in WRONG_SETTINGS_ERRORS)


def is_possible_key(key: str) -> bool:
    """Tell whether a text may be an API key, and not another pasted text.

    :param key: Text given as a key.
    :return: False for a text that TIM would not even look for.
    """
    return 0 < len(key) <= MAX_KEY_LENGTH and not any(c.isspace() for c in key)


def prompt_value(label: str, default: str = "") -> str:
    """Prompt for a text value with an optional default.

    :param label: Prompt label shown to the user.
    :param default: Default value used when input is empty.
    :return: Entered or default value.
    """
    suffix = f" [{default}]" if default else ""
    while True:
        try:
            value = input(f"{label}{suffix}: ").strip()
        except KeyboardInterrupt as exc:
            raise SystemExit("\nCancelled.") from exc
        if value:
            return value
        if default:
            return default


def mask_key(key: str) -> str:
    """Return the start of an API key for showing it on the screen.

    The ID and the prefix are what TIM's key list shows, so they tell which
    key it is without showing the secret.

    :param key: Full API key, such as 2_556E61BD... .
    :return: Such as 2_556E6..., or the first characters of another text.
    """
    match = re.fullmatch(r"([0-9]+[-_])([0-9A-Fa-f]{5})[0-9A-Fa-f]*", key)
    if match:
        return f"{match[1]}{match[2]}..."
    return f"{key[:4]}..."


def ask_same_key(other_url: str) -> bool:
    """Ask whether to use the API key and PIN of another TIM URL.

    :param other_url: URL whose key and PIN would be used.
    :return: True unless the user answers no.
    """
    try:
        answer = input(f"Same API key and PIN as for {other_url}? [Y/n]: ")
    except KeyboardInterrupt as exc:
        raise SystemExit("\nCancelled.") from exc
    return answer.strip().lower() in ("", "y", "yes")


def prompt_credentials(
    default_key: str | None = None, username: str | None = None
) -> tuple[str, str]:
    """Prompt for API key and PIN without echoing PIN.

    The text that TIM copies for a transfer is accepted as the key too.

    :param default_key: Optional existing API key used when pressing Enter;
        only its start is shown.
    :param username: The user of the sync; a pasted text with the key of
        another user is refused.
    :return: Tuple of (api_key, pin).
    """
    suffix = f" [{mask_key(default_key)}]" if default_key else ""
    while True:
        try:
            key = input(f"API key{suffix}: ").strip()
        except KeyboardInterrupt as exc:
            raise SystemExit("\nCancelled.") from exc
        if not key and default_key:
            key = default_key
            break
        pasted = parse_transfer_text(key)
        if pasted is not None:
            if username and pasted[1] != username:
                print(
                    f"That key is of the user {pasted[1]}, but this folder is "
                    f"synchronized as {username}. To change the user, run with "
                    "--setup."
                )
                continue
            key = pasted[2]
        if is_possible_key(key):
            break
        if key:
            print("That is not an API key. A key is like 18_556E61BD... .")
    return key, prompt_pin()


def prompt_pin() -> str:
    """Prompt for the PIN of an API key without echoing it.

    :return: The PIN.
    """
    while True:
        try:
            pin = getpass.getpass("PIN: ").strip()
        except KeyboardInterrupt as exc:
            raise SystemExit("\nCancelled.") from exc
        if pin:
            return pin


def normalize_base_url(raw_url: str) -> str:
    """Normalize a TIM base URL by stripping surrounding whitespace and trailing slashes.

    :param raw_url: Raw URL string.
    :return: Normalized base URL.
    """
    return raw_url.strip().rstrip("/")


def split_urls(value: str) -> list[str]:
    """Split a comma-separated list of TIM base URLs and normalize each.

    :param value: One URL or several URLs separated by commas.
    :return: Normalized non-empty URLs in the given order, without duplicates.
    """
    urls: list[str] = []
    for part in value.split(","):
        url = normalize_base_url(part)
        if url and url not in urls:
            urls.append(url)
    return urls


def get_credentials(
    url: str,
    username: str,
    folder: str,
    cache: dict[str, tuple[str, str]],
    other_urls: list[str] | None = None,
) -> tuple[str, str]:
    """Return the API key and PIN for a folder of a TIM server.

    Asks for them if none is saved for the folder or a folder above it.
    If another URL of the same sync has a key, offers that one first, so a
    key copied to many TIMs is typed only once.

    :param url: Base URL of the TIM server.
    :param username: TIM username.
    :param folder: TIM folder path.
    :param cache: Credentials already entered in this run, by URL; updated.
    :param other_urls: The other URLs of the same sync.
    :return: Tuple of (api_key, pin).
    """
    if url in cache:
        return cache[url]
    creds = load_credentials(url, username, folder)
    if creds is None:
        print(f"Credentials for {url}, folder {folder} (user: {username})")
        for other in other_urls or []:
            known = cache.get(other) or load_credentials(other, username, folder)
            if known:
                if ask_same_key(other):
                    creds = known
                break
        if creds is None:
            creds = prompt_credentials(username=username)
        if save_credentials(url, username, folder, *creds):
            print("Saved credentials to OS keyring.")
        elif advice := keyring_advice():
            print(advice)
    cache[url] = creds
    return creds


def run_with_key(
    url: str,
    config: dict[str, str],
    cache: dict[str, tuple[str, str]],
    action: Callable[[str, str], T],
) -> T:
    """Run an action with the key of the folder, asking for another if needed.

    TIM refuses a key of another folder, and a removed key or a wrong PIN,
    before it changes anything, so the action is run again with the key
    that the user gives. If TIM refuses the settings otherwise, the setup is
    done again, but only when the input is a terminal. With several URLs
    only the key and PIN of the refusing one are asked.

    :param url: Base URL of the TIM server.
    :param config: Sync configuration with username and folder.
    :param cache: Credentials already entered in this run, by URL; updated.
    :param action: Called with the API key and PIN.
    :return: What the action returns.
    :raises SetupNeeded: If the settings are to be asked again.
    """
    username, folder = config["username"], config["folder"]
    others = [u for u in split_urls(config.get("url", "")) if u != url]
    key, pin = get_credentials(url, username, folder, cache, others)
    try:
        return action(key, pin)
    except SystemExit as e:
        message = str(e)
        if is_wrong_folder_key(message):
            print(e)
            print(f"Give a key made for the folder {folder} or a folder above it.")
        elif is_wrong_settings(message) and sys.stdin.isatty():
            print(e)
            print(
                f"TIM did not accept the settings for {url}, folder {folder}, "
                f"user {username}: the key may have been removed, or something "
                "in them is wrong. Press Ctrl-C to cancel."
            )
            if not others:
                raise SetupNeeded(message) from e
        else:
            raise
        cache[url] = prompt_credentials(username=username)
        if save_credentials(url, username, folder, *cache[url]):
            print("Saved credentials to OS keyring.")
        return action(*cache[url])


def normalize_remote_folder(raw_folder: str) -> str:
    """Normalize a folder path or pasted TIM URL into a clean relative folder path.

    Strips scheme/host if a full URL is pasted, removes leading /view/ or
    /manage/ prefixes, and trims leading or trailing slashes.

    :param raw_folder: Raw folder path or pasted TIM URL.
    :return: Normalized folder path without leading or trailing slashes.
    """
    value = raw_folder.strip()
    if not value:
        return ""
    parsed = urllib.parse.urlsplit(value)
    if parsed.scheme in ("http", "https") and parsed.netloc:
        value = parsed.path

    value = value.strip("/")
    if value in ("view", "manage"):
        return ""
    if value.startswith("view/"):
        value = value[len("view/") :]
    elif value.startswith("manage/"):
        value = value[len("manage/") :]
    return value.strip("/")


def parse_tim_url_input(raw_url: str) -> tuple[str, str]:
    """Split a pasted TIM URL into base URL and suggested folder path.

    :param raw_url: Raw URL or base URL entered by the user.
    :return: Tuple of (base_url, suggested_folder_path).
    """
    cleaned = raw_url.strip()
    parsed = urllib.parse.urlsplit(cleaned)
    if parsed.scheme not in ("http", "https") or not parsed.netloc:
        return normalize_base_url(cleaned), ""

    base_url = normalize_base_url(f"{parsed.scheme}://{parsed.netloc}")
    suggested_folder = normalize_remote_folder(parsed.path)
    return base_url, suggested_folder


# The start of the text that TIM copies when an API key is made: the URL of
# the folder, the username and the key, separated by spaces.
TRANSFER_TEXT_PREFIX = "tim-transfer "


def parse_transfer_text(text: str) -> tuple[str, str, str] | None:
    """Read the text that TIM copies for a transfer when an API key is made.

    :param text: Pasted text, such as
        "tim-transfer https://tim.example/users/me/f me 2_556E61BD...".
    :return: The URL of the folder, the username and the key, or None if
        the text is not such.
    """
    if not text.strip().startswith(TRANSFER_TEXT_PREFIX):
        return None
    parts = text.split()
    if len(parts) != 4 or urllib.parse.urlsplit(parts[1]).scheme not in (
        "http",
        "https",
    ):
        return None
    return parts[1], parts[2], parts[3]


def setup_sync(
    root: Path, metadata: dict[str, Any]
) -> tuple[dict[str, str], dict[str, tuple[str, str]]]:
    """Interactively configure server details and credentials.

    Several TIM URLs can be given separated by commas, for example for
    pushing the same tasks to several exam servers. They share the remote
    folder and username, but each has its own API key and PIN.

    The text that TIM copies when a key is made can be pasted as the URL:
    it gives the folder, the username and the key as the defaults of their
    questions, so Enter takes each of them and only the PIN is typed.

    :param root: Root directory of the local or extracted TIM folder.
    :param metadata: Parsed .tim-metadata.json content.
    :return: Tuple of (config, credentials by URL).
    """
    source = metadata.get("source")
    if not isinstance(source, dict):
        source = {}
        metadata["source"] = source

    default_url = ",".join(split_urls(str(source.get("url") or "")))
    default_folder = normalize_remote_folder(str(source.get("folder") or ""))
    default_user = str(source.get("user") or "").strip()

    raw_url = prompt_value(
        "TIM URL (several separated by commas), or the text copied with the " "API key",
        default_url,
    )
    pasted = parse_transfer_text(raw_url)
    if pasted is not None:
        raw_url = pasted[0]
    parsed = [parse_tim_url_input(part) for part in raw_url.split(",") if part.strip()]
    url = ",".join(split_urls(",".join(u for u, _ in parsed)))
    if not url:
        raise SystemExit("No TIM URL given.")
    parsed_folder = parsed[0][1]
    if url != raw_url.strip():
        print(f"Used URL: {url}")

    if pasted is not None:
        default_user = pasted[1]
    suggested_folder = (
        parsed_folder if pasted is not None else default_folder or parsed_folder
    )
    raw_folder = prompt_value("Remote folder path", suggested_folder)
    folder = normalize_remote_folder(raw_folder)
    if folder != raw_folder.strip():
        print(f"Used path: {folder}")
    username = prompt_value("Username", default_user)

    creds: dict[str, tuple[str, str]] = {}
    saved = True
    first = ""
    for target in split_urls(url):
        if "," in url:
            print(f"Credentials for {target}")
        if first and ask_same_key(first):
            creds[target] = creds[first]
        else:
            existing_creds = load_credentials(target, username, folder)
            default_key = existing_creds[0] if existing_creds else None
            if pasted is not None and not first:
                default_key = pasted[2]
            creds[target] = prompt_credentials(default_key, username)
            first = first or target
        saved = save_credentials(target, username, folder, *creds[target]) and saved

    source["url"] = url
    source["folder"] = folder
    source["user"] = username
    save_metadata(root, metadata)

    config = {"url": url, "folder": folder, "username": username}
    if saved:
        print(f"Updated {METADATA_FILE} and saved credentials to OS keyring.")
    else:
        print(f"Updated {METADATA_FILE}. {keyring_advice()}".rstrip())
    return config, creds


def should_ignore(
    rel_path: Path, root: Path | None = None, is_dir: bool = False
) -> bool:
    """Return True if a relative path should be excluded from push archives.

    :param rel_path: Path relative to the sync root.
    :param root: The sync root, whose .timignore is used; None uses only the
        fixed rules.
    :param is_dir: Whether the path is a folder, for rules that end with /.
    :return: True when the path is local tooling, temporary data or ignored.
    """
    parts = rel_path.parts
    if not parts:
        return True
    if parts[0] in IGNORED_TOP_NAMES:
        return True
    if any(part.startswith(".") and part != METADATA_FILE for part in parts):
        return True
    if rel_path.name.endswith(IGNORED_SUFFIXES):
        return True
    if root is not None and rel_path.as_posix() != METADATA_FILE:
        return is_ignored_by_rules(root, rel_path.as_posix(), is_dir)
    return False


def is_binary(path: Path) -> bool:
    """Tell whether a file is not UTF-8 text, so it cannot be a document.

    :param path: The file.
    :return: True if the content is not UTF-8 or has a zero byte.
    """
    try:
        text = path.read_bytes().decode("utf-8-sig")
    except (OSError, UnicodeDecodeError):
        return True
    return "\0" in text


def is_file_name(rel_path: str) -> bool:
    """Tell from the path of a file whether it may be an attachment.

    :param rel_path: Path of the file relative to the root.
    :return: True if its name has a dot or it is in local.files.
    """
    *folders, name = rel_path.split("/")
    return "." in name or LOCAL_FILES_FOLDER in folders


def candidate_files(root: Path) -> Iterator[tuple[str, Path]]:
    """Find the local files that may be attachments.

    They are the files that the metadata does not list as documents and
    whose name has a dot, or that are binary or in local.files. TIM decides
    which of them are attachments; a document among them is always sent.

    :param root: Root directory of the local TIM folder.
    :return: The relative path and the path of each file.
    """
    documents = {
        item.get("path")
        for item in dicts_in(read_metadata(root), "items")
        if item.get("type") == "document"
    }
    for current, dirs, files in os.walk(root):
        cur_path = Path(current)
        rel_dir = cur_path.relative_to(root)
        dirs[:] = [d for d in dirs if not should_ignore(rel_dir / d, root, True)]
        for name in files:
            rel = (rel_dir / name).as_posix()
            if (
                should_ignore(rel_dir / name, root)
                or rel in documents
                or rel == METADATA_FILE
            ):
                continue
            if is_file_name(rel) or is_binary(cur_path / name):
                yield rel, cur_path / name


def file_sha1(path: Path) -> str:
    """Compute the SHA-1 of a file, reading it in parts.

    :param path: The file.
    :return: The digest as hexadecimal text.
    """
    digest = hashlib.sha1()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def cached_sha1(cache: dict[str, Any], rel: str, path: Path) -> tuple[str, list[Any]]:
    """Return the SHA-1 of a file, from the cache if it has not changed.

    :param cache: The SHA-1 cache (see read_hash_cache).
    :param rel: Relative path of the file.
    :param path: The file.
    :return: The SHA-1 and the cache entry of the file now.
    """
    stat = path.stat()
    stamp = [stat.st_size, stat.st_mtime_ns]
    kept = cache.get(rel)
    if isinstance(kept, list) and kept[:2] == stamp and len(kept) == 3:
        return str(kept[2]), kept
    sha1 = file_sha1(path)
    return sha1, [*stamp, sha1]


def local_files(root: Path, save: bool = True) -> dict[str, tuple[str, int]]:
    """Find the local files that may be attachments, with their SHA-1.

    See candidate_files. The SHA-1 of a file is computed only if the file
    changed after the last time, as told by HASH_CACHE_FILE, which this
    updates.

    :param root: Root directory of the local TIM folder.
    :param save: Whether to update the cache. It tells also which files are
        sent, so it is updated only when they are.
    :return: SHA-1 and size by relative path.
    """
    result: dict[str, tuple[str, int]] = {}
    # A file whose size and modification time are as in the cache is not
    # read again; the cache keeps only the files found now.
    cache = read_hash_cache(root)
    seen: dict[str, list[Any]] = {}
    for rel, path in candidate_files(root):
        sha1, entry = cached_sha1(cache, rel, path)
        seen[rel] = entry
        result[rel] = (sha1, entry[0])
    if save and seen != cache:
        save_hash_cache(root, seen)
    return result


def unsent_files(root: Path) -> list[str]:
    """Find the local files that are new or changed since the last sync
    that sent the files, which --fast does not send.

    The cache of HASH_CACHE_FILE tells the files as they were then, as only
    a sync, push or pull without --fast updates it. A file whose time
    changed but whose content did not is not listed.

    :param root: Root directory of the local TIM folder.
    :return: The relative paths, sorted.
    """
    cache = read_hash_cache(root)
    changed: list[str] = []
    for rel, path in candidate_files(root):
        kept = cache.get(rel)
        sha1, _ = cached_sha1(cache, rel, path)
        if not (isinstance(kept, list) and len(kept) == 3 and kept[2] == sha1):
            changed.append(rel)
    return sorted(changed)


def read_hash_cache(root: Path) -> dict[str, Any]:
    """Read the SHA-1 cache of the local files (see HASH_CACHE_FILE).

    :param root: Root directory of the local TIM folder.
    :return: [size, modification time in nanoseconds, SHA-1] by relative
        path; empty if the cache is missing or broken.
    """
    try:
        data = json.loads((root / HASH_CACHE_FILE).read_text(encoding="utf-8"))
    except (OSError, UnicodeDecodeError, json.JSONDecodeError):
        return {}
    return data if isinstance(data, dict) else {}


def save_hash_cache(root: Path, cache: dict[str, list[Any]]) -> None:
    """Write the SHA-1 cache of the local files; a failure is ignored, as
    the hashes are then computed again next time.

    :param root: Root directory of the local TIM folder.
    :param cache: [size, modification time in nanoseconds, SHA-1] by path.
    """
    path = root / HASH_CACHE_FILE
    part = path.with_name(path.name + ".part")
    try:
        part.write_text(json.dumps(cache, sort_keys=True), encoding="utf-8")
        os.replace(part, path)
    except OSError:
        part.unlink(missing_ok=True)


def manifest_json(
    files: dict[str, tuple[str, int]], metadata: dict[str, Any] | None = None
) -> str:
    """Return a files manifest as JSON: a list of {path, sha1, size, id}.

    :param files: SHA-1 and size by relative path.
    :param metadata: The local metadata, which tells the ids, by which TIM
        knows a file that is in another place there.
    :return: The JSON text.
    """
    ids = {item["path"]: item["id"] for item in attachments_of(metadata or {})}
    return json.dumps(
        [
            {"path": path, "sha1": sha1, "size": size}
            | ({"id": ids[path]} if path in ids else {})
            for path, (sha1, size) in sorted(files.items())
        ]
    )


def attachments_of(metadata: dict[str, Any]) -> list[dict[str, Any]]:
    """Give the valid attachments of metadata.

    :param metadata: The metadata.
    :return: The attachments that have a path, an id and documents.
    """
    return [
        item
        for item in dicts_in(metadata, "attachments")
        if isinstance(item.get("path"), str)
        and type(item.get("id")) is int
        and isinstance(item.get("documents"), list)
        and all(isinstance(path, str) for path in item["documents"])
    ]


@dataclass
class TransferReport:
    """What a transfer told, for its end: the long lists are shown shortened,
    and what the user has to do is told last."""

    lines: list[str] = field(default_factory=list)
    """The lines told, with the lists whole."""
    tasks: list[str] = field(default_factory=list)
    """What the user has to do."""
    shortened: bool = False
    """Whether a list was not shown whole."""


REPORT = TransferReport()


def tell(text: str) -> None:
    """Print a text of a transfer and keep it for the whole report.

    :param text: The text.
    """
    print(text)
    REPORT.lines.append(text)


def tell_list(title: str | None, items: list[str]) -> None:
    """Print the first items of a list, and keep the whole list for the report.

    :param title: Text before the items; not printed if there are no items.
    :param items: The items, one for a line.
    """
    if items and title:
        tell(title)
    lines = [f"  {item}" for item in items]
    REPORT.lines.extend(lines)
    for line in lines[:MAX_LISTED]:
        print(line)
    if len(lines) > MAX_LISTED:
        REPORT.shortened = True
        print(f"  ... and {len(lines) - MAX_LISTED} more")


def add_task(text: str, paths: list[str] | None = None) -> None:
    """Add a thing that the user has to do after the transfer.

    :param text: What to do.
    :param paths: The documents or files that it is about.
    """
    if paths:
        text += ": " + ", ".join(paths[:MAX_LISTED_IN_TASK])
        if len(paths) > MAX_LISTED_IN_TASK:
            text += f" and {len(paths) - MAX_LISTED_IN_TASK} more"
    REPORT.tasks.append(text)


def finish_report(root: Path) -> None:
    """Tell last what the user has to do, and where the whole lists are.

    :param root: Root directory of the local TIM folder.
    """
    lines, tasks, shortened = REPORT.lines, REPORT.tasks, REPORT.shortened
    REPORT.lines, REPORT.tasks, REPORT.shortened = [], [], False
    end = ["", "TO DO:"] if tasks else ["", "OK, you do not need to do anything."]
    end += [f"{number}. {task}" for number, task in enumerate(tasks, 1)]
    path = root / LOCAL_BACKUP_DIR / REPORT_FILE
    if shortened:
        try:
            path.parent.mkdir(exist_ok=True)
            path.write_text("\n".join(lines + end) + "\n", encoding="utf-8")
            print(f"\nThe whole lists: {path.relative_to(root).as_posix()}")
        except OSError as e:
            print(f"\nCould not write the whole lists to {path}: {e}")
    print("\n".join(end))


def refusal_text(body: bytes) -> str:
    """Return the message of an answer that tells of a failure, to be shown.

    :param body: The answer: JSON with the message of TIM, or an HTML page, for
        example of a server in front of TIM.
    :return: The message; of a page, its title if it has one. A message of
        several lines starts on a line of its own.
    """
    error = (json_object(body) or {}).get("error")
    if isinstance(error, str) and error.strip():
        text = error.strip()
    else:
        text = body.decode("utf-8", "replace").strip()
        if text.startswith("<"):
            title = re.search(r"<title[^>]*>(.*?)</title>", text, re.S | re.I)
            if title and title.group(1).strip():
                text = " ".join(html.unescape(title.group(1)).split())
    return "\n" + text if "\n" in text else text


def check_answer(what: str, status: int, body: bytes) -> None:
    """Stop if TIM refused a request.

    :param what: What was asked, for the message.
    :param status: HTTP status of the answer.
    :param body: The answer.
    :raises SystemExit: If the request failed.
    """
    if status == 404 and b"Remote folder" not in body:
        raise SystemExit(
            f"{what} failed (HTTP 404): this TIM does not know the request. Update "
            f"TIM to a version that this {Path(__file__).name} works with, or check "
            "the URL."
        )
    if status >= 400:
        raise SystemExit(f"{what} failed (HTTP {status}): {refusal_text(body)}")


def known_files(
    root: Path, config: dict[str, str], files: dict[str, tuple[str, int]]
) -> tuple[set[str], int | None, int | None]:
    """Ask TIM which files it has already with the same content.

    :param root: Root directory of the local TIM folder.
    :param config: Sync configuration dictionary with a single URL, and the key and pin.
    :param files: SHA-1 and size by relative path.
    :return: Paths that TIM has, the largest file that TIM takes in a push
        and the largest that it takes alone (None: no limit).
    :raises SystemExit: If TIM refuses the request.
    """
    status, body = post_multipart(
        config["url"],
        "/api/zip-transfer/files",
        {
            **credentials(config),
            "folder": config["folder"],
            "files": manifest_json(files, read_metadata(root)),
        },
    )
    check_answer("Checking files", status, body)
    try:
        answer = json.loads(body.decode("utf-8"))
        known = answer.get("known", [])
        limit = answer.get("max_file_size")
        upload_limit = answer.get("max_upload_size")
    except (UnicodeDecodeError, json.JSONDecodeError, AttributeError) as e:
        raise SystemExit(f"Checking files failed: invalid response ({e})") from e
    paths = {path for path in known if isinstance(path, str)} & files.keys()
    return paths, positive_or_none(limit), positive_or_none(upload_limit)


def positive_or_none(value: object) -> int | None:
    """Return a size limit from TIM, or None if it is not a positive int.

    :param value: The value of the answer.
    :return: The limit or None.
    """
    return value if type(value) is int and value > 0 else None


def megabytes(size: int) -> str:
    """Return a size in bytes as megabytes for messages.

    :param size: Size in bytes.
    :return: Such as 280.0 MB.
    """
    return f"{size / (1024 * 1024):.1f} MB"


def drop_large_files(
    files: dict[str, tuple[str, int]],
    limit: int | None,
    known: set[str] | None = None,
    alone: bool = False,
) -> set[str]:
    """Leave out of a push the files that TIM would not take, and tell so.

    A file that TIM has already, such as one fetched with --large-files, is
    not sent anyway and stays in the manifest.

    :param files: SHA-1 and size by relative path; the large ones are removed.
    :param limit: The largest file that TIM takes, or None.
    :param known: Paths of the files that TIM has already.
    :param alone: The files are sent alone after the push; tell nothing.
    :return: Paths of the files left out.
    """
    if limit is None:
        return set()
    known = known or set()
    large = sorted(
        path
        for path, (_sha1, size) in files.items()
        if size > limit and path not in known
    )
    if not alone:
        tell_list(
            f"Not pushed, larger than the limit of TIM ({megabytes(limit)}); "
            "--large-files sends them:",
            [f"{path} ({megabytes(files[path][1])})" for path in large],
        )
    for path in large:
        del files[path]
    return set(large)


def upload_large_files(
    root: Path,
    config: dict[str, str],
    large: dict[str, tuple[str, int]],
    limit: int | None,
) -> None:
    """Send files that a push left out for their size, one request per file.

    The file is read from disk in parts as the body of the request, so it
    need not fit in memory nor in the request size limit of TIM. TIM
    attaches it as in a push.

    :param root: Root directory of the local TIM folder.
    :param config: Sync configuration dictionary with a single URL, and the key and pin.
    :param large: SHA-1 and size by relative path.
    :param limit: The largest file that TIM takes alone, or None.
    """
    print("Sending the files left out of the push for their size:")
    metadata = read_metadata(root)
    listed = {item["path"]: item for item in attachments_of(metadata)}
    source = metadata.get("source")
    # Without the machine id, an id may be of another file in another TIM.
    has_global_ids = isinstance(source, dict) and "machine_id" in source
    for path, (sha1, size) in sorted(large.items()):
        if limit is not None and size > limit:
            print(
                f"  {path} ({megabytes(size)}): not sent, larger than the "
                f"limit of TIM for one file ({megabytes(limit)})"
            )
            continue
        query = {"folder": config["folder"], "path": path, "sha1": sha1}
        if path in listed:
            query["documents"] = json.dumps(listed[path]["documents"])
            if has_global_ids:
                query["id"] = str(listed[path]["id"])
        if owner_path(path) is None:
            # The documents that have their own file of the name.
            folder, _, name = path.rpartition("/")
            not_to = sorted(
                f"{folder}/{own.parent.name}" if folder else own.parent.name
                for own in (root / folder / LOCAL_FILES_FOLDER).glob("*/*")
                if own.name == name
            )
            if not_to:
                query["not_to"] = json.dumps(not_to)
        try:
            status, body = post_file(
                config["url"],
                "/api/zip-transfer/upload",
                query,
                credentials(config),
                root / path,
            )
        except (OSError, http.client.HTTPException) as e:
            print(f"  {path}: failed: {e or type(e).__name__}")
            add_task("Try again with --large-files, as sending failed", [path])
            continue
        if status >= 400:
            print(f"  {path}: failed (HTTP {status}): {refusal_text(body)}")
            add_task("Try again with --large-files, as sending failed", [path])
            continue
        result = json_object(body) or {}
        attached = [str(i.get("document")) for i in dicts_in(result, "attached")]
        if attached:
            print(f"  {path} ({megabytes(size)}) -> {', '.join(attached)}")
        elif _result_list(result, "unchanged"):
            print(f"  {path}: TIM has it already")
        for item in dicts_in(result, "skipped"):
            print(f"  {path}: skipped: {item.get('reason')}")


def keep_local_urls(local: dict[str, Any], pulled: dict[str, Any]) -> None:
    """Keep the TIM URLs of the local metadata in pulled metadata.

    TIM writes only its own address there, so a pull with one of several
    URLs, or with an address that TIM knows by another name, would
    otherwise change the URLs of the folder.

    :param local: The local metadata.
    :param pulled: The pulled metadata; changed in place.
    """
    local_source, pulled_source = local.get("source"), pulled.get("source")
    if not isinstance(local_source, dict) or not isinstance(pulled_source, dict):
        return
    url = local_source.get("url")
    if isinstance(url, str) and url:
        pulled_source["url"] = url


def keep_local_exclude(local: dict[str, Any], pulled: dict[str, Any]) -> None:
    """Keep the exclusion pattern of the local metadata in pulled metadata.

    A pull sends the pattern joined with .timignore, and TIM writes what it
    got, which is not kept: .timignore is joined again at every transfer.

    :param local: The local metadata.
    :param pulled: The pulled metadata; changed in place.
    """
    exclude = local.get("exclude")
    if "exclude" not in pulled:
        return
    if isinstance(exclude, str) and exclude:
        pulled["exclude"] = exclude
    else:
        del pulled["exclude"]


def report_left_out_files(
    metadata: dict[str, Any], found: list[dict] | None = None
) -> None:
    """Tell which files TIM left out of a pull, and drop the size list
    and the lists of files that TIM could not read or that are not shown to
    everyone.

    The files left out for their size are not kept in the local metadata,
    so that the list is not pushed back.

    :param metadata: The pulled metadata; changed in place.
    :param found: If given, the entries of the list are added to it.
    """
    for key, title in (
        (
            "unavailable_files",
            "For information: {} missing from the disk of TIM, so not pulled. The "
            "documents work, but do not show them:",
        ),
        (
            "not_shown_files",
            "For information: {} not pulled, as documents outside the folder own "
            "them and not everyone may see them:",
        ),
    ):
        listed = dicts_in(metadata, key)
        metadata.pop(key, None)
        if not listed:
            continue
        names = []
        for item in sorted(listed, key=lambda i: str(i.get("document") or "")):
            document = f"{item['document']}: " if item.get("document") else ""
            names.append(f"{document}{item.get('path')} (id {item.get('id')})")
        count = "1 file is" if len(names) == 1 else f"{len(names)} files are"
        tell_list(title.format(count), names)
    left_out = dicts_in(metadata, "left_out_files")
    metadata.pop("left_out_files", None)
    if left_out:
        sized = [item for item in left_out if type(item.get("size")) is int]
        advice = "; --large-files fetches them" if found is None else ""
        tell_list(
            f"Left out of the pull by the size limits of TIM{advice}:",
            [f"{item.get('path')} ({megabytes(item['size'])})" for item in sized],
        )
        if found is not None:
            found.extend(sized)


# The field of a ZIP entry for its times in UTC (extended timestamp).
UTC_TIME_FIELD = 0x5455


def zip_entry(name: str, path: Path) -> zipfile.ZipInfo:
    """Make a ZIP entry with the modification time of a file or a folder.

    The normal time of an entry has no time zone, so the time is also given
    in UTC, as TIM does in its ZIPs.

    :param name: Name of the entry; that of a folder ends with "/".
    :param path: The file or the folder.
    :return: The entry.
    """
    modified = path.stat().st_mtime
    # The normal time is of the years 1980-2107; a file may be from 1970.
    local = min(
        max(datetime.fromtimestamp(modified), datetime(1980, 1, 1)),
        datetime(2107, 12, 31, 23, 59, 58),
    )
    info = zipfile.ZipInfo(name)
    info.date_time = (
        local.year,
        local.month,
        local.day,
        local.hour,
        local.minute,
        local.second,
    )
    if 0 <= modified < 2**32:
        info.extra = struct.pack("<HHBI", UTC_TIME_FIELD, 5, 1, int(modified))
    return info


def zip_entry_time(info: zipfile.ZipInfo) -> float:
    """Read the modification time of a ZIP entry.

    :param info: The entry.
    :return: Seconds since the epoch. Without a time in UTC, the time is
        taken as that of this computer.
    """
    data = info.extra
    while len(data) >= 4:
        tag, size = struct.unpack_from("<HH", data)
        if tag == UTC_TIME_FIELD and size >= 5 and len(data) >= 9 and data[4] & 1:
            return float(struct.unpack_from("<I", data, 5)[0])
        data = data[4 + size :]
    return datetime(*info.date_time).timestamp()


def build_push_zip(
    root: Path,
    leave_out: set[str] | None = None,
    manifest: dict[str, tuple[str, int]] | None = None,
    exclude: str | None = None,
) -> bytes:
    """Create an in-memory ZIP archive of local TIM content for pushing.

    :param root: Root directory of the extracted TIM folder.
    :param leave_out: Relative paths of files that TIM has already.
    :param manifest: SHA-1 and size by relative path of the files that may be
        attachments; listed in the ZIP so that TIM can use the files left out.
    :param exclude: The exclusion pattern for the metadata in the ZIP (see
        push_exclude), so that TIM keeps the items that it matches.
    :return: Raw ZIP file bytes.
    """
    leave_out = leave_out or set()
    buf = io.BytesIO()
    with zipfile.ZipFile(buf, "w", zipfile.ZIP_DEFLATED) as zf:
        if manifest:
            zf.writestr(
                FILES_MANIFEST_NAME, manifest_json(manifest, read_metadata(root))
            )
        for current, dirs, files in os.walk(root):
            cur_path = Path(current)
            rel_dir = cur_path.relative_to(root)
            dirs[:] = sorted(
                d for d in dirs if not should_ignore(rel_dir / d, root, True)
            )
            if rel_dir != Path("."):
                zinfo = zip_entry(rel_dir.as_posix() + "/", cur_path)
                zf.writestr(zinfo, b"")
            for filename in sorted(files):
                file_path = cur_path / filename
                rel_file = file_path.relative_to(root)
                if should_ignore(rel_file, root) or rel_file.as_posix() in leave_out:
                    continue
                zinfo = zip_entry(rel_file.as_posix(), file_path)
                data = file_path.read_bytes()
                if rel_file.as_posix() == METADATA_FILE:
                    data = _push_metadata(root, data, exclude)
                zf.writestr(zinfo, data)
    return buf.getvalue()


def _push_metadata(root: Path, data: bytes, exclude: str | None) -> bytes:
    """Return the metadata to send in a push.

    It gets the given exclusion pattern, and each document whose local file
    has the SHA-1 that TIM gave it in the last pull gets unchanged_since_base,
    so that TIM does not merge it. The mark is removed from the others. The
    items that .timignore leaves out are dropped, so that TIM does not
    take them for items deleted here.

    :param root: Root directory of the local TIM folder.
    :param data: The local metadata file.
    :param exclude: The pattern, or None to keep the one in the metadata.
    :return: The metadata to send.
    """
    metadata = json_object(data)
    if metadata is None:
        return data
    if exclude is not None:
        metadata["exclude"] = exclude
    items = metadata.get("items")
    if isinstance(items, list):
        items = metadata["items"] = [
            item
            for item in items
            if not (
                isinstance(item, dict)
                and isinstance(item.get("path"), str)
                and item["path"]
                and is_ignored_by_rules(
                    root, item["path"], item.get("type") == "folder"
                )
            )
        ]
    for item in dicts_in(metadata, "items"):
        if item.get("type") != "document":
            continue
        item.pop("unchanged_since_base", None)
        sha1, path = item.get("sha1"), item.get("path")
        if isinstance(sha1, str) and isinstance(path, str) and path:
            file = root / path
            if file.is_file() and hashlib.sha1(file.read_bytes()).hexdigest() == sha1:
                item["unchanged_since_base"] = True
    return json.dumps(metadata, ensure_ascii=False, indent=2).encode("utf-8")


def encode_multipart(
    fields: dict[str, str], files: dict[str, tuple[str, bytes]] | None = None
) -> tuple[str, bytes]:
    """Encode form fields and optional files as multipart/form-data.

    :param fields: Form text fields.
    :param files: Optional mapping of field name to (filename, content).
    :return: Tuple of (Content-Type header value, encoded body bytes).
    """
    boundary = f"----timsync-{uuid.uuid4().hex}"
    body = io.BytesIO()
    for name, value in fields.items():
        body.write(f"--{boundary}\r\n".encode("utf-8"))
        body.write(
            f'Content-Disposition: form-data; name="{name}"\r\n\r\n'.encode("utf-8")
        )
        body.write(value.encode("utf-8"))
        body.write(b"\r\n")
    if files:
        for name, (filename, content) in files.items():
            body.write(f"--{boundary}\r\n".encode("utf-8"))
            body.write(
                f'Content-Disposition: form-data; name="{name}"; filename="{filename}"\r\n'
                "Content-Type: application/zip\r\n\r\n".encode("utf-8")
            )
            body.write(content)
            body.write(b"\r\n")
    body.write(f"--{boundary}--\r\n".encode("utf-8"))
    return f"multipart/form-data; boundary={boundary}", body.getvalue()


def post_multipart(
    base_url: str,
    endpoint: str,
    fields: dict[str, str],
    files: dict[str, tuple[str, bytes]] | None = None,
    sink: BinaryIO | None = None,
    timeout: float = 600,
) -> tuple[int, bytes]:
    """Send a multipart POST request to TIM using the standard library.

    :param base_url: Base URL of the TIM server.
    :param endpoint: API path relative to the base URL.
    :param fields: Form fields to send.
    :param files: Optional files to upload.
    :param sink: If given, a response with status 200 is written to it in
        parts instead of being read into memory, and the body returned is
        empty.
    :param timeout: Seconds to wait for an answer.
    :return: Tuple of (HTTP status code, response body bytes).
    """
    content_type, body = encode_multipart(fields, files)
    conn, prefix = open_connection(base_url, timeout)
    try:
        conn.request(
            "POST",
            f"{prefix}{endpoint}",
            body=body,
            headers={
                "Content-Type": content_type,
                "Content-Length": str(len(body)),
            },
        )
        resp = conn.getresponse()
        if sink is not None and resp.status == 200:
            while chunk := resp.read(1024 * 1024):
                sink.write(chunk)
            return resp.status, b""
        return resp.status, resp.read()
    finally:
        conn.close()


def is_local_host(host: str) -> bool:
    """Tell whether a host is this computer or in the local network.

    A name is resolved, and all of its addresses must be local.

    :param host: Host name or IP address, without a port.
    :return: True for localhost, a loopback, private or link-local address,
        and a name whose addresses are all such.
    """
    if host.lower() == "localhost":
        return True
    try:
        addresses = [ipaddress.ip_address(host)]
    except ValueError:
        try:
            infos = socket.getaddrinfo(host, None)
        except OSError:
            return False
        # The address may have a zone, as fe80::1%eth0.
        addresses = [
            ipaddress.ip_address(str(info[4][0]).split("%")[0]) for info in infos
        ]
    return bool(addresses) and all(
        a.is_loopback or a.is_private or a.is_link_local for a in addresses
    )


def open_connection(
    base_url: str, timeout: float = 600
) -> tuple[http.client.HTTPConnection, str]:
    """Open a connection to TIM.

    :param base_url: Base URL of the TIM server.
    :param timeout: Seconds to wait for an answer: the first sync of a big
        folder may take minutes before TIM answers anything.
    :return: The connection and the path prefix of the URL.
    :raises SystemExit: If the URL is not of TIM, or is http to another
        host than this computer or one in the local network: http sends the
        API key and the PIN as they are.
    """
    parsed = urllib.parse.urlsplit(base_url)
    if parsed.scheme not in ("http", "https") or not parsed.netloc:
        raise SystemExit(f"Invalid TIM URL: {base_url}")
    if parsed.scheme == "http" and not is_local_host(parsed.hostname or ""):
        raise SystemExit(
            f"Use https in {base_url}: http is allowed only to this computer "
            "or the local network."
        )
    conn_cls = (
        http.client.HTTPSConnection
        if parsed.scheme == "https"
        else http.client.HTTPConnection
    )
    return conn_cls(parsed.netloc, timeout=timeout, blocksize=1024 * 1024), (
        parsed.path.rstrip("/")
    )


def post_file(
    base_url: str,
    endpoint: str,
    query: dict[str, str],
    credentials: dict[str, str],
    path: Path,
) -> tuple[int, bytes]:
    """Send a file as the body of a POST request, read from disk in parts.

    The credentials go in the Authorization header, which proxies do not
    log, and the other fields in the query.

    :param base_url: Base URL of the TIM server.
    :param endpoint: API path relative to the base URL.
    :param query: Query fields.
    :param credentials: username, key and pin.
    :param path: The file.
    :return: Tuple of (HTTP status code, response body bytes).
    """
    conn, prefix = open_connection(base_url)
    auth = base64.b64encode(json.dumps(credentials).encode("utf-8")).decode("ascii")
    try:
        try:
            with path.open("rb") as body:
                conn.request(
                    "POST",
                    f"{prefix}{endpoint}?{urllib.parse.urlencode(query)}",
                    body=body,
                    headers={
                        "Content-Type": "application/octet-stream",
                        "Content-Length": str(path.stat().st_size),
                        "Authorization": f"TimTransfer {auth}",
                    },
                )
        except (OSError, http.client.HTTPException) as e:
            # TIM refuses a file before reading it and closes the connection;
            # its answer may have arrived.
            try:
                resp = conn.getresponse()
                return resp.status, resp.read()
            except (OSError, http.client.HTTPException):
                raise e from None
        resp = conn.getresponse()
        return resp.status, resp.read()
    finally:
        conn.close()


def keep_protected_items(
    local: dict[str, Any], pulled: dict[str, Any], protected: set[str]
) -> None:
    """Keep the local metadata items of protected paths in pulled metadata.

    A protected document keeps its local file, so it must also keep its old
    Base (doc_id and version). Otherwise, the next push would treat TIM's
    newer changes as reverted by the local file.

    :param local: The local metadata.
    :param pulled: The pulled metadata; changed in place.
    :param protected: Relative paths whose local files are kept.
    """
    old = {path: item for item, path in items_with_paths(local) if path in protected}
    if protected:
        pulled["items"] = [
            item
            for item in pulled["items"]
            if not (isinstance(item, dict) and item.get("path") in protected)
        ] + [old[path] for path in sorted(old)]


def items_with_paths(metadata: dict[str, Any]) -> list[tuple[dict[str, Any], str]]:
    """List the items of a metadata that have a path.

    :param metadata: The metadata.
    :return: The items and their paths.
    """
    return [
        (item, item["path"])
        for item in dicts_in(metadata, "items")
        if isinstance(item.get("path"), str) and item["path"]
    ]


# The header line of a block, and the id in it.
BLOCK_ID = re.compile(rb'\s*\bid="[^"\n]*"')


def without_block_ids(text: bytes) -> list[bytes]:
    """Return the lines of a document without the ids of its blocks.

    :param text: The content of the document.
    :return: The lines that are not empty.
    """
    lines: list[bytes] = []
    for line in text.splitlines():
        if line.startswith(b"#-"):
            line = BLOCK_ID.sub(b"", line, count=1).replace(b"{ ", b"{")
            line = line.replace(b"{}", b"")
        if line.strip():
            lines.append(line.rstrip())
    # The first block needs no header line; TIM adds it for the id.
    return lines[1:] if lines[:1] == [b"#-"] else lines


def ignores_case(root: Path) -> bool:
    """Tell whether the names Koti and koti are the same file, as in Windows.

    :param root: An existing folder.
    :return: True if the case of the letters does not matter there.
    """
    # The suffix is one of IGNORED_SUFFIXES.
    with tempfile.NamedTemporaryFile(prefix=".TIM-", suffix=".part", dir=root) as f:
        path = Path(f.name)
        return path.with_name(path.name.lower()).exists()


def with_parents(name: str) -> list[str]:
    """List a path of a ZIP and the folders above it, the topmost first.

    :param name: The path; that of a folder may end with a slash.
    :return: The paths without a trailing slash.
    """
    parts = name.rstrip("/").split("/")
    return ["/".join(parts[: i + 1]) for i in range(len(parts))]


def told_file_paths(zf: zipfile.ZipFile) -> list[str]:
    """List the files that the metadata of a pulled ZIP tells about.

    TIM leaves out of the ZIP the files that are the same here and those that
    are too large, but they have their places here too.

    :param zf: The pulled ZIP.
    :return: The paths of the files, whether they are in the ZIP or not.
    """
    metadata = zip_metadata(zf)
    return [
        item["path"]
        for key in ("attachments", "left_out_files")
        for item in dicts_in(metadata, key)
        if isinstance(item.get("path"), str)
    ]


def settle_letter_case(root: Path, names: list[str]) -> set[str]:
    """Fit the paths of TIM to a disk that ignores the case of letters.

    A file or folder here whose name TIM has only in another case is renamed as
    in TIM. If TIM has both Koti and koti, only one can be here: the one
    that is here already, or else the first.

    :param root: Root directory of the local TIM folder.
    :param names: Paths in the ZIP and in its metadata.
    :return: The paths that cannot be here, as another one has their place.
    """
    if not ignores_case(root):
        return set()
    in_zip = list(dict.fromkeys(p for name in names for p in with_parents(name)))
    known = set(in_zip)
    chosen: dict[str, str] = {}
    here: list[str] = []
    for current, dirs, files in os.walk(root):
        rel_dir = Path(current).relative_to(root)
        dirs[:] = sorted(d for d in dirs if not should_ignore(rel_dir / d, root, True))
        here.extend((rel_dir / name).as_posix() for name in (*dirs, *sorted(files)))
    for path in here:
        if path in known:
            chosen[path.lower()] = path
    for path in in_zip:
        chosen.setdefault(path.lower(), path)
    for path in here:
        wanted = chosen.get(path.lower())
        if wanted is not None and wanted != path:
            # The folders above it were renamed already.
            target = root / wanted
            os.rename(target.with_name(path.rsplit("/", 1)[-1]), target)
    return {
        name
        for name in names
        if any(chosen[path.lower()] != path for path in with_parents(name))
    }


class SentFiles:
    """The local files as they were sent to TIM, to find those edited since."""

    def __init__(self, archive: bytes, files: dict[str, tuple[str, int]]) -> None:
        """Remember what was sent.

        :param archive: The ZIP that was sent.
        :param files: SHA-1 and size by path of the files that may be
            attachments, also of those left out of the ZIP.
        """
        self.zip = zipfile.ZipFile(io.BytesIO(archive))
        self.names = set(self.zip.namelist())
        self.files = files

    def edited(self, name: str, local: bytes) -> bool:
        """Tell whether a local file is not as it was sent.

        :param name: Relative path of the file.
        :param local: Its content now.
        :return: True if it was edited or made after the ZIP.
        """
        if name in self.names:
            return self.zip.read(name) != local
        sha1, _ = self.files.get(name, (None, 0))
        return sha1 != hashlib.sha1(local).hexdigest()

    def is_in_tim(self, name: str, data: bytes) -> bool:
        """Tell whether TIM has just what was sent, except for new block ids.

        :param name: Relative path of the file.
        :param data: Its content in TIM.
        :return: True if TIM has no other changes.
        """
        if name not in self.names:
            return False
        sent = self.zip.read(name)
        return sent == data or without_block_ids(sent) == without_block_ids(data)


def new_backup_folder(root: Path) -> Path:
    """Name the folder for the files that this run replaces.

    :param root: Root directory of the local TIM folder.
    :return: A folder that does not exist yet; it is made for the first file.
    """
    name = datetime.now().strftime(BACKUP_NAME_FORMAT)
    folder = root / LOCAL_BACKUP_DIR / name
    number = 2
    while folder.exists():
        folder = folder.with_name(f"{name}-{number}")
        number += 1
    return folder


def delete_old_backups(root: Path) -> None:
    """Delete the backup folders older than BACKUP_DAYS, but keep always the
    BACKUPS_KEPT newest ones. Other files there are left alone.

    :param root: Root directory of the local TIM folder.
    """
    backups = root / LOCAL_BACKUP_DIR
    if not backups.is_dir():
        return
    found: list[tuple[datetime, int, Path]] = []
    for folder in backups.iterdir():
        match = BACKUP_NAME.fullmatch(folder.name)
        if match is None or folder.is_symlink() or not folder.is_dir():
            continue
        try:
            made = datetime.strptime(match.group(1), BACKUP_NAME_FORMAT)
        except ValueError:
            continue
        found.append((made, int((match.group(2) or "-1")[1:]), folder))
    limit = datetime.now() - timedelta(days=BACKUP_DAYS)
    for made, _, folder in sorted(found, reverse=True)[BACKUPS_KEPT:]:
        if made < limit:
            shutil.rmtree(folder, ignore_errors=True)


def _back_up(folder: Path, name: str, data: bytes) -> None:
    """Write a previous local version of a file.

    :param folder: The backup folder of this run (new_backup_folder).
    :param name: Relative path of the file.
    :param data: Its content.
    """
    copy = folder / name
    copy.parent.mkdir(parents=True, exist_ok=True)
    copy.write_bytes(data)


def remove_local_only_files(
    root: Path,
    keep: set[str],
    backups: Path | None = None,
    documents: set[str] | None = None,
) -> list[str]:
    """Move synchronized local files that are not in keep under LOCAL_BACKUP_DIR.

    Only files that a push would send are considered, and not files that
    may be attachments (see local_files): those are moved only if they are
    known as documents, are Markdown, or are in local.files and their document is
    not in keep. Folders left empty
    and not in keep are removed.

    :param root: Root directory of the local TIM folder.
    :param keep: Relative paths of the pulled files and folders (folders
        without a trailing slash).
    :param backups: The backup folder of this run; a new one if None.
    :param documents: Relative paths of the documents of the earlier metadata.
    :return: Relative paths of the moved files.
    """
    backups = backups or new_backup_folder(root)
    moved: list[str] = []
    listed = {item["path"] for item in attachments_of(read_metadata(root))}
    folders: list[Path] = []
    for current, dirs, files in os.walk(root):
        cur_path = Path(current)
        rel_dir = cur_path.relative_to(root)
        dirs[:] = sorted(d for d in dirs if not should_ignore(rel_dir / d, root, True))
        if rel_dir != Path("."):
            folders.append(rel_dir)
        for name in sorted(files):
            rel = rel_dir / name
            if should_ignore(rel, root) or rel.as_posix() in keep:
                continue
            # A pull does not bring a file that the local folder has with
            # the same content, so an attachment is kept.
            owner = owner_path(rel.as_posix())
            if owner is not None:
                # The files of a document go with it.
                if owner in keep or rel.as_posix() in listed:
                    continue
            elif (
                rel.as_posix() not in (documents or ())
                and (LOCAL_FILES_FOLDER in rel.parts or not name.endswith(".md"))
                and (is_file_name(rel.as_posix()) or is_binary(cur_path / name))
            ):
                continue
            path = cur_path / name
            _back_up(backups, rel.as_posix(), path.read_bytes())
            path.unlink()
            moved.append(rel.as_posix())
    for rel_dir in reversed(folders):
        path = root / rel_dir
        if rel_dir.as_posix() not in keep and not any(path.iterdir()):
            path.rmdir()
    return sorted(moved)


def remove_local_files(
    root: Path, paths: set[str], backups: Path | None = None
) -> list[str]:
    """Move the given local files under LOCAL_BACKUP_DIR.

    :param root: Root directory of the local TIM folder.
    :param paths: Relative file paths; missing files and paths outside root
        are ignored.
    :param backups: The backup folder of this run; a new one if None.
    :return: Relative paths of the moved files.
    """
    backups = backups or new_backup_folder(root)
    moved: list[str] = []
    resolved_root = root.resolve()
    for rel in sorted(paths):
        path = (root / rel).resolve()
        if resolved_root not in path.parents or not path.is_file():
            continue
        _back_up(backups, rel, path.read_bytes())
        path.unlink()
        moved.append(rel)
    return moved


def files_of(root: Path, documents: set[str]) -> set[str]:
    """List the files in the folders of documents in local.files.

    :param root: Root directory of the local TIM folder.
    :param documents: Relative paths of the documents.
    :return: Relative paths of the files, without those that the metadata lists,
        as another document may use them.
    """
    listed = {item["path"] for item in attachments_of(read_metadata(root))}
    return {
        rel
        for rel, _path in candidate_files(root)
        if owner_path(rel) in documents and rel not in listed
    }


def files_layout(
    metadata: dict[str, Any], files: Iterable[str], documents: Iterable[str]
) -> str:
    """Tell where the files that are new here are put.

    The files documents do not count, as their files may be beside them in both.

    :param metadata: The local metadata.
    :param files: Relative paths of the local files that may be attachments.
    :param documents: Relative paths of the documents.
    :return: FLAT or FOLDERS: as the metadata tells, or else as most of the
        files that it lists are. If it lists none, as in a folder made by hand, as
        the files are that are in the folders of the documents.
    """
    layout = metadata.get(LAYOUT_KEY)
    if layout in (FLAT, FOLDERS):
        return str(layout)
    places = [
        owner_path(item["path"]) is None
        for item in attachments_of(metadata)
        if any(path.rsplit("/", 1)[-1] != "files" for path in item["documents"])
    ]
    if not places:
        folders = {
            path.rpartition("/")[0]
            for path in documents
            if path.rsplit("/", 1)[-1] != "files"
        }
        places = [
            owner_path(path) is None
            for path in files
            if beside_document(path).rpartition("/")[0] in folders
        ]
    return FLAT if 2 * sum(places) > len(places) else FOLDERS


def has_id_name(item: dict[str, Any]) -> bool:
    """Tell whether the name of a file has its id.

    TIM names so the files that the documents refer to only by the id.

    :param item: The attachment in the metadata.
    :return: True if the name is <id>_<name>.
    """
    return str(item["path"].rsplit("/", 1)[-1]).startswith(f"{item['id']}_")


class LocalPlaces:
    """Chooses the local places of the files of a pulled ZIP.

    In the ZIP, they are in the folders of their documents in local.files. A
    file that is here already stays where it is, and a new version goes to the
    place of the old one. A new file goes where files_layout tells, but not in the
    place of another file.
    """

    def __init__(
        self,
        root: Path,
        pulled: dict[str, Any],
        sha1s: dict[str, str],
    ) -> None:
        """Find out what is here.

        :param root: Root directory of the local TIM folder.
        :param pulled: The metadata of the ZIP.
        :param sha1s: SHA-1 of the files of TIM by path in the ZIP, those
            that are known.
        """
        self.root = root
        self.sha1s = sha1s
        local = read_metadata(root)
        self.here = {path: sha1 for path, (sha1, _) in local_files(root, False).items()}
        self.layout = files_layout(
            local,
            self.here,
            [
                item["path"]
                for item in dicts_in(pulled, "items")
                if item.get("type") == "document" and isinstance(item.get("path"), str)
            ],
        )
        self.listed = attachments_of(local)
        # The documents that this pull leaves out may use the file too.
        self.left_out = {
            item["id"]: [d for d in item["documents"] if is_ignored_by_rules(root, d)]
            for item in self.listed
        }
        self.old_places = {item["id"]: item["path"] for item in reversed(self.listed)}
        self.pulled = attachments_of(pulled)
        self.pulled_names = {
            item["id"]: item["path"].rsplit("/", 1)[-1] for item in self.pulled
        }
        self.items = {
            path.lower()
            for _, path in items_with_paths(pulled) + items_with_paths(local)
        }
        # What each place chosen gets, by the path in lower case.
        self.taken: dict[str, str | None] = {}

    def is_right(self, path: str, item: dict[str, Any]) -> bool:
        """Tell whether a place is one where TIM takes a file to its documents.

        :param path: The place.
        :param item: The attachment in the pulled metadata.
        :return: False if the place is ignored, in the folder of a document that
            does not have the file, or beside other documents than those that have.
        """
        if is_ignored_by_rules(self.root, path):
            return False
        documents = [*item["documents"], *self.left_out.get(item["id"], [])]
        owner = owner_path(path)
        if owner is not None:
            return owner in documents
        folder = path.rpartition("/")[0]
        return any(d.rpartition("/")[0] == folder for d in documents)

    def old_place(self, item: dict[str, Any]) -> str | None:
        """Find the place of a file by its id, or that of its previous version.

        :param item: The attachment in the pulled metadata.
        :return: The place, or None if there is none that is right.
        """
        zip_path = item["path"]
        name = zip_path.rsplit("/", 1)[-1]
        sha1 = self.sha1s.get(zip_path)
        old = self.old_places.get(item["id"])
        if old is not None and not self.is_right(old, item):
            old = None
        if old in self.here:
            return self.named_place(old, item)
        for path in [own_file_path(d, name) for d in item["documents"]]:
            if path in self.here and self.is_right(path, item):
                return path
        # Put here by hand, or got from another TIM, where it has another id.
        own_name = name.removeprefix(f"{item['id']}_")
        for a_name in dict.fromkeys((name, own_name)):
            places = [own_file_path(d, a_name) for d in item["documents"]]
            folder = beside_document(zip_path).rpartition("/")[0]
            for path in [*places, f"{folder}/{a_name}" if folder else a_name]:
                if (
                    sha1 is not None
                    and self.here.get(path) == sha1
                    and self.is_right(path, item)
                ):
                    return path
        for other in self.listed:
            path = other["path"]
            if (
                path in self.here
                and path.rsplit("/", 1)[-1] == name
                and set(other["documents"]) & set(item["documents"])
                and self.pulled_names.get(other["id"]) != name
                and self.is_right(path, item)
            ):
                return str(path)
        # Removed here, but TIM has it.
        return self.named_place(old, item) if old is not None else None

    def named_place(self, old: str, item: dict[str, Any]) -> str | None:
        """Give a file in its old place the name that it has now.

        :param old: The old place.
        :param item: The attachment in the pulled metadata.
        :return: The place, or None if the file needs another one.
        """
        name = item["path"].rsplit("/", 1)[-1]
        folder, _, old_name = old.rpartition("/")
        if old_name == name:
            return old
        if old_name == f"{item['id']}_{name}":
            # It had this name because another file had its own name. Now it has a
            # place of its own, unless it was edited here.
            edited = self.here.get(old) not in (None, self.sha1s.get(item["path"]))
            return old if edited else None
        # The documents refer to it by its id, so here it can keep the name that it
        # has, unless another one needs that (see choose).
        return old

    def is_free(self, path: str, item: dict[str, Any]) -> bool:
        """Tell whether a new file can be put beside the documents.

        :param path: The place.
        :param item: The attachment in the pulled metadata.
        :return: False if it is ignored or something else is there.
        """
        sha1 = self.sha1s.get(item["path"])
        return (
            path.lower() not in self.items
            and not should_ignore(Path(path), self.root)
            and path != METADATA_FILE
            and (path not in self.here or self.here[path] == sha1)
            and (path in self.here or not (self.root / path).exists())
        )

    def choose(self) -> dict[str, str]:
        """Choose the places.

        :return: The local path of each file by its path in the ZIP.
        """
        chosen: dict[str, str] = {}
        new: list[dict[str, Any]] = []
        # The files that the documents refer to by their names come first.
        for item in sorted(self.pulled, key=has_id_name):
            name = item["path"].rsplit("/", 1)[-1]
            old = self.old_place(item)
            if old is None:
                new.append(item)
                continue
            folder = old.rpartition("/")[0]
            for place in (old, f"{folder}/{name}" if folder else name):
                if self.take(place, item):
                    chosen[item["path"]] = place
                    break
            else:
                new.append(item)
        for item in new:
            zip_path = item["path"]
            beside = beside_document(zip_path)
            folder, _, name = zip_path.rpartition("/")
            renamed = f"{item['id']}_{name}"
            if (
                self.layout == FLAT
                and self.is_free(beside, item)
                and self.take(beside, item)
            ):
                chosen[zip_path] = beside
            elif self.take(zip_path, item):
                chosen[zip_path] = zip_path
            else:
                chosen[zip_path] = f"{folder}/{renamed}" if folder else renamed
        return chosen

    def take(self, path: str, item: dict[str, Any]) -> bool:
        """Reserve a place for a file.

        :param path: The place.
        :param item: The attachment in the pulled metadata.
        :return: False if another file with other content has the place.
        """
        sha1 = self.sha1s.get(item["path"])
        key = path.lower()
        if key in self.taken and (sha1 is None or self.taken[key] != sha1):
            return False
        self.taken[key] = sha1
        return True


def place_files(root: Path, zip_bytes: bytes) -> tuple[bytes, dict[str, str]]:
    """Change the paths of the files in a pulled ZIP to their local places.

    A file that TIM left out, because it is here in another place, is added
    from there.

    :param root: Root directory of the local TIM folder.
    :param zip_bytes: The pulled ZIP.
    :return: The ZIP with the local paths, also in its metadata, and the files that
        got another place: the new path by the old one.
    """
    with zipfile.ZipFile(io.BytesIO(zip_bytes)) as zf:
        metadata = zip_metadata(zf)
        names = set(zf.namelist())
        pulled = attachments_of(metadata)
        if not pulled:
            return zip_bytes, {}
        sha1s = {
            item["path"]: hashlib.sha1(zf.read(item["path"])).hexdigest()
            for item in pulled
            if item["path"] in names
        }
        if FILES_MANIFEST_NAME in names:
            known = {"files": json.loads(zf.read(FILES_MANIFEST_NAME))}
            for entry in dicts_in(known, "files"):
                sha1s.setdefault(str(entry.get("path")), str(entry.get("sha1")))
        places = LocalPlaces(root, metadata, sha1s)
        chosen = places.choose()
        by_sha1 = {sha1: path for path, sha1 in places.here.items()}
        metadata[LAYOUT_KEY] = places.layout
        for key in ("attachments", "left_out_files", "unavailable_files"):
            for item in dicts_in(metadata, key):
                item["path"] = chosen.get(str(item.get("path")), item.get("path"))
        moved: dict[str, str] = {}
        targets = set(chosen.values())
        new_paths = {item["id"]: item["path"] for item in pulled}
        for item in places.listed:
            # A file may have been in several places, but TIM gives it once. The
            # others must go, or the next push would attach them as new files.
            old, new = item["path"], new_paths.get(item["id"])
            if (
                new is not None
                and old in places.here
                and old not in targets
                and not is_ignored_by_rules(root, old)
            ):
                moved[old] = new
        buffer = io.BytesIO()
        with zipfile.ZipFile(buffer, "w", zipfile.ZIP_DEFLATED) as out:
            written: set[str] = set()
            for info in zf.infolist():
                target = chosen.get(info.filename, info.filename)
                if info.filename == FILES_MANIFEST_NAME or target in written:
                    continue
                written.add(target)
                data = zf.read(info)
                if info.filename == METADATA_FILE:
                    text = json.dumps(metadata, ensure_ascii=False, indent=2)
                    data = text.encode("utf-8")
                copy = zipfile.ZipInfo(target, info.date_time)
                copy.extra = info.extra
                copy.external_attr = info.external_attr
                copy.compress_type = info.compress_type
                out.writestr(copy, data)
            for path, target in sorted(chosen.items()):
                sha1 = sha1s.get(path, "")
                if target in written or (root / target).exists() or sha1 not in by_sha1:
                    continue
                written.add(target)
                source = root / by_sha1[sha1]
                out.writestr(zip_entry(target, source), source.read_bytes())
    return buffer.getvalue(), moved


def layout_here(root: Path, metadata: dict[str, Any]) -> str:
    """Tell where the files of the documents are in the local folder.

    :param root: Root directory of the local TIM folder.
    :param metadata: The local metadata.
    :return: FLAT or FOLDERS, see files_layout.
    """
    return files_layout(
        metadata, [rel for rel, _ in candidate_files(root)], documents_of(metadata)
    )


def documents_of(metadata: dict[str, Any]) -> list[str]:
    """List the documents of a metadata.

    :param metadata: The metadata.
    :return: Their relative paths.
    """
    return [
        path
        for item, path in items_with_paths(metadata)
        if item.get("type") == "document"
    ]


def in_layout(path: str, layout: str, documents: Iterable[str]) -> bool:
    """Tell whether a file is where its layout puts it.

    :param path: Relative path of the file.
    :param layout: FLAT or FOLDERS.
    :param documents: Relative paths of all documents.
    :return: True if it is. The files of a files document that is the only
        document of its folder are beside it in both.
    """
    if layout == FLAT:
        return owner_path(path) is None
    folder = path.rpartition("/")[0]
    names = {d.rsplit("/", 1)[-1] for d in documents if d.rpartition("/")[0] == folder}
    return owner_path(path) is not None or names == {"files"}


class LayoutChange:
    """Moves the files of the documents to the places of the other layout."""

    def __init__(self, root: Path, layout: str) -> None:
        """Read what is here.

        :param root: Root directory of the local TIM folder.
        :param layout: FLAT or FOLDERS.
        """
        self.root = root
        self.layout = layout
        self.metadata = read_metadata(root)
        self.documents = documents_of(self.metadata)
        self.cache = read_hash_cache(root)
        self.items = {path.lower() for _, path in items_with_paths(self.metadata)}
        self.listed: dict[str, list[dict[str, Any]]] = {}
        for item in attachments_of(self.metadata):
            self.listed.setdefault(item["path"], []).append(item)
        self.moved: dict[str, str] = {}
        """The new path of each file by the old one; the last, if it has several."""
        self.failed: list[str] = []

    def run(self) -> None:
        """Move the files that TIM has, and remember the layout.

        What is moved before an interruption is saved, and a new run does the rest.
        """
        try:
            for path, items in list(self.listed.items()):
                if in_layout(path, self.layout, self.documents):
                    continue
                if not is_ignored_by_rules(self.root, path):
                    self.move(path, items)
        finally:
            self.metadata[LAYOUT_KEY] = self.layout
            for key in ("left_out_files", "unavailable_files"):
                for item in dicts_in(self.metadata, key):
                    path = str(item.get("path"))
                    item["path"] = self.moved.get(path, item.get("path"))
            save_metadata(self.root, self.metadata)
            save_hash_cache(self.root, self.cache)
            remove_empty_file_folders(self.root)

    def move(self, path: str, items: list[dict[str, Any]]) -> None:
        """Move a file. If it is several files in TIM, each gets a copy.

        :param path: The old path.
        :param items: The attachments in the metadata that have the path.
        """
        source = self.root / path
        # If it is not here, maybe an interrupted run moved it.
        sha1 = file_sha1(source) if source.is_file() else None
        stays = False
        for item in items:
            place = self.new_place(item, sha1)
            if place is None:
                stays = True
                continue
            target = self.root / place
            try:
                if sha1 is not None and not target.exists():
                    target.parent.mkdir(parents=True, exist_ok=True)
                    part = target.with_name(target.name + ".tim.part")
                    try:
                        shutil.copy2(source, part)
                        os.replace(part, target)
                    finally:
                        part.unlink(missing_ok=True)
            except OSError as e:
                print(f"{path}: {e}")
                stays = True
                continue
            # The cache tells also whether the file was edited after it was sent.
            if path in self.cache:
                self.cache[place] = self.cache[path]
            item["path"] = place
            self.moved[path] = place
        if stays:
            self.failed.append(path)
            return
        self.cache.pop(path, None)
        try:
            source.unlink(missing_ok=True)
        except OSError as e:
            print(f"{path}: {e}")
            self.failed.append(path)

    def new_place(self, item: dict[str, Any], sha1: str | None) -> str | None:
        """Choose the place of a file in the new layout.

        :param item: The attachment in the metadata.
        :param sha1: SHA-1 of the file, or None if it is not in the old place.
        :return: The place, or None if the file must stay where it is.
        """
        path = item["path"]
        folder, _, name = path.rpartition("/")
        if self.layout == FLAT:
            places = [beside_document(path)]
        else:
            owners = sorted(
                item["documents"], key=lambda d: d.rpartition("/")[0] != folder
            )
            places = [
                own_file_path(owner, a_name)
                for owner in owners[:1]
                for a_name in (name, f"{item['id']}_{name}")
            ]
        for place in places:
            target = self.root / place
            if place.lower() in self.items or is_ignored_by_rules(self.root, place):
                continue
            if sha1 is None:
                if target.is_file() and place not in self.listed:
                    return place
            elif target.is_file():
                if file_sha1(target) == sha1:
                    return place
            elif not target.exists() and place not in self.listed:
                return place
        return None


def change_layout(root: Path, layout: str) -> None:
    """Move the files of the documents to another layout and tell what was done.

    :param root: Root directory of the local TIM folder.
    :param layout: FLAT or FOLDERS.
    """
    change = LayoutChange(root, layout)
    change.run()
    print(f"Files of the documents: {LAYOUT_TEXTS[layout]}. Moved: {len(change.moved)}")
    tell_list(None, [f"{old} -> {new}" for old, new in sorted(change.moved.items())])
    kept = [path for path in sorted(change.failed) if (root / path).exists()]
    tell_list(
        "Not moved, as the new place is taken or the file could not be moved:", kept
    )
    others = [
        rel
        for rel, _ in candidate_files(root)
        if rel not in kept
        and rel.lower() not in change.items
        and rel not in {item["path"] for item in attachments_of(change.metadata)}
        and not in_layout(rel, layout, change.documents)
    ]
    tell_list("Not moved, as these are not files of the documents in TIM:", others)


def ask_layout(root: Path) -> None:
    """Ask in a setup where the files of the documents are put, and move them.

    :param root: Root directory of the local TIM folder.
    """
    metadata = read_metadata(root)
    current = layout_here(root, metadata)
    print("Images and other files of the documents can be")
    for name, text in LAYOUT_TEXTS.items():
        print(f"  {name}: {text}")
    answer = ""
    while answer not in LAYOUT_TEXTS:
        answer = prompt_value("Place of the files, flat or folders", current).lower()
    if answer != current:
        change_layout(root, answer)
    elif metadata.get(LAYOUT_KEY) != answer:
        metadata[LAYOUT_KEY] = answer
        save_metadata(root, metadata)


def remove_moved_files(root: Path, moved: dict[str, str]) -> None:
    """Remove the files that a pull put in another place, from the old place.

    :param root: Root directory of the local TIM folder.
    :param moved: The new path by the old one. A file that does not have the same
        content in both is kept.
    """
    for old, new in moved.items():
        source, target = root / old, root / new
        if (
            source.is_file()
            and target.is_file()
            and not os.path.samefile(source, target)
            and file_sha1(source) == file_sha1(target)
        ):
            source.unlink()
    remove_empty_file_folders(root)


def remove_empty_file_folders(root: Path) -> None:
    """Remove the empty folders of documents in local.files, and it if empty.

    :param root: Root directory of the local TIM folder.
    """
    for current, dirs, _files in os.walk(root):
        rel_dir = Path(current).relative_to(root)
        dirs[:] = [d for d in dirs if not should_ignore(rel_dir / d, root, True)]
        if LOCAL_FILES_FOLDER not in dirs:
            continue
        dirs.remove(LOCAL_FILES_FOLDER)
        place = Path(current) / LOCAL_FILES_FOLDER
        for folder in [*(d for d in place.iterdir() if d.is_dir()), place]:
            if not any(folder.iterdir()):
                folder.rmdir()


def extract_pull_zip(
    root: Path,
    zip_bytes: bytes,
    protected: set[str] | None = None,
    backup: set[str] | None = None,
    force: bool = False,
    left_out: list[dict] | None = None,
    without_files: bool = False,
    backups: Path | None = None,
    sent: SentFiles | None = None,
    edited: list[str] | None = None,
) -> tuple[list[str], list[str]]:
    """Extract pulled TIM content into the working directory.

    Only files whose content differs are written, so unchanged files keep
    their modification times. Files of protected paths are not overwritten;
    their TIM version is written under REMOTE_COPY_DIR instead, and their
    metadata items are kept. Files of backup paths are updated normally, but
    a differing local version is first copied under LOCAL_BACKUP_DIR.

    A file edited after it was sent is kept too. If TIM has changes of
    others in it, it is handled like a protected one: with its old Base, the
    next sync merges both. If TIM has just what was sent, that is the new Base.

    :param root: Root directory of the local TIM folder.
    :param zip_bytes: Raw ZIP archive bytes received from TIM.
    :param protected: Relative document paths whose local files must be kept.
    :param backup: Relative document paths whose local files are backed up.
    :param force: Back up and update every differing file, ignoring
        protected and backup.
    :param left_out: If given, the files that TIM left out for their size
        are added to it, to be fetched alone.
    :param without_files: Whether TIM left all files out (--fast); what
        the local metadata tells of the files is then kept.
    :param backups: The backup folder of this run; a new one if None.
    :param sent: The files as they were sent to TIM before this, if any.
    :param edited: If given, the paths of the files kept because they were
        edited after sending are added to it.
    :return: Paths of updated content files (not the metadata file or remote
        copies) and the paths that were backed up.
    """
    protected = set() if force else set(protected or ())
    backup = backup or set()
    backups = backups or new_backup_folder(root)
    backed_up: list[str] = []
    updated: list[str] = []
    written: dict[str, str] = {}
    resolved_root = root.resolve()
    with zipfile.ZipFile(io.BytesIO(zip_bytes), "r") as zf:
        no_place = settle_letter_case(root, zf.namelist() + told_file_paths(zf))
        if no_place:
            tell_list(
                "Not brought here, because this disk does not tell the names from "
                "others that differ only in upper and lower case:",
                sorted(no_place),
            )
            add_task(
                "Rename in TIM, as only upper and lower case differ from another name",
                sorted(no_place),
            )
        # The metadata is written last: if this is interrupted, the old Base
        # stays, and the next sync finds the files already written the same.
        for info in sorted(zf.infolist(), key=lambda i: i.filename == METADATA_FILE):
            name = info.filename
            if name in (SCRIPT_FILE, SYNC_RESULT_NAME, FILES_MANIFEST_NAME):
                continue
            if name in no_place:
                continue
            target = (root / name).resolve()
            if target != resolved_root and resolved_root not in target.parents:
                raise SystemExit(f"Unsafe path in pulled ZIP: {name}")
            # TIM leaves the ignored items out; this keeps also the files
            # that it does not know as items, such as attachments.
            if name != METADATA_FILE and is_ignored_by_rules(
                root, name.rstrip("/"), info.is_dir()
            ):
                continue
            if info.is_dir():
                target.mkdir(parents=True, exist_ok=True)
                continue
            data = zf.read(info)
            if name == METADATA_FILE:
                data = metadata_to_save(
                    root, data, no_place, protected, without_files, left_out
                )
            elif name in protected:
                target = root / REMOTE_COPY_DIR / name
            local = target.read_bytes() if target.is_file() else None
            if local == data:
                continue
            if (
                sent is not None
                and local is not None
                and name != METADATA_FILE
                and name not in protected
                and sent.edited(name, local)
            ):
                if edited is not None:
                    edited.append(name)
                if sent.is_in_tim(name, data):
                    continue
                protected.add(name)
                target = root / REMOTE_COPY_DIR / name
                local = None
            if (
                local is not None
                and name != METADATA_FILE
                and (force or name in backup)
            ):
                _back_up(backups, name, local)
                backed_up.append(name)
            target.parent.mkdir(parents=True, exist_ok=True)
            write_file(target, data)
            ts = zip_entry_time(info)
            os.utime(target, (ts, ts))
            if name != METADATA_FILE and name not in protected:
                updated.append(name)
                written[name] = hashlib.sha1(data).hexdigest()
    if written:
        # A written file gets the time of the ZIP, which is only to a
        # second, so an old entry of the cache may have the same time; the
        # entry of the content written replaces it. With it, --fast does not
        # take a pulled file as a new local one.
        cache = read_hash_cache(root)
        for name, sha1 in written.items():
            stat = (root / name).stat()
            cache[name] = [stat.st_size, stat.st_mtime_ns, sha1]
        save_hash_cache(root, cache)
    return updated, backed_up


# What the metadata tells of the files; a pull without them keeps these.
FILE_METADATA_KEYS = ("files_exported_at",)


def keep_local_file_metadata(local: dict[str, Any], pulled: dict[str, Any]) -> None:
    """Keep what the local metadata tells of the files in pulled metadata.

    A pull with --fast has no files, so the time when the files were last
    pulled stays that of the last pull with them.

    :param local: The local metadata.
    :param pulled: The pulled metadata; changed in place.
    """
    pulled.update({key: local[key] for key in FILE_METADATA_KEYS if local.get(key)})


def keep_ignored_items(
    root: Path, local: dict[str, Any], pulled: dict[str, Any]
) -> None:
    """Keep the local metadata of the items that TIM left out of a pull.

    TIM leaves out the items that this folder ignores, so the pulled
    metadata lacks them. Their last synchronized state is kept, so that
    they still have a Base when they are synchronized again.

    :param root: Root directory of the local TIM folder.
    :param local: The local metadata.
    :param pulled: The pulled metadata; changed in place.
    """
    present = {path for _, path in items_with_paths(pulled)}
    pulled["items"] += [
        item
        for item, path in items_with_paths(local)
        if path not in present
        and is_ignored_by_rules(root, path, item.get("type") == "folder")
    ]


def keep_attachment_ids(
    root: Path, local: dict[str, Any], pulled: dict[str, Any], without_files: bool
) -> None:
    """Keep the local metadata of the attachments that a pull did not cover.

    TIM lists only the files of the documents that it sent, and none with
    --fast. Without its id, a file that an export named <id>_<name> would go
    to TIM as a new file of that name at the next push.

    :param root: Root directory of the local TIM folder.
    :param local: The local metadata.
    :param pulled: The pulled metadata; changed in place.
    :param without_files: Whether TIM left all files out (--fast).
    """
    listed = attachments_of(pulled)
    present = {item["path"] for item in listed}
    present_ids = {item["id"] for item in listed}
    kept = [
        item
        for item in attachments_of(local)
        if item["path"] not in present
        and item["id"] not in present_ids
        and (root / item["path"]).is_file()
        and (
            without_files
            or any(
                isinstance(path, str) and is_ignored_by_rules(root, path, False)
                for path in item["documents"]
            )
        )
    ]
    if kept:
        pulled["attachments"] = listed + kept


def metadata_to_save(
    root: Path,
    data: bytes,
    no_place: set[str],
    protected: set[str],
    without_files: bool,
    left_out: list[dict] | None,
) -> bytes:
    """Make the local metadata of the pulled one and of the old local one.

    :param root: Root directory of the local TIM folder.
    :param data: The pulled metadata file.
    :param no_place: Paths that cannot be here (see settle_letter_case). They
        are left out, so that a push does not tell TIM that they were deleted here.
    :param protected: Relative paths whose local files are kept.
    :param without_files: Whether TIM left all files out (--fast).
    :param left_out: As in extract_pull_zip.
    :return: The metadata file to save.
    """
    pulled = json_object(data)
    if pulled is None:
        return data
    local = read_metadata(root)
    not_here = {path.rstrip("/") for path in no_place}
    for key in ("items", "attachments", "left_out_files"):
        if key == "items" or key in pulled:
            pulled[key] = [
                item
                for item in dicts_in(pulled, key)
                if item.get("path") not in not_here
            ]
    if without_files:
        keep_local_file_metadata(local, pulled)
    if local.get(LAYOUT_KEY):
        pulled.setdefault(LAYOUT_KEY, local[LAYOUT_KEY])
    report_left_out_files(pulled, left_out)
    keep_local_urls(local, pulled)
    keep_local_exclude(local, pulled)
    keep_ignored_items(root, local, pulled)
    keep_attachment_ids(root, local, pulled, without_files)
    keep_protected_items(local, pulled, protected)
    return json.dumps(pulled, ensure_ascii=False, indent=2).encode("utf-8")


def _result_list(data: dict[str, Any], key: str) -> list[Any]:
    """Return a list field of a push response, or an empty list if it is missing."""
    value = data.get(key)
    return value if isinstance(value, list) else []


def _issue_text(item: Any) -> str:
    """Format a {path, reason} item of a push response.

    The structure errors of a document, if listed, follow on lines of their
    own, and then the address of the document where it came from.

    :param item: The item.
    :return: The text, maybe of several lines.
    """
    if not isinstance(item, dict):
        return str(item)
    text = f"{item.get('path', '?')}: {item.get('reason', '')}"
    issues = item.get("issues")
    if isinstance(issues, list):
        text += "".join(f"\n      - {issue}" for issue in issues)
    if isinstance(item.get("source_url"), str):
        text += f"\n      {item['source_url']}"
    return text


def _print_issues(label: str, items: list[Any]) -> None:
    """Print the {path, reason} items of a push response.

    The documents with structure errors, the files of a document and the files
    left out for their size are listed under their reason, which is said once.

    :param label: Name of the list, such as Skipped.
    :param items: The items.
    """
    # Lines by reason, and under it by document ("" for a document itself).
    groups: dict[str, dict[str, list[str]]] = {}
    single: list[str] = []
    for item in items:
        if not isinstance(item, dict) or not (
            isinstance(item.get("issues"), list)
            or item.get("document")
            or type(item.get("size")) is int
        ):
            single.append(f"{label}: {_issue_text(item)}")
            continue
        group = groups.setdefault(str(item.get("reason", "")), {})
        if isinstance(item.get("issues"), list):
            lines = group.setdefault("", [])
            lines.append(str(item.get("path", "?")))
            lines.extend(f"    - {issue}" for issue in item["issues"])
            if isinstance(item.get("source_url"), str):
                lines.append(f"    {item['source_url']}")
        elif not item.get("document"):
            size = megabytes(item["size"])
            group.setdefault("", []).append(f"{item.get('path')} ({size})")
        else:
            group.setdefault(f"{item['document']}:", []).append(f"  {item.get('path')}")
    tell_list(None, single)
    for reason, documents in groups.items():
        texts: list[str] = []
        for document, lines in documents.items():
            if document:
                texts.append(f"  {document}")
            texts.extend(f"  {line}" for line in lines)
        tell_list(f"  {label}: {reason}", texts)


def _summary_text(counts: Any) -> str:
    """Format the nonzero merge counts of one document, e.g. '1 changed, 2 moved'."""
    if not isinstance(counts, dict):
        return ""
    parts = []
    for key, singular in (
        ("changed", "changed"),
        ("added", "added"),
        ("deleted", "deleted"),
        ("moved", "moved"),
        ("conflicts", "conflict"),
    ):
        value = counts.get(key)
        if isinstance(value, int) and value > 0:
            label = singular + "s" if key == "conflicts" and value != 1 else singular
            parts.append(f"{value} {label}")
    return ", ".join(parts)


def print_push_result(
    raw: bytes,
    config: dict[str, str] | None = None,
    coming: set[str] | None = None,
) -> None:
    """Print a concise summary of a ZIP push response.

    Lists skipped and partially imported items, rights that could not be
    restored, and documents that got red TODO blocks for conflicts or
    missing blocks.

    :param raw: JSON response bytes from TIM.
    :param config: Sync configuration used to build document links, if given.
    :param coming: Paths of files sent alone after the push; they are not
        reported missing.
    """
    coming_names = {PurePosixPath(path).name for path in coming or set()}
    data = json_object(raw)
    if data is None:
        tell("Push succeeded.")
        return
    created = len(_result_list(data, "created_documents"))
    updated = len(_result_list(data, "updated_documents"))
    unchanged = len(_result_list(data, "unchanged_documents"))
    folders = len(_result_list(data, "created_folders"))
    skipped = _result_list(data, "skipped")
    tell(
        f"Push completed: {updated} updated, {created} created, "
        f"{unchanged} unchanged, {folders} folders created, {len(skipped)} skipped."
    )
    summary = data.get("summary")
    if isinstance(summary, dict):
        texts = {path: _summary_text(c) for path, c in sorted(summary.items())}
        tell_list(None, [f"{path}: {text}" for path, text in texts.items() if text])
    counts = data.get("file_counts")
    if isinstance(counts, dict) and counts.get("all"):
        tell(f"Files: {counts['all']}, of which attached now {counts['attached']}.")
    attached = dicts_in(data, "attached_files")
    tell_list(
        None, [f"{item.get('path')} -> {item.get('document')}" for item in attached]
    )
    tell_list(
        "For information: attached, but their documents do not refer to them:",
        [
            f"{item.get('path')} -> {item.get('document')}"
            for item in dicts_in(data, "unreferenced_files")
        ],
    )
    missing = []
    for item in dicts_in(data, "missing_files"):
        if PurePosixPath(str(item.get("path"))).name not in coming_names:
            reason = f" ({item['reason']})" if item.get("reason") else ""
            missing.append(f"{item.get('document')}: {item.get('path')}{reason}")
    tell_list("Warning: documents refer to files that were not found:", missing)
    for key, title in (
        ("deleted", "Moved to the TIM trash (not in the local folder):"),
        (
            "restored_documents",
            "Restored from the TIM trash, because they were changed here:",
        ),
        (
            "not_recreated",
            "Not created again in TIM, because they were deleted there:",
        ),
    ):
        tell_list(title, [str(path) for path in _result_list(data, key)])
    for label, key in (
        ("Skipped", "skipped"),
        ("Partial", "partial"),
        ("Structure", "structure_warnings"),
        ("Rights", "rights_issues"),
    ):
        _print_issues(label, _result_list(data, key))
    for key, text in (
        ("skipped", "Read above why these were not sent, and correct the reason"),
        ("partial", "Read above what was not sent of these, and correct the reason"),
        ("structure_warnings", "Correct the structure of these, see above"),
    ):
        names = [str(item.get("path")) for item in dicts_in(data, key)]
        if names:
            add_task(text, list(dict.fromkeys(names)))

    marked = _result_list(data, "marked")
    if not marked:
        return
    url, folder = (config or {}).get("url"), (config or {}).get("folder")
    tell_list(
        "Red TODO blocks (conflicts or missing blocks) were added or remain in:",
        [f"{p}: {url}/view/{folder}/{p}" if url and folder else str(p) for p in marked],
    )
    add_task(
        "Resolve the red TODO blocks in TIM, then pull before editing these here; "
        "otherwise the same conflicts come again",
        [str(path) for path in marked],
    )


def not_fully_pushed_paths(raw: bytes) -> tuple[set[str], set[str]]:
    """Return paths that a push skipped and paths it imported only partially.

    Skipped files contain local changes that are not in TIM at all, so a
    following pull must keep them. Partially imported files got their new
    blocks into TIM; a pull may update them, but their local version is
    backed up first.

    :param raw: JSON response bytes from a push.
    :return: Tuple of (skipped paths, partially imported paths).
    """
    data = json_object(raw) or {}

    def paths(key: str) -> set[str]:
        """Give the paths of a list of the answer.

        :param key: Name of the list.
        :return: The paths.
        """
        return {
            item["path"]
            for item in dicts_in(data, key)
            if isinstance(item.get("path"), str)
        }

    skipped = paths("skipped")
    return skipped, paths("partial") - skipped


def deleted_in_tim_paths(raw: bytes) -> set[str]:
    """Return the paths that a push did not create again because TIM deleted them.

    :param raw: JSON response bytes from a push.
    :return: Relative document paths.
    """
    data = json_object(raw) or {}
    return {p for p in _result_list(data, "not_recreated") if isinstance(p, str)}


@dataclass
class FilesToSend:
    """What a push sends. The files are SHA-1 and size by relative path."""

    archive: bytes
    """The ZIP."""

    files: dict[str, tuple[str, int]] = field(default_factory=dict)
    """The local files that may be attachments, also those not in the ZIP."""

    listed: dict[str, tuple[str, int]] = field(default_factory=dict)
    """The files, without those too large for the push."""

    large: dict[str, tuple[str, int]] = field(default_factory=dict)
    """The files to send alone after the push."""

    upload_limit: int | None = None
    """The largest file that TIM takes alone, or None."""


def files_to_send(root: Path, config: dict[str, str], large_files: bool) -> FilesToSend:
    """Pack the local folder without the files that TIM has already.

    :param root: Root directory of the local TIM folder.
    :param config: Sync configuration dictionary with a single URL, and the key and pin.
    :param large_files: Whether the files too large for the push are sent alone.
    :return: The ZIP and the files.
    """
    files = local_files(root)
    known, limit, upload_limit = (
        known_files(root, config, files) if files else (set(), None, None)
    )
    listed = dict(files)
    too_large = drop_large_files(listed, limit, known, large_files)
    exclude = push_exclude(root, config["folder"])
    return FilesToSend(
        build_push_zip(root, known | too_large, listed, exclude),
        files,
        listed,
        {path: files[path] for path in too_large if large_files},
        upload_limit,
    )


def do_push(
    root: Path,
    config: dict[str, str],
    force: bool = False,
    large_files: bool = False,
    allow_deletions: bool = False,
) -> None:
    """Package and push the local folder to TIM.

    :param root: Root directory of the extracted TIM folder.
    :param config: Sync configuration dictionary with a single URL, and the key and pin.
    :param force: Make the TIM folder exactly like the local folder: no
        merging, and items missing locally are moved to the TIM trash.
        Without force, deletions are synchronized per document: a document
        deleted locally is moved to the TIM trash if TIM has not changed it
        since the last pull, and a document deleted in TIM is not created
        again if its local file has not changed.
    :param large_files: Send the files that are too large for the push
        alone after it.
    :param allow_deletions: Let TIM delete also when the push would move
        a large part of the folder to the trash.
    :raises SystemExit: If the push fails.
    """
    sent = files_to_send(root, config, large_files)
    fields = {
        **credentials(config),
        "folder": config["folder"],
    }
    if force:
        fields["force"] = "true"
    else:
        fields["sync_deletions"] = "true"
    if allow_deletions:
        fields["allow_deletions"] = "true"
    with watch_progress(config) as progress:
        status, body = post_multipart(
            config["url"],
            "/api/zip-transfer/push",
            {**fields, "progress": progress},
            {"file": ("transfer.zip", sent.archive)},
        )
    check_answer("Push", status, body)
    print_push_result(body, config, set(sent.large))
    if sent.large:
        upload_large_files(root, config, sent.large, sent.upload_limit)


# Seconds between the questions of what TIM is doing in a long request.
PROGRESS_INTERVAL = 3.0


def progress_line(text: str, seconds: float, interactive: bool, last: str) -> str:
    """Return the line that tells the progress of a request, or "" for none.

    :param text: What TIM tells that it is doing.
    :param seconds: How long the request has run.
    :param interactive: Whether the output is a terminal; then the line is
        rewritten in place, otherwise a line is printed only when the step
        changes, not when only its count does.
    :param last: The text of the line printed before.
    :return: The line to print.
    """
    if not text:
        return ""
    if interactive:
        return f"\r  {text} ({seconds:.0f} s)\033[K"
    if re.sub(r"\d+", "", text) == re.sub(r"\d+", "", last):
        return ""
    return f"  {text}\n"


@contextmanager
def watch_progress(config: dict[str, str]) -> Iterator[str]:
    """Print what TIM is doing during a long request, as it tells it.

    :param config: Sync configuration dictionary with the key and pin.
    :return: Context manager that gives the progress id to send in the
        request.
    """
    progress = uuid.uuid4().hex
    stop = threading.Event()
    interactive = sys.stdout.isatty()
    started = time.monotonic()

    def watch() -> None:
        """Ask TIM what it is doing until the request ends."""
        last = ""
        while not stop.wait(PROGRESS_INTERVAL):
            try:
                status, body = post_multipart(
                    config["url"],
                    "/api/zip-transfer/progress",
                    {
                        **credentials(config),
                        "progress": progress,
                    },
                    timeout=30,
                )
                text = json.loads(body).get("text", "") if status == 200 else ""
            except (OSError, ValueError, AttributeError):
                continue
            line = progress_line(
                str(text), time.monotonic() - started, interactive, last
            )
            if line and not stop.is_set():
                print(line, end="", flush=True)
                last = str(text)

    thread = threading.Thread(target=watch, daemon=True)
    thread.start()
    try:
        yield progress
    finally:
        stop.set()
        thread.join(timeout=1)
        if interactive:
            print("\r\033[K", end="", flush=True)


def do_pull(
    root: Path,
    config: dict[str, str],
    force: bool = False,
    large_files: bool = False,
) -> None:
    """Pull the latest folder ZIP from TIM and extract it locally.

    The files edited locally are backed up before updating.

    :param root: Root directory of the extracted TIM folder.
    :param config: Sync configuration dictionary with the key and pin.
    :param force: Make the local folder exactly like TIM. Differing and
        local-only files are moved under LOCAL_BACKUP_DIR.
    :param large_files: Fetch the files left out for their size one at a time.
    :raises SystemExit: If the pull fails.
    """
    with watch_progress(config) as progress:
        status, body = post_multipart(
            config["url"],
            "/api/zip-transfer/pull",
            {
                **credentials(config),
                "folder": config["folder"],
                # TIM leaves out the files that the local folder has already.
                "files": manifest_json(local_files(root), read_metadata(root)),
                "list_known": "true",
                "progress": progress,
                **exclude_fields(root, config["folder"]),
            },
        )
    check_answer("Pull", status, body)
    fetch = large_file_fetcher(root, config) if large_files else None
    apply_pull(root, body, force=force, fetch=fetch, only_pull=True)


def print_unsent_files(root: Path) -> None:
    """Tell which files --fast does not send, although they are new or changed.

    :param root: Root directory of the local TIM folder.
    """
    unsent = unsent_files(root)
    if unsent:
        tell_list(
            "Not sent with --fast, as they are new or changed since the last "
            "sync without it:",
            list(unsent),
        )
        add_task("Run tim_sync without --fast to send the files", list(unsent))


def do_sync(
    root: Path,
    config: dict[str, str],
    large_files: bool = False,
    allow_deletions: bool = False,
    fast: bool = False,
) -> None:
    """Push the local folder and pull the result in one request to TIM.

    Like do_push followed by do_pull, but TIM authenticates once and the
    pull sees exactly what the push left.

    :param root: Root directory of the extracted TIM folder.
    :param config: Sync configuration dictionary with a single URL, and the key and pin.
    :param large_files: Send and fetch the files that are too large for the
        transfer one at a time.
    :param allow_deletions: Let TIM delete also when the sync would move
        a large part of the folder to the trash.
    :param fast: Send and get only the documents and folders, no files.
        TIM then does not compare the files nor expand the macros of the
        unchanged documents to find them. The local files that are new or
        changed since the last sync without fast are listed, as they are
        not sent.
    :raises SystemExit: If the sync fails.
    """
    if fast:
        print_unsent_files(root)
        sent = FilesToSend(
            build_push_zip(
                root,
                {rel for rel, _ in candidate_files(root)},
                exclude=push_exclude(root, config["folder"]),
            )
        )
        since = read_metadata(root).get("files_exported_at")
        fields = {"fast": "true"}
        if isinstance(since, str):
            fields["files_since"] = since
    else:
        sent = files_to_send(root, config, large_files)
        fields = {
            "files": manifest_json(sent.listed, read_metadata(root)),
            "list_known": "true",
        }
    if allow_deletions:
        fields["allow_deletions"] = "true"
    with watch_progress(config) as progress:
        status, body = post_multipart(
            config["url"],
            "/api/zip-transfer/sync",
            {
                **credentials(config),
                "folder": config["folder"],
                "progress": progress,
                **exclude_fields(root, config["folder"]),
                **fields,
            },
            {"file": ("transfer.zip", sent.archive)},
        )
    check_answer("Sync", status, body)
    try:
        with zipfile.ZipFile(io.BytesIO(body), "r") as zf:
            result = zf.read(SYNC_RESULT_NAME)
    except (zipfile.BadZipFile, KeyError) as e:
        raise SystemExit(f"Sync failed: invalid response from TIM ({e})") from e
    print_push_result(result, config, set(sent.large))
    if fast:
        print_new_files_in_tim(result)
    if sent.large:
        upload_large_files(root, config, sent.large, sent.upload_limit)
    skipped, partial = not_fully_pushed_paths(result)
    apply_pull(
        root,
        body,
        skipped,
        partial,
        deleted_in_tim=deleted_in_tim_paths(result),
        fetch=(large_file_fetcher(root, config) if large_files and not fast else None),
        without_files=fast,
        sent=SentFiles(sent.archive, sent.files),
    )


def print_new_files_in_tim(raw: bytes) -> None:
    """Tell which files TIM got after the last sync without --fast.

    :param raw: The push result of a sync with --fast, as JSON.
    """
    items = dicts_in(json_object(raw) or {}, "new_files_in_tim")
    if not items:
        return
    names = [f"{item.get('path')} ({item.get('document')})" for item in items]
    tell_list(
        "Not pulled with --fast, as TIM got them after the last sync without it:",
        names,
    )
    add_task("Run tim_sync without --fast to get the files", names)


def large_file_fetcher(
    root: Path, config: dict[str, str]
) -> Callable[[list[dict]], None]:
    """Return a function that fetches the files left out of a pull.

    :param root: Root directory of the local TIM folder.
    :param config: Sync configuration dictionary with a single URL, and the key and pin.
    :return: Called with the left_out_files entries of the pull.
    """
    return lambda items: fetch_large_files(root, config, items)


def fetch_large_files(root: Path, config: dict[str, str], items: list[dict]) -> None:
    """Fetch files that TIM left out of a pull, one request per file.

    TIM sends each file from disk and it is written here in parts, so
    neither side keeps it in memory. A local file of the same path is kept:
    TIM leaves out only files that the local folder lacks or has with other
    content, and the local one may be newer.

    :param root: Root directory of the local TIM folder.
    :param config: Sync configuration dictionary with a single URL, and the key and pin.
    :param items: The left_out_files entries: path, size and id.
    """
    resolved_root = root.resolve()
    print("Fetching the files left out for their size:")
    for item in items:
        path, file_id = item.get("path"), item.get("id")
        if not isinstance(path, str) or type(file_id) is not int:
            continue
        target = (root / path).resolve()
        if resolved_root not in target.parents:
            raise SystemExit(f"Unsafe path in pulled metadata: {path}")
        if target.exists():
            print(f"  {path}: kept the local file, which differs from TIM")
            continue
        target.parent.mkdir(parents=True, exist_ok=True)
        part = target.with_name(target.name + ".part")
        try:
            with part.open("wb") as sink:
                status, body = post_multipart(
                    config["url"],
                    "/api/zip-transfer/file",
                    {
                        **credentials(config),
                        "folder": config["folder"],
                        "id": str(file_id),
                    },
                    sink=sink,
                )
        except (OSError, http.client.HTTPException) as e:
            part.unlink(missing_ok=True)
            print(f"  {path}: failed: {e or type(e).__name__}")
            add_task("Try again with --large-files, as fetching failed", [path])
            continue
        if status != 200:
            part.unlink(missing_ok=True)
            print(f"  {path}: failed (HTTP {status}): {refusal_text(body)}")
            add_task("Try again with --large-files, as fetching failed", [path])
            continue
        os.replace(part, target)
        print(f"  {path} ({megabytes(target.stat().st_size)})")


def document_hashes(metadata: dict[str, Any]) -> dict[str, Any]:
    """Return the SHA-1 that each document had in the last pull.

    :param metadata: Parsed .tim-metadata.json content.
    :return: The SHA-1 by relative path; None if the metadata has none.
    """
    return {
        item["path"]: item.get("sha1")
        for item in dicts_in(metadata, "items")
        if item.get("type") == "document" and isinstance(item.get("path"), str)
    }


def count_missing_documents(root: Path) -> int:
    """Count the documents of the last sync if none of them is here any more.

    :param root: Root directory of the local TIM folder.
    :return: The number of the documents, or 0 if at least one is here, or if
        there was no sync.
    """
    paths = [
        path
        for path in document_hashes(read_metadata(root))
        if not is_ignored_by_rules(root, path, False)
    ]
    return 0 if any((root / path).is_file() for path in paths) else len(paths)


def ask_about_empty_folder(count: int) -> bool:
    """Ask what to do when all the documents of the last sync are gone.

    A new folder looks the same, but a sync would delete the documents in TIM.

    :param count: How many documents there were.
    :return: True to fetch the documents again, False to delete them in TIM too.
    :raises SystemExit: If the user cancels, or there is nobody to answer.
    """
    print(f"This folder had {count} documents after the last sync. None is left.")
    if not sys.stdin.isatty():
        raise SystemExit(
            "Nothing was changed. Fetch them again with --pull, or delete them in "
            "TIM too with --allow-deletions."
        )
    print("  [f] fetch them again from TIM (default)")
    print("  [d] delete them in TIM too")
    print("  [c] cancel")
    while True:
        answer = input("Your choice [f]: ").strip().lower()
        if answer in ("", "f"):
            return True
        if answer == "d":
            return False
        if answer == "c":
            raise SystemExit("Cancelled.")


def edited_files(root: Path, names: set[str]) -> set[str]:
    """Find the local files that may have been edited after the last pull.

    The metadata tells the content of the documents only, so an attachment
    is always taken as edited.

    :param root: Root directory of the local TIM folder.
    :param names: Relative paths of the files to look at.
    :return: Those that exist and are not as they came from TIM.
    """
    hashes = document_hashes(read_metadata(root))
    return {
        name
        for name in names
        if (root / name).is_file() and hashes.get(name) != file_sha1(root / name)
    }


def documents_not_in_zip(root: Path, names: set[str]) -> set[str]:
    """Find the local files of the documents that a ZIP of TIM no longer has.

    :param root: Root directory of the local TIM folder, with the metadata of
        the pull before the ZIP.
    :param names: Paths in the ZIP.
    :return: Relative paths, without those left out on purpose by the ignore rules.
    """
    return {
        path
        for path in document_hashes(read_metadata(root))
        if path not in names
        and (root / path).is_file()
        and not is_ignored_by_rules(root, path)
    }


def remove_remote_copies(root: Path, paths: set[str]) -> None:
    """Remove the copies of TIM versions that a pull made earlier.

    :param root: Root directory of the local TIM folder.
    :param paths: Relative paths of files that are now the same as in TIM.
    """
    copies = root / REMOTE_COPY_DIR
    if not copies.is_dir():
        return
    for path in paths:
        copy = copies / path
        if copy.is_file():
            copy.unlink()
    for current, _dirs, _files in os.walk(copies, topdown=False):
        folder = Path(current)
        if not any(folder.iterdir()):
            folder.rmdir()


def is_incomplete(zf: zipfile.ZipFile) -> bool:
    """Tell whether TIM left something out of a pulled ZIP for missing rights.

    :param zf: The pulled ZIP.
    :return: True if a file missing from the ZIP may still be in TIM.
    """
    return zip_metadata(zf).get("incomplete") is True


def apply_pull(
    root: Path,
    body: bytes,
    protected: set[str] | None = None,
    backup: set[str] | None = None,
    force: bool = False,
    deleted_in_tim: set[str] | None = None,
    fetch: Callable[[list[dict]], None] | None = None,
    without_files: bool = False,
    only_pull: bool = False,
    sent: SentFiles | None = None,
) -> None:
    """Extract a pulled folder ZIP locally and report what changed.

    :param root: Root directory of the extracted TIM folder.
    :param body: The pulled ZIP.
    :param protected: Paths whose local files are kept (skipped by the push).
    :param backup: Paths whose local files are backed up before updating.
    :param force: Make the local folder exactly like TIM.
    :param deleted_in_tim: Paths that the push reported deleted in TIM.
    :param fetch: If given, gets the files that TIM left out for their size.
    :param without_files: Whether TIM left all files out (--fast).
    :param only_pull: As in do_pull.
    :param sent: The files as they were sent in the same sync; those edited
        after that are kept.
    """
    body, moved = place_files(root, body)
    backups = new_backup_folder(root)
    documents = set(document_hashes(read_metadata(root)))
    edited: list[str] = []
    # TIM kept these, so the local folder shows them again.
    missing = {path for path in protected or set() if not (root / path).exists()}
    protected = (protected or set()) - missing
    with zipfile.ZipFile(io.BytesIO(body), "r") as zf:
        in_zip = set(zf.namelist())
        # Skipped by the push, but the same in TIM: nothing to keep apart.
        protected = {
            path
            for path in protected
            if path not in in_zip
            or not (root / path).is_file()
            or (root / path).read_bytes() != zf.read(path)
        }
    if only_pull:
        backup = (backup or set()) | edited_files(root, in_zip - {METADATA_FILE})
    # A document deleted in TIM goes here too, as in a sync, but not an edited
    # one, nor any if TIM may still have it. Those keep their old Base, so that
    # the next sync knows that they were in TIM.
    gone = documents_not_in_zip(root, in_zip) if only_pull and not force else set()
    gone_kept: set[str] = set()
    if gone:
        with zipfile.ZipFile(io.BytesIO(body), "r") as zf:
            gone_kept = gone if is_incomplete(zf) else edited_files(root, gone)
        deleted_in_tim = (deleted_in_tim or set()) | (gone - gone_kept)
    protected |= gone_kept
    for path in sorted((deleted_in_tim or set()) - in_zip):
        file = root / path
        if sent is not None and file.is_file() and sent.edited(path, file.read_bytes()):
            # Kept with its old Base, so the next sync tells TIM of the edit.
            edited.append(path)
    protected |= set(edited)
    left_out: list[dict] | None = [] if fetch is not None else None
    updated, backed_up = extract_pull_zip(
        root,
        body,
        protected,
        backup,
        force,
        left_out,
        without_files,
        backups,
        sent,
        edited,
    )
    protected -= set(edited) | gone_kept
    remove_remote_copies(root, in_zip - protected - set(edited))
    if fetch is not None and left_out:
        fetch(left_out)
    restored = sorted(path for path in missing if (root / path).exists())
    updated = [path for path in updated if path not in missing]
    removed: list[str] = []
    with zipfile.ZipFile(io.BytesIO(body), "r") as zf:
        keep = {name.rstrip("/") for name in zf.namelist()}
        incomplete = is_incomplete(zf)
    if force and incomplete:
        tell(
            "TIM left out items that you may not copy, so local files that are "
            "not in TIM were not removed."
        )
    elif force:
        removed = remove_local_only_files(root, keep, backups, documents)
    elif deleted_in_tim:
        gone = deleted_in_tim - keep - set(edited)
        removed = remove_local_files(root, gone | files_of(root, gone), backups)
        protected -= set(removed)
    remove_moved_files(root, moved)
    known = {str(i.get("path")) for i in dicts_in(read_metadata(root), "items")}
    docs = len(known.intersection(updated))
    kinds = f" (documents {docs}, other files {len(updated) - docs})"
    tell(
        f"Pull completed: {len(updated)} "
        f"{'file' if len(updated) == 1 else 'files'} updated"
        f"{kinds if 0 < docs < len(updated) else ''}."
    )
    tell_list(None, updated)
    tell_list("Restored from TIM (deleted locally, but kept in TIM):", restored)
    # A new file, such as one whose name TIM does not accept, is not in TIM.
    in_tim = {p for p in protected if (root / REMOTE_COPY_DIR / p).is_file()}
    for kept, where in (
        (in_tim, f"; their TIM versions are in {REMOTE_COPY_DIR}/"),
        (protected - in_tim, ", and that are not in TIM"),
    ):
        tell_list(f"Kept local files that the push skipped{where}:", sorted(kept))
    if edited:
        tell_list("Edited during the sync, so kept as they are here:", sorted(edited))
        add_task(
            "Synchronize again to send the edits made during the sync and to get "
            "the changes of TIM",
            sorted(edited),
        )
    if gone_kept and incomplete:
        tell_list(
            "TIM left out items that you may not copy, so these may still be there; "
            "the local files were kept:",
            sorted(gone_kept),
        )
    elif gone_kept:
        tell_list(
            "Deleted in TIM, but edited here, so the local files were kept:",
            sorted(gone_kept),
        )
        add_task(
            "Delete these here, if you do not want the next sync to create them in "
            "TIM again",
            sorted(gone_kept),
        )
    where_backups = backups.relative_to(root).as_posix()
    if backed_up:
        reason = (
            "Replaced local changes"
            if force or only_pull
            else "Updated partially pushed files from TIM"
        )
        tell_list(
            f"{reason}; the previous local versions are in {where_backups}/:",
            backed_up,
        )
    tell_list(f"Moved files that are not in TIM to {where_backups}/:", removed)


def may_update_from(base_url: str, source: dict[str, str]) -> bool:
    """Tell whether the script may be updated from a TIM.

    The address comes from the metadata of the folder, and the folder may come
    from anyone. The new script is run on this computer, so it is taken only
    from a TIM for which the user has saved a key.

    :param base_url: Base URL of the TIM server.
    :param source: The sync configuration of the folder.
    :return: True if a key is saved for it.
    """
    if load_credentials(base_url, source["username"], source["folder"]) is not None:
        return True
    print(
        f"No key is saved for {base_url}, so a newer {Path(__file__).name} is not "
        "asked from it."
    )
    return False


def update_script(base_url: str, yes: bool = False) -> bool:
    """Replace this script with a newer version from TIM, if there is one.

    The running script is replaced wherever it is, also outside the synced
    folder; its previous version is kept with the suffix ".old". A failed
    check, such as with a TIM without the check, does not stop the sync.
    The user is asked first; without a terminal, the script is not replaced.

    :param base_url: Base URL of the TIM server.
    :param yes: Replace without asking.
    :return: True if the script was replaced.
    """
    try:
        status, body = post_multipart(
            base_url,
            "/api/zip-transfer/script",
            {"version": str(SCRIPT_VERSION)},
            timeout=UPDATE_CHECK_TIMEOUT,
        )
        if status != 200:
            raise ValueError(f"HTTP {status}")
        data = json.loads(body)
    except (OSError, ValueError) as e:
        print(f"Could not check for a newer {Path(__file__).name} ({e}); continuing.")
        return False
    version, text = data.get("version"), data.get("script")
    if not isinstance(version, int) or version <= SCRIPT_VERSION:
        return False
    if not isinstance(text, str):
        return False
    script = Path(__file__).resolve()
    if not yes:
        offer = f"{base_url} has {script.name} version {version}; this is version {SCRIPT_VERSION}."
        no_answer = f"{offer} Run with --yes to update."
        if not sys.stdin.isatty():
            print(no_answer)
            return False
        try:
            answer = input(f"{offer} Update? [Y/n]: ").strip().lower()
        except EOFError:
            # Windows takes NUL, the input of a scheduled run, for a terminal.
            print(f"\n{no_answer}")
            return False
        if answer not in ("", "y", "yes"):
            return False
    new = script.with_name(script.name + ".new")
    new.write_text(text, encoding="utf-8")
    old = script.with_name(script.name + ".old")
    old.write_bytes(script.read_bytes())
    os.replace(new, script)
    print(
        f"{script.name} was updated from version {SCRIPT_VERSION} to {version}; "
        f"the previous version is {old.name}."
    )
    return True


def rerun_script() -> None:
    """Run the same command again, and exit.

    Used after the script was updated or the settings were asked again.
    """
    command = [sys.executable, str(Path(__file__).resolve()), *sys.argv[1:]]
    raise SystemExit(subprocess.run([*command, "--no-self-update"]).returncode)


def print_status(root: Path, metadata: dict) -> int:
    """Print current sync target configuration and credential presence.

    :param root: Root directory of the local or extracted TIM folder.
    :param metadata: Parsed .tim-metadata.json content.
    :return: Process exit code.
    """
    metadata_path = root / METADATA_FILE
    print(f"{Path(__file__).name}: version {SCRIPT_VERSION}")
    print(f"Local folder: {root.resolve()}")
    if not metadata_path.exists():
        print(f"Metadata ({METADATA_FILE}): not found")
        return 0

    source = (
        metadata.get("source", {}) if isinstance(metadata.get("source"), dict) else {}
    )
    raw_url = str(source.get("url") or "").strip()
    raw_folder = str(source.get("folder") or "").strip()
    username = str(source.get("user") or "").strip()
    config = get_source_config(metadata)

    print(f"Metadata ({METADATA_FILE}): found")
    print(f"  Target URL:    {config['url'] if config else (raw_url or '<not set>')}")
    print(
        f"  Remote folder: {config['folder'] if config else (raw_folder or '<not set>')}"
    )
    print(f"  Username:      {username or '<not set>'}")

    items = metadata.get("items")
    if isinstance(items, list):
        print(f"  Tracked items: {len(items)}")
    print(f"  Files:         {LAYOUT_TEXTS[layout_here(root, metadata)]}")

    if config:
        urls = split_urls(config["url"])
        if len(urls) > 1:
            print(
                "  Several URLs: push is always forced; select one with --url "
                "to merge with it."
            )
        for url in urls:
            label = f" ({url})" if len(urls) > 1 else ""
            creds = load_credentials(url, config["username"], config["folder"])
            if creds:
                api_key, pin = creds
                print(
                    f"  Keyring{label}: found "
                    f"(key={mask_key(api_key)}, pin={'set' if pin else 'missing'})"
                )
            else:
                print(f"  Keyring{label}: not found for this URL and username")
    return 0


def select_url(urls: list[str], wanted: str) -> str:
    """Return the configured URL that --url names.

    :param urls: Configured TIM URLs.
    :param wanted: Full URL, a host name or its first part (exam04 for
        exam04.tim.education), or a part of one that matches only one URL.
        A full URL or host wins over a part, so that exam04 is not also
        exam04-01.
    :return: The selected URL.
    :raises SystemExit: If no URL or several URLs match.
    """
    normalized = wanted.strip().rstrip("/").lower()

    def host(url: str) -> str:
        return (urllib.parse.urlsplit(url).hostname or "").lower()

    exact = [
        u for u in urls if normalized in (u.lower(), host(u), host(u).split(".")[0])
    ]
    matches = exact or [u for u in urls if normalized and normalized in u.lower()]
    if len(matches) == 1:
        return matches[0]
    configured = ", ".join(urls)
    if not matches:
        raise SystemExit(f"--url {wanted} matches none of: {configured}")
    raise SystemExit(f"--url {wanted} matches several of: {', '.join(matches)}")


def confirm_force(
    root: Path, config: dict[str, str], urls: list[str], pull: bool = False
) -> bool:
    """Ask before a force push or pull, which overwrites and deletes items.

    :param root: Root directory of the local TIM folder.
    :param config: Sync configuration dictionary.
    :param urls: TIM servers involved.
    :param pull: Whether the local folder is changed instead of TIM.
    :return: True if the user confirmed.
    """
    if pull:
        print(
            f"Force pull makes the local folder {root} exactly like {config['folder']} on "
            f"{urls[0]}. Local changes and files that are not in TIM are moved "
            f"to {LOCAL_BACKUP_DIR}/."
        )
    else:
        print(
            f"Force push makes the folder {config['folder']} exactly like the "
            f"local folder {root} on:"
        )
        for url in urls:
            print(f"  {url}")
        print(
            "Changes made in TIM are overwritten, and documents and folders that "
            "are not in the local folder are moved to the TIM trash."
        )
    try:
        answer = input("Continue? [y/N]: ").strip().lower()
    except KeyboardInterrupt as exc:
        raise SystemExit("\nCancelled.") from exc
    return answer == "y"


# What TIM takes in one import by default: MAX_CONTENT_LENGTH of the server, and
# MAX_UNCOMPRESSED_SIZE and MAX_ENTRIES of zip_import.
IMPORT_ZIP_SIZE = 50 * 1024 * 1024
IMPORT_UNPACKED_SIZE = 100 * 1024 * 1024
IMPORT_ENTRIES = 10_000


def warn_large_zip(size: int, infos: list[zipfile.ZipInfo]) -> None:
    """Warn if a ZIP is larger than TIM takes by default, with its largest files.

    :param size: Size of the ZIP file in bytes.
    :param infos: The entries of the ZIP.
    """
    unpacked = sum(info.file_size for info in infos)
    over = []
    if size > IMPORT_ZIP_SIZE:
        over.append(f"{megabytes(size)}, limit {megabytes(IMPORT_ZIP_SIZE)}")
    if unpacked > IMPORT_UNPACKED_SIZE:
        limit = megabytes(IMPORT_UNPACKED_SIZE)
        over.append(f"{megabytes(unpacked)} unpacked, limit {limit}")
    if len(infos) > IMPORT_ENTRIES:
        over.append(f"{len(infos)} files and folders, limit {IMPORT_ENTRIES}")
    if not over:
        return
    print(f"Warning: TIM may refuse this ZIP, it is too large ({'; '.join(over)}).")
    print(f"Leave files out with {IGNORE_FILE}. The largest files:")
    for info in sorted(infos, key=lambda i: i.file_size, reverse=True)[:10]:
        print(f"  {megabytes(info.file_size)}  {info.filename}")


def copy_file_to_clipboard(path: Path) -> str | None:
    """Copy a file to the clipboard of Windows, as Ctrl+C does in Explorer.

    :param path: The file.
    :return: None, or the reason why it was not copied.
    """
    if sys.platform != "win32":
        return "it works only in Windows"
    # The path goes in the environment, so it needs no quoting. Windows
    # PowerShell does not find its own modules with the PSModulePath of a
    # newer PowerShell that this script may have been started from.
    env = {k: v for k, v in os.environ.items() if k.upper() != "PSMODULEPATH"}
    env["TIM_SYNC_CLIP"] = str(path.resolve())
    command = "Set-Clipboard -LiteralPath $env:TIM_SYNC_CLIP -ErrorAction Stop"
    try:
        done = subprocess.run(
            ["powershell.exe", "-NoProfile", "-NonInteractive", "-Command", command],
            env=env,
            capture_output=True,
            text=True,
            errors="replace",
            timeout=30,
        )
    except (OSError, subprocess.TimeoutExpired) as e:
        return str(e)
    if done.returncode:
        return done.stderr.strip() or "PowerShell failed"
    return None


def default_zip(root: Path, temporary: bool) -> str:
    """Return the ZIP file of a folder when the command does not name it.

    :param root: Root directory of the local TIM folder.
    :param temporary: Whether the file is only for the clipboard, so that it
        goes to the folder of temporary files and not beside root.
    :return: Path of the file, named after root.
    """
    if not root.name:
        raise SystemExit("Give the name of the ZIP file: --to-zip FILE")
    folder = root.parent
    if temporary:
        folder = Path(tempfile.gettempdir()) / "tim_sync"
        folder.mkdir(exist_ok=True)
    return str(folder / f"{root.name}.zip")


def write_zip(root: Path, name: str, overwrite: bool, clip: bool = False) -> None:
    """Write the ZIP of a push to a file, to be imported to TIM by hand.

    It needs no key and no connection. The folder may also be one that has
    never been in TIM.

    :param root: Root directory of the local TIM folder.
    :param name: Name of the ZIP file; .zip is added if it is missing.
    :param overwrite: Whether to replace an existing file without asking.
    :param clip: Whether to copy the file also to the clipboard.
    """
    target = Path(name)
    if target.suffix.lower() != ".zip":
        target = target.with_name(target.name + ".zip")
    if target.is_dir() or not target.absolute().parent.is_dir():
        raise SystemExit(f"Cannot write a file here: {target}")
    if target.exists() and not overwrite:
        answer = input(f"{target} exists. Replace it? [y/N]: ")
        if answer.strip().lower() != "y":
            raise SystemExit("Cancelled.")
    source = read_metadata(root).get("source")
    folder = source.get("folder") if isinstance(source, dict) else None
    exclude = push_exclude(root, folder) if isinstance(folder, str) else None
    data = build_push_zip(root, exclude=exclude)
    with zipfile.ZipFile(io.BytesIO(data)) as zf:
        infos = zf.infolist()
    files = [i for i in infos if i.filename != METADATA_FILE and not i.is_dir()]
    if not files:
        raise SystemExit("There are no files to pack in this folder.")
    target.write_bytes(data)
    print(f"Wrote {len(files)} files to {target} ({megabytes(len(data))}).")
    warn_large_zip(len(data), infos)
    if clip:
        error = copy_file_to_clipboard(target)
        if error is None:
            print("The ZIP is on the clipboard: press Ctrl+V on the Manage page.")
        else:
            print(f"Warning: could not copy the ZIP to the clipboard: {error}")
    print(
        "Import it to the folder in TIM. Then make a new ZIP in TIM and take it "
        "here with --from-zip before you edit more."
    )


def read_zip_file(root: Path, name: str) -> None:
    """Update the local folder from a ZIP that was made in TIM by hand.

    A local file that was edited is replaced too, as TIM should have the
    edits already, but it is first copied under LOCAL_BACKUP_DIR.

    :param root: Root directory of the local TIM folder.
    :param name: Name of the ZIP file.
    """
    try:
        body = Path(name).read_bytes()
        with zipfile.ZipFile(io.BytesIO(body)) as zf:
            names = set(zf.namelist())
            if METADATA_FILE not in names:
                raise SystemExit(f"Not a ZIP made in TIM, no {METADATA_FILE}: {name}")
            new = json.loads(zf.read(METADATA_FILE))
        body, moved = place_files(root, body)
        with zipfile.ZipFile(io.BytesIO(body)) as zf:
            names = set(zf.namelist())
    except (OSError, ValueError, zipfile.BadZipFile) as e:
        raise SystemExit(f"Cannot read the ZIP {name}: {e}") from e
    old = read_metadata(root)
    folders = [
        m["source"].get("folder")
        for m in (old, new)
        if isinstance(m, dict) and isinstance(m.get("source"), dict)
    ]
    if len(folders) == 2 and folders[0] != folders[1]:
        raise SystemExit(
            f"The ZIP is of the TIM folder {folders[1]}, but this is {folders[0]}."
        )
    gone = documents_not_in_zip(root, names)
    backups = new_backup_folder(root)
    updated, backed_up = extract_pull_zip(
        root, body, backup=edited_files(root, names), backups=backups
    )
    remove_moved_files(root, moved)
    print(f"Updated from the ZIP: {len(updated)}")
    for path in updated:
        print(f"  {path}")
    if backed_up:
        print(
            "Of these, the previous versions of the files edited locally are in "
            f"{backups.relative_to(root).as_posix()}/. Check them, if you edited after --to-zip or if "
            "the import skipped some:"
        )
        for path in backed_up:
            print(f"  {path}")
        delete_old_backups(root)
    if gone:
        print(
            "Not in the ZIP. Delete these here if they were deleted in TIM; "
            "otherwise the next push creates them again:"
        )
        for path in sorted(gone):
            print(f"  {path}")


def make_parser() -> argparse.ArgumentParser:
    """Make the parser of the command line.

    :return: The parser.
    """
    parser = argparse.ArgumentParser(
        description="Synchronize a local or extracted TIM folder."
    )
    parser.add_argument(
        "--status",
        action="store_true",
        help="Show the version of this script, and the configured sync target, "
        "user, and keyring status; synchronizes nothing",
    )
    parser.add_argument(
        "--setup", action="store_true", help="Reconfigure connection and credentials"
    )
    parser.add_argument(
        "--push", action="store_true", help="Only push local changes to TIM"
    )
    parser.add_argument(
        "--pull", action="store_true", help="Only pull latest files from TIM"
    )
    parser.add_argument(
        "--force",
        action="store_true",
        help="Push without merging and move items missing locally to the TIM "
        "trash; never pulls. With --pull: make the local folder exactly like "
        f"TIM, moving local changes to {LOCAL_BACKUP_DIR}/",
    )
    parser.add_argument(
        "documents",
        nargs="*",
        help="Synchronize only these documents (paths relative to the folder), "
        "with their translations (also when a translation is named); the other "
        "documents are left alone, as if .timignore named them",
    )
    parser.add_argument(
        "--allow-deletions",
        action="store_true",
        help="Let TIM move documents deleted locally to its trash even when "
        "they are a large part of the folder; without it, TIM then deletes "
        "nothing",
    )
    parser.add_argument(
        "--url",
        help="Use only this one of several configured TIM URLs (or a unique part "
        "of it, such as the host name), with normal merging",
    )
    parser.add_argument(
        "--yes",
        action="store_true",
        help="Do not ask before a force push or pull, nor before replacing this "
        "script with a newer version from TIM",
    )
    parser.add_argument(
        "--fast",
        action="store_true",
        help="Synchronize only the documents and folders, not the files: much "
        "faster in a folder with many files or macros; lists the local files "
        "that it does not send",
    )
    parser.add_argument(
        "--large-files",
        action="store_true",
        help="Also send and fetch the files that are too large for a push or "
        "pull, one at a time",
    )
    parser.add_argument(
        "--to-zip",
        metavar="FILE",
        nargs="?",
        const="",
        help="Only write the local folder to a ZIP file, to be imported to TIM "
        "by hand; needs no API key. Without FILE, the ZIP goes beside the "
        "folder and gets its name",
    )
    parser.add_argument(
        "--clip",
        action="store_true",
        help="As --to-zip, but copy the ZIP file also to the clipboard, to be "
        "pasted on the Manage page of the folder in TIM (only in Windows). "
        "Without --to-zip, the ZIP goes to the folder of temporary files",
    )
    parser.add_argument(
        "--from-zip",
        metavar="FILE",
        help="Only update the local folder from a ZIP file made in TIM; needs "
        f"no API key. Edited files are first copied to {LOCAL_BACKUP_DIR}/",
    )
    parser.add_argument(
        "--files",
        choices=(FLAT, FOLDERS),
        help="Only move the images and other files of the documents here, and "
        "remember the choice: flat puts them beside the documents, folders to "
        f"{LOCAL_FILES_FOLDER}/<document>/. Changes nothing in TIM",
    )
    parser.add_argument(
        "--new-translation",
        metavar="LANGUAGE",
        help="Only make an empty translation of the named documents here, such "
        "as document[en-US]: each block refers to the original, and you write "
        "the texts. The next sync sends it to TIM",
    )
    parser.add_argument(
        "--no-self-update",
        action="store_true",
        help="Do not replace this script with a newer version from TIM",
    )
    parser.add_argument(
        "--version",
        action="version",
        version=f"%(prog)s {SCRIPT_VERSION}",
    )
    return parser


# The attributes at the end of the first line of a block, such as
# {#x .y area="z" id="abc"}, as timApp.document.attributeparser reads them.
_ATTRIBUTE = r'[#.][^\s}]+|[^\s={}"]+=(?:"(?:\\.|[^"\\])*"|[^\s}"]*)'
ATTRIBUTE_LIST = re.compile(
    rf"\{{\s*((?:{_ATTRIBUTE})(?:\s+(?:{_ATTRIBUTE}))*)\s*\}}\s*$"
)
NAMED_ATTRIBUTE = re.compile(
    r'(?:^|\s)(?:[#.]\S+|([^\s={}"#.][^\s={}"]*)=(?:"((?:\\.|[^"\\])*)"|(\S*)))'
)
LANGUAGE_CODE = re.compile(r"[A-Za-z]{2,3}(-[A-Za-z0-9]+)*")


def block_attributes(line: str) -> dict[str, str]:
    """Read the named attributes of the first line of a block.

    :param line: The line, such as # Heading {id="abc"}.
    :return: The values by name, as written in the text. The anchor and the
        classes are left out.
    """
    found = ATTRIBUTE_LIST.search(line)
    if found is None:
        return {}
    return {
        m[1]: m[2] if m[2] is not None else m[3]
        for m in NAMED_ATTRIBUTE.finditer(found[1])
        if m[1]
    }


def first_lines(text: str) -> Iterator[str]:
    """List the first lines of the blocks of a document.

    :param text: The document.
    :return: The lines that start a block: a heading, #- or a code block.
        Text before the first of them is a block too.
    :raises ValueError: If a conflict has not been resolved.
    """
    fence = ""
    started = False
    for line in text.splitlines():
        if fence:
            if line.startswith(fence):
                fence = ""
            continue
        if line.startswith("<<<<<<< [conflict]"):
            raise ValueError("it has an unresolved conflict")
        code = re.match("`{3,}|~{3,}", line)
        if code:
            fence = code[0]
        elif not line.startswith("#") and (started or not line.strip()):
            continue
        started = True
        yield line


def translation_template(text: str) -> tuple[str, int]:
    """Make the blocks of an empty translation, as TIM makes them.

    Each block refers to its block in the original. The other attributes
    come from the original. The blocks get their ids in TIM.

    :param text: The original document.
    :return: The text of the translation and the number of its blocks.
    :raises ValueError: If a block of the original has no id yet, there are
        no blocks, or a conflict has not been resolved.
    """
    blocks = []
    for line in first_lines(text):
        attributes = block_attributes(line)
        if not attributes.get("id"):
            raise ValueError(f"a block has no id yet: {line[:60]}")
        refs = ['r="tr"', f'rp="{attributes["id"]}"']
        # References to areas need the names in the translation too.
        for name in ("area", "area_end"):
            if attributes.get(name):
                refs.append(f'{name}="{attributes[name]}"')
                break
        if "settings" in attributes:
            refs.append('settings=""')
        blocks.append(f"#- {{{' '.join(refs)}}}\n")
    if not blocks:
        raise ValueError("it is empty")
    return "\n".join(blocks), len(blocks)


def new_translations(root: Path, language: str, names: list[str]) -> None:
    """Make empty translations of documents, without a connection to TIM.

    If one of them cannot be made, none is.

    :param root: Root directory of the local TIM folder.
    :param language: Language of the translations, such as en-US.
    :param names: The documents, as in set_work_documents.
    :raises SystemExit: If a translation exists already or cannot be made.
    """
    if not LANGUAGE_CODE.fullmatch(language):
        raise SystemExit(f"Not a language code, such as en-US: {language}")
    known = document_hashes(read_metadata(root)).keys()
    made: list[tuple[str, str, int]] = []
    for document in set_work_documents(root, names):
        stem = document[:-3] if document.endswith(".md") else document
        target = f"{stem}[{language}]{document[len(stem):]}"
        if (root / target).exists() or target in known:
            raise SystemExit(f"The translation exists already: {target}")
        try:
            text = (root / document).read_bytes().decode("utf-8-sig")
            made.append((target, *translation_template(text)))
        except OSError as e:
            raise SystemExit(f"Cannot read {document}: {e}") from None
        except ValueError as e:
            # Also text that is not UTF-8.
            raise SystemExit(
                f"Cannot make a translation of {document}: {e}\n"
                "If the document has new blocks, synchronize it first."
            ) from None
    for target, text, count in made:
        write_file(root / target, text.encode())
        print(f"Created {target}, empty blocks: {count}.")
    print(
        "\nAn empty block shows the original. Write the text of a block under its\n"
        "line, and keep the line. The attributes of a heading or a code block are\n"
        "on its own first line instead of #-, for example:\n"
        '  # Heading {r="tr" rp="..."}\n'
        "Then synchronize to send the translation to TIM."
    )


def run_offline(root: Path, args: argparse.Namespace) -> None:
    """Do --to-zip, --clip, --from-zip, --files or --new-translation.

    They need no connection.

    :param root: Root directory of the local TIM folder.
    :param args: The command line.
    :raises SystemExit: If the options do not go together.
    """
    to_zip = args.clip or args.to_zip is not None
    others = ["status", "setup", "push", "pull", "force", "url", "fast"]
    if args.new_translation is not None:
        others += ["from_zip", "files"]
        if not args.documents or to_zip or any(getattr(args, name) for name in others):
            raise SystemExit(
                "Use --new-translation with a language and documents, without "
                "other options: --new-translation en-US document"
            )
        new_translations(root, args.new_translation, args.documents)
        return
    others.append("documents")
    chosen = [to_zip, bool(args.from_zip), bool(args.files)]
    if sum(chosen) > 1 or any(getattr(args, name) for name in others):
        raise SystemExit(
            "Use --to-zip, --clip, --from-zip or --files without documents and "
            "other options."
        )
    if args.files:
        if not (root / METADATA_FILE).is_file():
            raise SystemExit(f"No {METADATA_FILE} here, so this is not a TIM folder.")
        change_layout(root, args.files)
        return
    if not to_zip:
        read_zip_file(root, args.from_zip)
        return
    # A file only for the clipboard is replaced without asking.
    temporary = args.to_zip is None
    name = args.to_zip or default_zip(root, temporary)
    write_zip(root, name, args.yes or temporary, args.clip)


def main() -> None:
    """Run local TIM folder synchronization.

    Without options, pushes the local folder and then pulls from TIM. With
    several TIM URLs, force pushes to all of them, because the metadata gives
    a common base only with the TIM the files were pulled from. --url
    selects one of them for a normal push and pull.
    """
    parser = make_parser()
    try:
        # Before anything else, so that the whole run, also a pull of
        # metadata in a newer form, is done by the newest script. Only the
        # options of the update are read before it: an option that only a
        # newer script knows must not stop this one before it is updated,
        # and help and version are those of the newer one.
        early, _ = parser.parse_known_args(
            [arg for arg in sys.argv[1:] if arg not in ("-h", "--help", "--version")]
        )
        start = Path.cwd()
        # A setup is for the folder where it was asked.
        root = start if early.setup else find_root(start)
        metadata = read_metadata(root)
        found = get_source_config(metadata)
        to_zip = early.clip or early.to_zip is not None
        offline = (
            to_zip or early.from_zip or early.files or early.new_translation is not None
        )
        if found is not None and not early.no_self_update and not offline:
            check_url = split_urls(found["url"])[0]
            if early.url:
                check_url = select_url(split_urls(found["url"]), early.url)
            if may_update_from(check_url, found) and update_script(
                check_url, early.yes
            ):
                rerun_script()

        args = parser.parse_args()

        if root != start:
            print(f"Folder: {root}")
        if offline:
            run_offline(root, args)
            return

        if args.push and args.pull:
            raise SystemExit(
                "Cannot combine --push and --pull; omit both to push and then pull."
            )
        if args.fast and (args.push or args.pull or args.force or args.large_files):
            raise SystemExit(
                "--fast works only in a sync, without --push, --pull, --force "
                "or --large-files."
            )

        if args.documents:
            if args.force or args.setup or args.status:
                raise SystemExit(
                    "Documents cannot be named with --force, --setup or --status."
                )
            names = args.documents
            if root != start:
                # As in Git, the names are relative to the current folder.
                names = [os.path.abspath(start / name) for name in names]
            work = set_work_documents(root, names)
            print(f"Only: {', '.join(work)}")

        if args.status:
            print_status(root, metadata)
            return

        creds: dict[str, tuple[str, str]] = {}

        if args.setup and find_root(start) != start:
            print(f"This folder is inside the synchronized folder {find_root(start)}.")
            answer = input("Set up a separate folder here? [y/N]: ")
            if answer.strip().lower() != "y":
                raise SystemExit("Cancelled.")

        if found is None or args.setup:
            config, creds = setup_sync(root, metadata)
            ask_layout(root)
            if not args.push and not args.pull and not args.force:
                answer = input("Setup complete. Synchronize now? [y/N]: ")
                if answer.strip().lower() != "y":
                    return
        else:
            config = found

        urls = split_urls(config["url"])
        if args.url:
            urls = [select_url(urls, args.url)]
            config = dict(config, url=urls[0])
        several = len(urls) > 1
        if args.pull and several:
            raise SystemExit(
                "--pull works only with one TIM URL; this folder has "
                f"{len(urls)}: {', '.join(urls)}. Select one with --url."
            )
        if several and args.fast:
            raise SystemExit(
                "--fast works only with one TIM URL; select one with --url."
            )
        if several and not args.force:
            # Only the TIM the files were pulled from shares a base with
            # them, so a merge would mostly add TODO notes to the others.
            print(
                "This folder has several TIM URLs, so the push is forced. To "
                "merge with one of them instead, select it with --url."
            )
            args.force = True
        if (
            args.force
            and not args.yes
            and not confirm_force(root, config, urls, pull=args.pull)
        ):
            raise SystemExit("Cancelled.")

        # Documents named by the user are deleted on purpose.
        if not (args.pull or args.force or args.allow_deletions or args.documents):
            missing = count_missing_documents(root)
            if missing:
                args.pull = ask_about_empty_folder(missing)
                args.allow_deletions = not args.pull

        def run(url: str, action: Callable[[dict[str, str]], None]) -> None:
            """Do a transfer with one TIM, with the key of the folder.

            :param url: The URL of the TIM.
            :param action: The transfer, given the configuration with the key.
            """
            target = dict(config, url=url)
            run_with_key(
                url,
                target,
                creds,
                lambda key, pin: action({**target, "key": key, "pin": pin}),
            )

        large, deletions = args.large_files, args.allow_deletions
        if args.pull:
            run(
                urls[0],
                lambda c: do_pull(root, c, force=args.force, large_files=large),
            )
            finish_report(root)
            return
        if not (args.push or args.force or several):
            run(urls[0], lambda c: do_sync(root, c, large, deletions, args.fast))
            finish_report(root)
            return

        failed: list[str] = []
        for url in urls:
            if several:
                tell(f"== {url} ==")
            try:
                run(url, lambda c: do_push(root, c, args.force, large, deletions))
            except (SystemExit, OSError) as e:
                if not several:
                    raise
                tell(f"Push failed: {e}")
                add_task(f"Push again to {url}, as it failed")
                failed.append(url)
        finish_report(root)
        if failed:
            raise SystemExit(f"Push failed for: {', '.join(failed)}")
    except SetupNeeded:
        root = find_root(Path.cwd())
        setup_sync(root, read_metadata(root))
        # Done now, also if it is given shortened, such as --set.
        sys.argv = [
            arg
            for arg in sys.argv
            if not (arg.startswith("--se") and "--setup".startswith(arg))
        ]
        rerun_script()
    except KeyboardInterrupt as exc:
        raise SystemExit("\nCancelled.") from exc
    except EOFError as exc:
        raise SystemExit("\nStopped, as a question got no answer.") from exc


if __name__ == "__main__":
    main()
