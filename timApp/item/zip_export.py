import hashlib
import json
import re
import shutil
import struct
import tempfile
import zipfile
from contextlib import contextmanager
from dataclasses import dataclass, field
from datetime import datetime, timezone
from pathlib import Path, PurePosixPath
from re import Pattern
from typing import IO, Any, BinaryIO, Callable, Iterator, cast

from flask import Response, current_app, send_file
from sqlalchemy import select

from timApp.auth.sessioninfo import get_current_user_object
from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.document.documentwriter import DocumentWriter
from timApp.document.version import Version
from timApp.document.version_blocks import is_unchanged_since
from timApp.folder.folder import Folder
from timApp.item.block import BlockType
from timApp.item.item import Item
from timApp.item.zip_attachments import (
    ExportedFiles,
    FILES_MANIFEST_NAME,
    FileInfo,
    same_content,
    files_manifest_json,
    files_to_export,
    tim_item_path,
    translation_zip_path,
)
from timApp.item.zip_file_places import beside_document, owner_path
from timApp.item.plain_files import (
    PLAIN_TEMPLATE_KEY,
    plain_content,
    plain_template,
)
from timApp.item.zip_import import (
    ZIP_METADATA_NAME,
    folder_visibility,
    get_tim_origin,
)
from timApp.item.zip_ids import this_machine
from timApp.item.zip_progress import report_progress
from timApp.upload.uploadedfile import UploadedFile, get_storage_path
from timApp.user.user import User
from timApp.timdb.machine_id import NO_MACHINE_ID
from timApp.timdb.sqa import run_sql
from timApp.util.flask.requesthelper import RouteException
from timApp.util.safe_regex import compile_user_regex
from timApp.util.utils import get_current_time, join_location, local_timezone
from timApp.util.logger import StepTimer, profiled

try:
    from flask_babel import gettext as _
except ImportError:  # pragma: no cover
    from gettext import gettext as _


def get_item_modified_utc(item: Item) -> datetime:
    """Return the item's modification timestamp normalized to UTC.

    :param item: Document or folder whose modification time is read.
    :return: Modification timestamp in UTC, falling back to creation time.
    """
    block = item.block
    modified = block.modified or block.created
    if modified.tzinfo is None:
        return modified.replace(tzinfo=timezone.utc)
    return modified.astimezone(timezone.utc)


def get_pattern(exclude: str | None) -> Pattern[str]:
    if not exclude:
        exclude = "a^"
    try:
        return compile_user_regex(exclude)
    except re.error as e:
        raise RouteException(f"Wrong pattern format: {exclude} ({e})") from e


@dataclass
class OnlyItems:
    """The items that an export is limited to, as paths in the exported folder."""

    documents: set[str]
    """The documents; their translations and the folders they are in go too."""
    folders: set[str]
    """The other folders, without their documents."""


def read_only_items(value: Any) -> OnlyItems | None:
    """Validate the items that an export is limited to.

    :param value: The parsed JSON: {"documents": [paths], "folders": [paths]},
        or None for no limit.
    :return: The items, or None for no limit.
    :raises ValueError: If the value is invalid.
    """
    if value is None:
        return None
    lists = (
        [value.get("documents"), value.get("folders")]
        if isinstance(value, dict)
        else [None]
    )
    for paths in lists:
        if not isinstance(paths, list) or not all(isinstance(p, str) for p in paths):
            raise ValueError("The documents and folders must be lists of paths.")
    return OnlyItems(set(value["documents"]), set(value["folders"]))


def item_pattern(
    root_path: str, exclude: str | None, only: OnlyItems | None
) -> Pattern[str]:
    """Return the pattern of the documents and folders left out of an export.

    :param root_path: Path of the exported folder.
    :param exclude: The exclusion pattern, if any.
    :param only: The items that the export is limited to, if any.
    :return: The pattern for the TIM paths of the documents and folders. It is
        not for the files: they follow their documents.
    :raises RouteException: If the exclusion pattern is invalid.
    """
    excluded = get_pattern(exclude)
    if only is None:
        return excluded
    folders = set(only.folders)
    for path in only.documents:
        folders.update(str(p) for p in PurePosixPath(path).parents)
    wanted = [re.escape(path) for path in sorted(folders)]
    # A translation is at document/language.
    wanted += [f"{re.escape(path)}(?:/[^/]+)?" for path in sorted(only.documents)]
    others = f"^{re.escape(root_path)}/(?!(?:{'|'.join(wanted)})$)"
    return re.compile(f"(?:{excluded.pattern})|{others}")


# Files whose content is compressed already: stored as they are, because
# deflating them again costs time and saves nothing.
STORED_SUFFIXES = frozenset(
    {
        ".7z",
        ".aac",
        ".avi",
        ".bz2",
        ".docx",
        ".flac",
        ".gif",
        ".gz",
        ".jpeg",
        ".jpg",
        ".m4a",
        ".m4v",
        ".mkv",
        ".mov",
        ".mp3",
        ".mp4",
        ".odp",
        ".ods",
        ".odt",
        ".ogg",
        ".opus",
        ".png",
        ".pptx",
        ".rar",
        ".webm",
        ".webp",
        ".xlsx",
        ".xz",
        ".zip",
    }
)


# Room in a ZIP for what a file takes besides its content and its path: the
# two headers of the entry, or the entry in left_out_files.
ZIP_FILE_OVERHEAD = 300


@dataclass
class ImporterLimits:
    """What an importing TIM tells when it is asked which files it has."""

    # Paths of the files that it has with the same content.
    known: set[str]
    # The largest ZIP that it takes, and the largest content of one.
    max_size: int
    max_unpacked_size: int
    # The largest file that it wants in a ZIP; None: no limit.
    max_file_size: int | None


@dataclass
class SeparateFile:
    """A file of an export that is to be sent beside the ZIP."""

    path: str
    upload: UploadedFile
    sha1: str
    size: int
    # The documents that it belongs to.
    documents: list[str]


@dataclass
class PushTarget:
    """The importing TIM of an export that can also send files beside the ZIP."""

    # Asks the importing TIM, given the files of the export by path. Not
    # called if there are none.
    ask: Callable[[dict[str, FileInfo]], ImporterLimits]
    # Whether to send beside the ZIP also the files over the limit of one file.
    large_files: bool
    # Filled by the export: the files that the ZIP leaves out but that are
    # to be sent after it. The ZIP does not tell that they are missing.
    separate: list[SeparateFile] = field(default_factory=list)


def transfer_storage() -> Path:
    """Return the directory for temporary files: the disk of the uploads.

    The default directory, /tmp, is in memory in the containers of TIM, and
    files on this disk can be moved to be uploads.

    :return: The directory, created if it did not exist.
    """
    storage = get_storage_path(BlockType.File)
    storage.mkdir(parents=True, exist_ok=True)
    return storage


def transfer_temp_file() -> IO[bytes]:
    """Open a temporary file on the disk of the uploads.

    It has a name, because a file without one cannot be truncated on every
    disk that a container may have for the uploads.

    :return: The open file; closing it deletes it.
    """
    return tempfile.NamedTemporaryFile(prefix=".transfer-", dir=transfer_storage())


def send_zip(archive: IO[bytes], name: str) -> Response:
    """Send a ZIP from build_folder_zip as an attachment.

    :param archive: The ZIP; it is closed after it is sent.
    :param name: File name of the download.
    :return: The response, with the size of the ZIP.
    """
    size = archive.seek(0, 2)
    archive.seek(0)
    response = send_file(
        cast(BinaryIO, archive),
        mimetype="application/zip",
        as_attachment=True,
        download_name=name,
    )
    # Flask knows only the size of a path or a BytesIO.
    response.content_length = size
    return response


@contextmanager
def zip_on_disk(name: str) -> Iterator[IO[bytes]]:
    """Give a temporary file for a ZIP; when it is written, tell its time and size.

    :param name: What is made, for the log.
    :return: Context manager that gives the file. After it the file is at its
        beginning, and the caller closes it; after an error it is closed.
    """
    archive = transfer_temp_file()
    timer = StepTimer(name)
    try:
        with profiled(
            timer.name, current_app.config.get("ZIP_TRANSFER_PROFILE", False)
        ):
            yield archive
        size = archive.tell()
        archive.seek(0)
    except BaseException:
        archive.close()
        raise
    timer.done(f"{size / (1024 * 1024):.1f} MB")


def build_folder_zip(
    f: Folder,
    exclude: str | None = None,
    include_script: bool = False,
    base_time: datetime | None = None,
    local_files: dict[str, FileInfo] | None = None,
    max_size: int | None = None,
    max_unpacked_size: int | None = None,
    list_known: bool = False,
    target: PushTarget | None = None,
    merge_again: set[str] | None = None,
    with_files: bool = True,
    only: OnlyItems | None = None,
) -> IO[bytes]:
    """Build a folder ZIP with item metadata and permitted content.

    The caller must check view access to the root folder. Only the documents
    that the current user may copy, in the folders that the user can see, are
    written; if some are left out, the metadata has incomplete, so that the
    importing side does not take them for deleted.

    :param f: Source folder.
    :param exclude: Optional regular expression for excluded paths.
    :param include_script: Whether to include the local sync script in the archive.
    :param base_time: Time of the last sync with the importing side, if any.
        Documents unchanged since then get unchanged_since_base in the
        metadata, so the importer can tell that it deleted them itself.
    :param local_files: Files that the importing side has, by path; those
        with the same content are left out.
    :param max_size: The largest ZIP that the importing side takes: files
        that do not fit are left out. The documents are always in the ZIP,
        so it is larger than this if they alone are.
    :param max_unpacked_size: The same for the content of the ZIP unpacked.
    :param list_known: Whether to list the files left out because of
        local_files in a files manifest in the ZIP, so that the import can
        attach them also to documents that did not have them.
    :param target: The TIM that the ZIP is pushed to. It is asked for the
        files that it has and for its limits, instead of the parameters
        above, and the files that it has are listed as with list_known.
    :param merge_again: Paths that the last sync skipped; they do not get
        unchanged_since_base, so that the importer merges them again, and
        they are listed in the metadata, so that the importer does not
        delete them if this side does not have them.
    :param with_files: Whether to look for the files of the documents and
        add them. Without, the ZIP has only the documents and folders, and
        their macros are not expanded, which takes most of the time of a
        folder with many macros; tim_sync --fast asks for that.
    :param only: The documents and folders that the ZIP is limited to, if not
        all: tim_sync asks for that when documents are named to it.
    :return: The ZIP as a temporary file on disk, positioned at the
        beginning. The caller closes it, which deletes it.
    :raises RouteException: If the exclusion pattern or an archive path is invalid.
    """
    compiled = get_pattern(exclude)
    items_left_out = item_pattern(f.path, exclude, only)
    merge_again = merge_again or set()
    with (
        zip_on_disk(f"ZIP export of {f.path}") as archive,
        zipfile.ZipFile(archive, "w", zipfile.ZIP_DEFLATED) as zf,
    ):
        user = get_current_user_object()
        metadata_items = [zip_item_metadata(f, "", user)]
        exported: dict[str, DocInfo] = {}
        incomplete = add_folder_to_zip(
            zf,
            f,
            items_left_out,
            user,
            metadata_items,
            base_time=base_time,
            exported=exported,
            aliases=plan_aliases(f, items_left_out, user),
        )
        for meta in metadata_items:
            if meta.get("path") in merge_again:
                meta.pop("unchanged_since_base", None)
        known: dict[str, FileInfo] = {}
        item_paths = {item["path"] for item in metadata_items}
        found = (
            files_to_export(f.path, exported, item_paths)
            if with_files
            else ExportedFiles()
        )
        # Files that the pattern matches stay in TIM, as its documents do;
        # tim_sync does not list them as local, so they would go every time.
        files = {
            path: upload
            for path, upload in found.files.items()
            if not compiled.search(excluded_path(f.path, path))
        }
        unavailable = [
            note
            for note in found.unavailable
            if not compiled.search(excluded_path(f.path, note["path"]))
        ]
        # Also the files that the importing side has are listed with their
        # ids: it may have one under another id, as from a transfer before
        # machine ids, and then saves it with this id from its own copy.
        attachments = attachment_metadata(files, exported, found.outside)
        # The importing side may have a file in another place of the same folder:
        # beside the documents, or in the folder of another document; and without
        # the id in its name.
        local_ids: dict[int, FileInfo] = {}
        local_places: dict[str, list[FileInfo]] = {}
        for path, info in (local_files or {}).items():
            if info.id:
                local_ids[info.id] = info
            local_places.setdefault(beside_document(path), []).append(info)
        for path, upload in list(files.items()):
            same_id = local_ids.get(upload.id)
            for info in (
                *([same_id] if same_id is not None else []),
                *local_places.get(beside_document(path), []),
                *local_places.get(
                    join_location(
                        beside_document(path).rpartition("/")[0], upload.filename
                    ),
                    [],
                ),
            ):
                if same_content(upload, info):
                    known[path] = info
                    del files[path]
                    break
        max_file_size = current_app.config.get("ZIP_TRANSFER_MAX_FILE_SIZE")
        manifest: dict[str, FileInfo] = {}
        if target is not None and files:
            manifest = {
                path: FileInfo(upload.sha1_digest, upload.size, upload.id)
                for path, upload in files.items()
            }
            importer = target.ask(manifest)
            max_size = importer.max_size
            max_unpacked_size = importer.max_unpacked_size
            if importer.max_file_size is not None:
                max_file_size = min(
                    importer.max_file_size, max_file_size or importer.max_file_size
                )
            for path in importer.known & files.keys():
                known[path] = manifest[path]
                del files[path]
        # What is written last: the metadata, which takes less when deflated,
        # and the central directory, which repeats the header of each entry.
        reserved = len(json.dumps(metadata_items, indent=2).encode()) + sum(
            ZIP_FILE_OVERHEAD + len(item["path"].encode()) for item in metadata_items
        )
        rooms: list[int] = []
        if max_size is not None:
            rooms.append(max_size - archive.tell() - reserved)
        if max_unpacked_size is not None:
            unpacked = sum(info.file_size for info in zf.infolist())
            rooms.append(max_unpacked_size - unpacked - reserved)
        if rooms:
            # The files take room also when they are only listed.
            listed = sum(
                ZIP_FILE_OVERHEAD + 2 * len(path.encode()) for path in [*known, *files]
            )
            rooms = [room - listed for room in rooms]
        left_out = add_files_to_zip(
            zf,
            files,
            max_file_size,
            min(rooms, default=None),
        )
        if target is not None:
            documents_of = {item["path"]: item["documents"] for item in attachments}
            separate: set[str] = set()
            for item in left_out:
                if target.large_files or item["limit"] != "file":
                    separate.add(str(item["path"]))
            target.separate = [
                SeparateFile(
                    path,
                    files[path],
                    manifest[path].sha1,
                    files[path].size,
                    documents_of[path],
                )
                for path in sorted(separate)
            ]
            left_out = [item for item in left_out if item["path"] not in separate]
        host = (current_app.config.get("TIM_HOST") or "").rstrip("/")
        metadata: dict[str, Any] = {
            "version": 1,
            "source": {
                "url": host,
                "folder": f.path,
                "user": user.name,
            },
            "items": metadata_items,
        }
        machine_id = this_machine()
        if machine_id != NO_MACHINE_ID:
            # The ids of the items are global: the importing side may keep them.
            metadata["source"]["machine_id"] = machine_id
        if attachments:
            metadata["attachments"] = attachments
        if incomplete:
            # Without the paths, which the user may not see.
            metadata["incomplete"] = True
        if exclude:
            # A synced folder leaves the same items out of later pulls.
            metadata["exclude"] = exclude
        if merge_again:
            # The importing side keeps these: they were not the same at the
            # last sync, so missing here does not mean deleted here.
            metadata["merge_again"] = sorted(merge_again)
        if left_out:
            metadata["left_out_files"] = left_out
        if unavailable:
            # Missing from the disk of this TIM, so not in the ZIP; told to
            # the importer so that it can list them.
            metadata["unavailable_files"] = sorted(
                unavailable, key=lambda item: item["path"]
            )
        if found.not_shown:
            # Files of documents outside the folder that everyone may not see.
            metadata["not_shown_files"] = found.not_shown
        # Without an explicit ZipInfo, writestr would use the server's local
        # time (UTC in containers), which clients read as TIM's local time.
        now = get_current_time()
        if with_files:
            # A sync without the files lists the files attached after this.
            metadata["files_exported_at"] = now.isoformat()
        zf.writestr(
            zip_info_at(ZIP_METADATA_NAME, now),
            json.dumps(metadata, ensure_ascii=False, indent=2),
        )
        if known and (list_known or target is not None):
            zf.writestr(
                zip_info_at(FILES_MANIFEST_NAME, now), files_manifest_json(known)
            )
        if include_script:
            script_path = Path(__file__).resolve().with_name("tim_sync.py")
            zf.writestr(
                zip_info_at("tim_sync.py", now),
                script_path.read_text(encoding="utf-8"),
            )
    return archive


def excluded_path(root_path: str, path: str) -> str:
    """Return the path by which an exclusion pattern tells whether a file is left out.

    :param root_path: TIM path of the exported folder.
    :param path: Path of the file in the ZIP.
    :return: The file as if its document were a folder, such as
        courses/moniste/kuva.png, so that what matches a document matches its
        files too. A file that is not in local.files is where it is.
    """
    owner = owner_path(path)
    if owner is None:
        return join_location(root_path, path)
    return f"{tim_item_path(root_path, owner)}/{path.rsplit('/', 1)[-1]}"


def attachment_metadata(
    files: dict[str, UploadedFile],
    exported: dict[str, DocInfo],
    outside: dict[int, set[str]],
) -> list[dict[str, Any]]:
    """List the id, creation time and documents of each exported file.

    A file can belong to several documents, such as copies of a document,
    which refer to it by its id. With global ids, the importing side gives
    the file the same id and makes it belong to the same documents.

    :param files: The exported files by path relative to the exported folder.
    :param exported: The exported documents by path relative to the folder.
    :param outside: The documents that refer to each file that belongs only to
        documents outside the folder, by the id of the file. In the other TIM,
        the file belongs to them.
    :return: One {path, id, created, documents} for each file, by path;
        documents lists the paths of the exported documents it belongs to.
    """
    paths_of: dict[int, list[str]] = {}
    for doc_path, doc in exported.items():
        paths_of.setdefault(doc.id, []).append(doc_path)
    items = []
    for path, upload in sorted(files.items()):
        block = upload.block
        documents = sorted(
            doc_path
            for parent in block.parents
            for doc_path in paths_of.get(parent.id, [])
        ) or sorted(outside.get(upload.id, set()))
        items.append(
            {
                "path": path,
                "id": upload.id,
                "created": block.created.isoformat() if block.created else None,
                "documents": documents,
            }
        )
    return items


def zip_item_info(item: Item, path: str) -> zipfile.ZipInfo:
    """Create a ZIP entry with the item's modification time.

    :param item: Document or folder to export.
    :param path: Entry path inside the ZIP archive.
    :return: ZIP entry metadata with DOS date_time and UTC extra timestamp.
    """
    return zip_info_at(path, get_item_modified_utc(item))


def relative_doc_path(target: str, folder: str) -> str | None:
    """Return the path of a document relative to a folder, as rd takes it.

    TIM looks for a path first from the root and then from the folder of
    the referring document, so a path in the same folder has no "./".

    :param target: Path of the referenced document.
    :param folder: Folder of the referring document.
    :return: Such as "koti", "../koti" or "tehtavat/t1"; None if the path
        would leave the top folder, or the user's own folder under users,
        so that a full path is better.
    """
    parts = target.split("/")
    base = folder.split("/") if folder else []
    common = 0
    while common < min(len(parts) - 1, len(base)) and parts[common] == base[common]:
        common += 1
    if common < (2 if parts[0] == "users" else 1):
        return None
    return "../" * (len(base) - common) + "/".join(parts[common:])


def references_by_path(
    blocks: list[dict], user: User, relative_to: str | None = None
) -> list[dict]:
    """Give the blocks that refer to a document by id its path instead.

    Only documents that the user can see get their path; other references
    keep the id.

    :param blocks: Blocks as DocParagraph.dict gives them; their attrs are
        replaced, not changed.
    :param user: The user whose view access is checked.
    :param relative_to: Folder of the referring document, to give paths
        relative to it where relative_doc_path can; None for full paths.
    :return: The same blocks.
    """
    paths: dict[str, str | None] = {}
    for block in blocks:
        attrs = block.get("attrs") or {}
        ref = attrs.get("rd")
        if not isinstance(ref, str) or not ref.isdigit():
            continue
        if ref not in paths:
            target = DocEntry.find_by_id(int(ref))
            paths[ref] = (
                (
                    relative_to is not None
                    and relative_doc_path(target.path, relative_to)
                    or target.path
                )
                if target is not None and user.has_view_access(target)
                else None
            )
        if paths[ref]:
            # A copy, as the dict is the paragraph's own.
            block["attrs"] = {**attrs, "rd": paths[ref]}
    return blocks


def add_translations_to_zip(
    zf: zipfile.ZipFile,
    doc: DocInfo,
    zip_path: str,
    exclude_re: Pattern[str],
    user: User,
    metadata_items: list[dict],
    base_time: datetime | None,
    exported: dict[str, DocInfo] | None = None,
) -> bool:
    """Add the translations of a document that the user may copy.

    :param zf: The ZIP.
    :param doc: The original document.
    :param zip_path: Path of the document in the ZIP.
    :param exclude_re: Compiled regex for excluded item paths.
    :param user: Exporting user.
    :param metadata_items: Metadata list to which the translations are added.
    :param base_time: Time of the last sync with the importing side, if any.
    :param exported: Exported documents by their ZIP path, to which the
        translations are added, so that their files are exported too.
    :return: True if a translation was left out for missing copy access.
    """
    left_out = False
    for tr in doc.translations:
        if tr.id == doc.id or not tr.lang_id:
            continue
        if exclude_re.search(tr.path):
            continue
        if not user.has_copy_access(tr):
            left_out = True
            continue
        tr_path = translation_zip_path(zip_path, tr.lang_id)
        meta = write_document_to_zip(zf, tr, tr_path, user, base_time)
        meta["translation_of"] = zip_path
        meta["lang"] = tr.lang_id
        metadata_items.append(meta)
        if exported is not None:
            exported[tr_path] = tr
    return left_out


def zip_info_at(
    path: str, modified: datetime, compress: bool = True
) -> zipfile.ZipInfo:
    """Create a ZIP entry with the given modification time.

    The DOS date_time is in TIM's local timezone regardless of the server's
    timezone, and the UTC time is also stored as an extended timestamp.

    :param path: Entry path inside the ZIP archive.
    :param modified: Timezone-aware modification time.
    :param compress: Whether to deflate the content; otherwise it is stored.
    :return: ZIP entry metadata with DOS date_time and UTC extra timestamp.
    """
    local_time = modified.astimezone(local_timezone)
    if local_time.year < 1980:
        date_time = (1980, 1, 1, 0, 0, 0)
    elif local_time.year > 2107:
        date_time = (2107, 12, 31, 23, 59, 58)
    else:
        date_time = (
            local_time.year,
            local_time.month,
            local_time.day,
            local_time.hour,
            local_time.minute,
            local_time.second,
        )
    info = zipfile.ZipInfo(path, date_time)
    info.compress_type = zipfile.ZIP_DEFLATED if compress else zipfile.ZIP_STORED
    if path.endswith("/"):
        info.external_attr = (0o40775 << 16) | 0x10
    timestamp = int(modified.timestamp())
    if 0 <= timestamp <= 0xFFFFFFFF:
        info.extra = struct.pack("<HHBI", 0x5455, 5, 1, timestamp)
    return info


def zip_item_rights(item: Item, user: User) -> list[dict] | None:
    """Return exported rights for an item, or None if the user cannot manage it.

    :param item: Document or folder whose access rights are read.
    :param user: User performing the export.
    :return: Sorted list of serialized right dictionaries, or None.
    """
    if not user.has_manage_access(item):
        return None
    rights: list[dict] = []
    for access in item.block.accesses.values():
        duration = access.duration
        rights.append(
            {
                "group": access.usergroup.name,
                "type": access.access_type.name,
                "accessible_from": (
                    access.accessible_from.isoformat()
                    if access.accessible_from is not None
                    else None
                ),
                "accessible_to": (
                    access.accessible_to.isoformat()
                    if access.accessible_to is not None
                    else None
                ),
                "duration_microseconds": (
                    (duration.days * 86400 + duration.seconds) * 1000000
                    + duration.microseconds
                    if duration is not None
                    else None
                ),
                "duration_from": (
                    access.duration_from.isoformat()
                    if access.duration_from is not None
                    else None
                ),
                "duration_to": (
                    access.duration_to.isoformat()
                    if access.duration_to is not None
                    else None
                ),
                "require_confirm": access.require_confirm,
            }
        )
    rights.sort(key=lambda right: (right["group"], right["type"]))
    return rights


def write_document_to_zip(
    zf: zipfile.ZipFile,
    doc: DocInfo,
    zip_path: str,
    user: User,
    base_time: datetime | None,
) -> dict:
    """Write the text of a document or translation to a ZIP.

    Of a pure text document (see plain_files), only the content of the file
    is written, and the rest of the document goes to the metadata.

    :param zf: The ZIP.
    :param doc: The document or translation.
    :param zip_path: Its path in the ZIP.
    :param user: User performing the export.
    :param base_time: Time of the last sync with the importing side, if any.
    :return: Metadata of the document, with the SHA-1 of the text written,
        which tim_sync compares with the local file to tell whether it was
        changed after the transfer.
    """
    version = doc.document.get_version()
    blocks = [par.dict() for par in doc.document]
    # A translation refers to the blocks of its original, so it is no file.
    plain = plain_content(blocks) if isinstance(doc, DocEntry) else None
    if plain is not None:
        text = plain
    else:
        writer = DocumentWriter(blocks, export_ids=True)  # type: ignore[no-untyped-call]
        text = writer.get_text().encode("utf-8")
    zf.writestr(zip_item_info(doc, zip_path), text)
    meta = zip_item_metadata(doc, zip_path, user, base_time, version)
    if plain is not None:
        meta[PLAIN_TEMPLATE_KEY] = plain_template(blocks)
    meta["sha1"] = hashlib.sha1(text).hexdigest()
    return meta


def zip_item_metadata(
    item: Item,
    path: str,
    user: User,
    base_time: datetime | None = None,
    version: Version | None = None,
) -> dict:
    """Build metadata dictionary for a ZIP item, including last_modified for docs.

    :param item: Document or folder being exported.
    :param path: Relative path of the item inside the ZIP archive.
    :param user: User performing the export.
    :param base_time: Time of the last sync with the importing side, if any.
    :param version: Version of the document whose text was exported; read
        before the text, so that it is never newer than the text.
    :return: Metadata dictionary stored in .tim-metadata.json.
    """
    meta: dict = {
        "path": path,
        "type": "folder" if isinstance(item, Folder) else "document",
        "title": item.title,
        "rights": zip_item_rights(item, user),
    }
    block = item.block
    if block is not None and block.created is not None:
        # With global ids, the importing side keeps the creation time too.
        meta["created"] = block.created.isoformat()
    if isinstance(item, Folder):
        meta["folder_id"] = item.id
    else:
        meta["last_modified"] = get_item_modified_utc(item).isoformat()
        # Identify the exported document version for a later 3-way merge:
        # version of document doc_id on origin is Base.
        meta["doc_id"] = item.id
        meta["exported_at"] = get_current_time().isoformat()
        meta["origin"] = get_tim_origin()
        if version is not None:
            meta["version"] = list(version)
        if base_time is not None and is_unchanged_since(item.id, base_time):
            meta["unchanged_since_base"] = True
    return meta


@dataclass
class AliasPlan:
    """The documents of a folder that have several paths in it (aliases).

    Such a document is written once, at its chosen path, and its other paths
    in the folder are listed in its metadata, so that the importing side
    makes them paths of one document instead of separate documents.
    """

    others: dict[str, list[dict[str, Any]]] = field(default_factory=dict)
    """The other paths of each chosen path, relative to the folder, with
    whether each is public."""

    left_out: set[str] = field(default_factory=set)
    """TIM paths of the documents that are not written."""


def plan_aliases(root: Folder, exclude_re: Pattern[str], user: User) -> AliasPlan:
    """Choose the path at which each document of several paths is written.

    TIM has no main path for a document, so a public one is chosen before
    others, and of those the first in path order. Paths that the exclusion
    pattern matches, or that are in a folder that the user cannot see, do not
    count. Paths outside the folder are not listed: the document is written at
    each of its paths in the folder as before.

    :param root: Exported folder.
    :param exclude_re: Compiled regex for excluded item paths.
    :param user: Exporting user.
    :return: The plan.
    """
    prefix = root.path + "/"
    is_visible = folder_visibility(root, user)
    by_id: dict[int, list[DocEntry]] = {}
    for entry in run_sql(
        select(DocEntry).filter(DocEntry.name.startswith(prefix, autoescape=True))
    ).scalars():
        if not exclude_re.search(entry.path) and is_visible(
            entry.path.rpartition("/")[0]
        ):
            by_id.setdefault(entry.id, []).append(entry)
    plan = AliasPlan()
    for entries in by_id.values():
        if len(entries) < 2:
            continue
        chosen, *rest = sorted(entries, key=lambda e: (not e.public, e.path))
        plan.others[chosen.path[len(prefix) :]] = [
            {"path": e.path[len(prefix) :], "public": e.public} for e in rest
        ]
        plan.left_out.update(e.path for e in rest)
    return plan


def add_folder_to_zip(
    zf: zipfile.ZipFile,
    folder: Folder,
    exclude_re: Pattern[str],
    user: User,
    metadata_items: list[dict],
    base_path: str = "",
    base_time: datetime | None = None,
    exported: dict[str, DocInfo] | None = None,
    aliases: AliasPlan | None = None,
) -> bool:
    """Add folder contents recursively to ZIP while preserving folder structure.

    :param zf: Open ZIP file handle.
    :param folder: Folder to export.
    :param exclude_re: Compiled regex for excluded item paths.
    :param user: User performing the export (for access checks).
    :param metadata_items: Metadata entries for exported items.
    :param base_path: Parent path inside ZIP for current recursion level.
    :param base_time: Time of the last sync with the importing side, if any.
    :param exported: Exported documents by their ZIP path, filled here.
    :param aliases: Documents of several paths in the exported folder; each
        is written at one of them, see plan_aliases.
    :return: True if something was left out because the user may not copy a
        document or see a folder.
    """
    import posixpath

    left_out = False
    if base_path:
        zf.writestr(zip_item_info(folder, f"{base_path}/"), b"")
        metadata_items.append(zip_item_metadata(folder, base_path, user))

    for doc in folder.get_all_documents(include_subdirs=False):
        if exclude_re.search(doc.path):
            continue
        if not user.has_copy_access(doc):
            left_out = True
            continue
        if aliases is not None and doc.path in aliases.left_out:
            continue
        zip_path = (
            posixpath.join(base_path, doc.short_name) if base_path else doc.short_name
        )
        if zip_path == ZIP_METADATA_NAME:
            raise RouteException(f"ZIP metadata name conflicts with {doc.path}")
        report_progress(
            _("Building the ZIP: %(count)s documents")
            % {"count": len(exported) if exported is not None else ""},
            count=True,
        )
        meta = write_document_to_zip(zf, doc, zip_path, user, base_time)
        if doc.lang_id:
            # The language of the original; a translation has its own below.
            meta["lang"] = doc.lang_id
        if aliases is not None and zip_path in aliases.others:
            meta["aliases"] = aliases.others[zip_path]
        metadata_items.append(meta)
        if exported is not None:
            exported[zip_path] = doc
        if add_translations_to_zip(
            zf, doc, zip_path, exclude_re, user, metadata_items, base_time, exported
        ):
            left_out = True

    for subfolder in folder.get_all_folders():
        if exclude_re.search(subfolder.path):
            continue
        if not user.has_view_access(subfolder):
            left_out = True
            continue
        sub_path = (
            posixpath.join(base_path, subfolder.short_name)
            if base_path
            else subfolder.short_name
        )
        if sub_path == ZIP_METADATA_NAME:
            raise RouteException(f"ZIP metadata name conflicts with {subfolder.path}")
        if add_folder_to_zip(
            zf,
            subfolder,
            exclude_re,
            user,
            metadata_items,
            sub_path,
            base_time,
            exported,
            aliases,
        ):
            left_out = True
    return left_out


def add_files_to_zip(
    zf: zipfile.ZipFile,
    uploads: dict[str, UploadedFile],
    max_file: int | None,
    room: int | None,
) -> list[dict]:
    """Add the files that the exported documents refer to.

    A file larger than max_file is left out. The others are
    added from the smallest until ZIP_EXPORT_MAX_FILES_TOTAL or the room is
    full, so that as few files as possible are left to be sent alone.

    :param zf: Open ZIP file handle.
    :param uploads: The files by their path in the ZIP.
    :param max_file: Size of the largest file to add; None: no limit.
    :param room: Bytes that the files may take in the ZIP; None: no limit.
    :return: The files left out for their size: path, size, limit ("file"
        or "total") and the id of the upload, by which a client can fetch it
        alone (/api/zip-transfer/file).
    """
    max_total = current_app.config.get("ZIP_EXPORT_MAX_FILES_TOTAL")
    files = [(upload.size, path, upload) for path, upload in uploads.items()]
    if room is not None:
        max_total = room if max_total is None else min(max_total, room)
    total = 0
    left_out: list[dict] = []
    for size, path, upload in sorted(files, key=lambda file: file[:2]):
        if max_file is not None and size > max_file:
            left_out.append(
                {"path": path, "size": size, "limit": "file", "id": upload.id}
            )
            continue
        if max_total is not None and total + size > max_total:
            left_out.append(
                {"path": path, "size": size, "limit": "total", "id": upload.id}
            )
            continue
        total += size
        created = upload.block.created
        if created.tzinfo is None:
            created = created.replace(tzinfo=timezone.utc)
        compress = PurePosixPath(path).suffix.lower() not in STORED_SUFFIXES
        info = zip_info_at(path, created, compress)
        # The size tells zipfile whether the entry needs ZIP64.
        info.file_size = size
        with upload.filesystem_path.open("rb") as source, zf.open(info, "w") as entry:
            shutil.copyfileobj(source, entry, 1024 * 1024)
    return sorted(left_out, key=lambda item: item["path"])
