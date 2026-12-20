import json
import re
import struct
import zipfile
from datetime import datetime, timezone
from io import BytesIO
from pathlib import Path, PurePosixPath
from re import Pattern
from typing import Any

from flask import current_app

from timApp.auth.sessioninfo import get_current_user_object
from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.document.documentwriter import DocumentWriter
from timApp.document.version import Version
from timApp.document.version_blocks import is_unchanged_since
from timApp.folder.folder import Folder
from timApp.item.item import Item
from timApp.item.zip_attachments import FileInfo, files_to_export
from timApp.item.zip_import import ZIP_METADATA_NAME, get_tim_origin
from timApp.user.user import User
from timApp.util.flask.requesthelper import RouteException
from timApp.util.utils import get_current_time, local_timezone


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
        return re.compile(exclude)
    except re.error:
        raise RouteException(f"Wrong pattern format: {exclude}")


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


def build_folder_zip(
    f: Folder,
    exclude: str | None = None,
    include_script: bool = False,
    base_time: datetime | None = None,
    local_files: dict[str, FileInfo] | None = None,
) -> BytesIO:
    """Build a folder ZIP with item metadata and permitted content.

    The caller must check manage access to the root folder. Nested items are
    filtered by the current user's copy and view permissions.

    :param f: Source folder.
    :param exclude: Optional regular expression for excluded paths.
    :param include_script: Whether to include the local sync script in the archive.
    :param base_time: Time of the last sync with the importing side, if any.
        Documents unchanged since then get unchanged_since_base in the
        metadata, so the importer can tell that it deleted them itself.
    :param local_files: Files that the importing side has, by path; those
        with the same content are left out.
    :return: Seekable ZIP stream positioned at the beginning.
    :raises RouteException: If the exclusion pattern or an archive path is invalid.
    """
    compiled = get_pattern(exclude)

    memory_file = BytesIO()
    with zipfile.ZipFile(memory_file, "w", zipfile.ZIP_DEFLATED) as zf:
        user = get_current_user_object()
        metadata_items = [zip_item_metadata(f, "", user)]
        exported: dict[str, DocInfo] = {}
        add_folder_to_zip(
            zf,
            f,
            compiled,
            user,
            metadata_items,
            base_time=base_time,
            exported=exported,
        )
        conflicts: list[dict[str, str]] = []
        left_out = add_files_to_zip(
            zf,
            f,
            exported,
            {item["path"] for item in metadata_items},
            local_files,
            conflicts,
        )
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
        if exclude:
            # A synced folder leaves the same items out of later pulls.
            metadata["exclude"] = exclude
        if left_out:
            metadata["left_out_files"] = left_out
        if conflicts:
            metadata["file_conflicts"] = conflicts
        # Without an explicit ZipInfo, writestr would use the server's local
        # time (UTC in containers), which clients read as TIM's local time.
        now = get_current_time()
        zf.writestr(
            zip_info_at(ZIP_METADATA_NAME, now),
            json.dumps(metadata, ensure_ascii=False, indent=2),
        )
        if include_script:
            script_path = Path(__file__).resolve().with_name("tim_sync.py")
            zf.writestr(
                zip_info_at("tim_sync.py", now),
                script_path.read_text(encoding="utf-8"),
            )

    memory_file.seek(0)
    return memory_file


def zip_item_info(item: Item, path: str) -> zipfile.ZipInfo:
    """Create a ZIP entry with the item's modification time.

    :param item: Document or folder to export.
    :param path: Entry path inside the ZIP archive.
    :return: ZIP entry metadata with DOS date_time and UTC extra timestamp.
    """
    return zip_info_at(path, get_item_modified_utc(item))


def export_with_reference_paths(doc: DocInfo, user: User) -> str:
    """Return the markdown of a document with references by path.

    TIM's copy of a reference writes rd="<document id>". The id is
    different in another TIM, so a reference to a document that the user
    can see gets its path instead, which works wherever the same path is.

    :param doc: The document to export.
    :param user: The exporting user.
    :return: The markdown, as export_markdown gives it.
    """
    blocks = [par.dict() for par in doc.document]
    # With global ids, an id refers to the same document in every TIM.
    if current_app.config.get("TIM_MACHINE_ID", -1) < 0:
        blocks = references_by_path(blocks, user)
    writer = DocumentWriter(blocks, export_ids=True)  # type: ignore[no-untyped-call]
    return writer.get_text()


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


def translation_zip_path(zip_path: str, lang_id: str) -> str:
    """Return the path in a ZIP of a translation of a document.

    In TIM a translation is at <document>/<language>, but in a ZIP the
    document is a file, so the translation is <document>[<language>]
    beside it. TIM names cannot have brackets, so the name is unambiguous.

    :param zip_path: Path of the document in the ZIP.
    :param lang_id: Language of the translation, such as en-GB.
    :return: Such as kissat[en-GB].
    """
    return f"{zip_path}[{lang_id}]"


def add_translations_to_zip(
    zf: zipfile.ZipFile,
    doc: DocInfo,
    zip_path: str,
    exclude_re: Pattern[str],
    user: User,
    metadata_items: list[dict],
    base_time: datetime | None,
) -> None:
    """Add the translations of a document that the user may copy.

    :param zf: The ZIP.
    :param doc: The original document.
    :param zip_path: Path of the document in the ZIP.
    :param exclude_re: Compiled regex for excluded item paths.
    :param user: Exporting user.
    :param metadata_items: Metadata list to which the translations are added.
    :param base_time: Time of the last sync with the importing side, if any.
    """
    for tr in doc.translations:
        if tr.id == doc.id or not tr.lang_id:
            continue
        if exclude_re.search(tr.path) or not user.has_copy_access(tr):
            continue
        tr_path = translation_zip_path(zip_path, tr.lang_id)
        version = tr.document.get_version()
        zf.writestr(
            zip_item_info(tr, tr_path),
            export_with_reference_paths(tr, user).encode("utf-8"),
        )
        meta = zip_item_metadata(tr, tr_path, user, base_time, version)
        meta["translation_of"] = zip_path
        meta["lang"] = tr.lang_id
        metadata_items.append(meta)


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
    if not isinstance(item, Folder):
        meta["last_modified"] = get_item_modified_utc(item).isoformat()
        # Identify the exported document version for a later 3-way merge:
        # version of document doc_id on origin is Base. Without version, as
        # in older ZIPs, the version active at exported_at is Base.
        meta["doc_id"] = item.id
        meta["exported_at"] = get_current_time().isoformat()
        meta["origin"] = get_tim_origin()
        if version is not None:
            meta["version"] = list(version)
        if base_time is not None and is_unchanged_since(item.id, base_time):
            meta["unchanged_since_base"] = True
    return meta


def add_folder_to_zip(
    zf: zipfile.ZipFile,
    folder: Folder,
    exclude_re: Pattern[str],
    user: User,
    metadata_items: list[dict],
    base_path: str = "",
    base_time: datetime | None = None,
    exported: dict[str, DocInfo] | None = None,
) -> None:
    """Add folder contents recursively to ZIP while preserving folder structure.

    :param zf: Open ZIP file handle.
    :param folder: Folder to export.
    :param exclude_re: Compiled regex for excluded item paths.
    :param user: User performing the export (for access checks).
    :param metadata_items: Metadata entries for exported items.
    :param base_path: Parent path inside ZIP for current recursion level.
    :param base_time: Time of the last sync with the importing side, if any.
    :param exported: Exported documents by their ZIP path, filled here.
    :return: None
    """
    import posixpath

    if base_path:
        zf.writestr(zip_item_info(folder, f"{base_path}/"), b"")
        metadata_items.append(zip_item_metadata(folder, base_path, user))

    for doc in folder.get_all_documents(include_subdirs=False):
        if exclude_re.search(doc.path):
            continue
        if not user.has_copy_access(doc):
            continue
        zip_path = (
            posixpath.join(base_path, doc.short_name) if base_path else doc.short_name
        )
        if zip_path == ZIP_METADATA_NAME:
            raise RouteException(f"ZIP metadata name conflicts with {doc.path}")
        version = doc.document.get_version()
        zf.writestr(
            zip_item_info(doc, zip_path),
            export_with_reference_paths(doc, user).encode("utf-8"),
        )
        metadata_items.append(
            zip_item_metadata(doc, zip_path, user, base_time, version)
        )
        if exported is not None:
            exported[zip_path] = doc
        add_translations_to_zip(
            zf, doc, zip_path, exclude_re, user, metadata_items, base_time
        )

    for subfolder in folder.get_all_folders():
        if exclude_re.search(subfolder.path):
            continue
        if not user.has_view_access(subfolder):
            continue
        sub_path = (
            posixpath.join(base_path, subfolder.short_name)
            if base_path
            else subfolder.short_name
        )
        if sub_path == ZIP_METADATA_NAME:
            raise RouteException(f"ZIP metadata name conflicts with {subfolder.path}")
        add_folder_to_zip(
            zf,
            subfolder,
            exclude_re,
            user,
            metadata_items,
            sub_path,
            base_time,
            exported,
        )


def add_files_to_zip(
    zf: zipfile.ZipFile,
    folder: Folder,
    exported: dict[str, DocInfo],
    used: set[str],
    local_files: dict[str, FileInfo] | None = None,
    conflicts: list[dict[str, str]] | None = None,
) -> list[dict]:
    """Add the files that the exported documents refer to.

    A file larger than ZIP_TRANSFER_MAX_FILE_SIZE, and the files after the
    first ZIP_EXPORT_MAX_FILES_TOTAL bytes in path order, are left out.

    :param zf: Open ZIP file handle.
    :param folder: The exported folder.
    :param exported: Exported documents by their ZIP path.
    :param used: ZIP paths of the documents and folders; a file of the same
        path is left out.
    :param local_files: Files that the importing side has, by path; those
        with the same content are left out.
    :param conflicts: If given, gets the files left out because of their
        path: {path, document} when another document of the folder has a
        file of the same name, {path} when a document or folder has the path.
    :return: The files left out for their size: path, size, limit ("file"
        or "total") and the id of the upload, by which a client can fetch it
        alone (/api/zip-transfer/file).
    """
    max_file = current_app.config.get("ZIP_TRANSFER_MAX_FILE_SIZE")
    max_total = current_app.config.get("ZIP_EXPORT_MAX_FILES_TOTAL")
    total = 0
    left_out: list[dict] = []
    for path, upload in sorted(
        files_to_export(folder.path, exported, local_files, conflicts).items()
    ):
        if path in used or path == ZIP_METADATA_NAME:
            if conflicts is not None:
                conflicts.append({"path": path})
            continue
        size = upload.size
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
        zf.writestr(zip_info_at(path, created, compress), upload.data)
    return left_out
