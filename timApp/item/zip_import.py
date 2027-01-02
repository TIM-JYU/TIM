"""Import documents and folders from a ZIP archive."""

import contextlib
import html
import json
import re
import stat
import struct
import zipfile
from collections import Counter
from dataclasses import dataclass, field
from datetime import datetime, timedelta, timezone
from pathlib import PurePosixPath
from typing import IO, Any, Callable, Collection, Iterable
from urllib.parse import quote

from flask import Response, current_app, request
from filelock import Timeout
from sqlalchemy import select

from timApp.auth.accesshelper import (
    AccessDenied,
    get_folder_or_abort,
    verify_view_access,
)
from timApp.auth.sessioninfo import get_current_user_object
from timApp.auth.accesstype import AccessType
from timApp.auth.auth_models import BlockAccess
from timApp.document.conflict_notes import MERGE_NOTE_CLASS, has_conflict_class
from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.document.documentparser import DocumentParser
from timApp.document.documentwriter import DocumentWriter
from timApp.document.editing.editrequest import (
    get_pars_from_editor_text,
    verify_reference_access,
)
from timApp.document.editing.par_edit_access import (
    denied_pars,
    verify_settings_change,
    verify_update_access,
)
from timApp.document.exceptions import DocExistsError, ValidationException
from timApp.document.preloadoption import PreloadOption
from timApp.document.randutils import random_id
from timApp.document.renameids import check_and_rename_pluginnamehere
from timApp.document.translation.synchronize_translations import (
    synchronize_translations,
)
from timApp.folder.createopts import FolderCreationOptions
from timApp.folder.folder import Folder
from timApp.item.block import Block, BlockType
from timApp.item.item import Item
from timApp.item.zip_decisions import Action, decide, side_state
from timApp.item.zip_progress import report_progress
from timApp.item.zip_attachments import (
    Attachment,
    FILES_MANIFEST_NAME,
    FileInfo,
    TRANSLATION_PATH,
    AttachedFiles,
    attach_files,
    decoded,
    find_known_upload,
    has_own_uploads,
    UploadIndex,
    is_attachment,
    is_plain_file,
    read_files_manifest,
    referred_file_names,
    safe_relative_path,
    tim_item_path,
    translation_parts,
    translation_zip_path,
)
from timApp.item.plain_files import (
    PLAIN_TEMPLATE_KEY,
    fill_plain_template,
    new_plain_source,
    plain_content,
    plain_template,
)
from timApp.item.validation import has_special_chars, validate_item
from timApp.timdb.exceptions import TimDbException
from timApp.timdb.dbaccess import get_files_path
from timApp.upload.uploadedfile import UploadedFile
from timApp.item.zip_file_places import (
    beside_document,
    in_local_files,
    own_file_path,
    owner_path,
)
from timApp.item.zip_no_base import settle_blocks
from timApp.timdb.machine_id import is_official
from timApp.timdb.sqa import db, run_sql
from timApp.user.user import User
from timApp.user.usergroup import UserGroup
from timApp.util.disk_sync import flushed_together
from timApp.util.flask.requesthelper import RouteException
from timApp.item.zip_adopt import (
    Adoption,
    AdoptionError,
    adopt_ids,
    replace_ids,
)
from timApp.item.zip_ids import (
    KeptFile,
    KeptIds,
    apply_moves,
    changed_ids,
    given_id,
    given_time,
    files_here,
    check_ids_have_machine,
    check_private_ids,
    comes_back,
    keeps_ids,
    kept_files,
    may_move,
    plan_kept_ids,
    plan_restores,
    renamed_copies,
)
from timApp.util.flask.responsehelper import json_response
from timApp.util.safe_regex import compile_user_regex
from timApp.util.utils import get_current_time, join_location, local_timezone, slugify

try:
    from flask_babel import gettext as _
except ImportError:  # pragma: no cover
    from gettext import gettext as _

from timApp.document.in_block_conflicts import (
    broken_notes_error,
    drop_resolved_conflict_classes,
)
from timApp.document.block_merge import (
    build_merged_blocks,
    same_blocks,
    same_contents,
    summarize_merge,
)
from timApp.document.block_merge_warnings import (
    CONFLICT_ATTR,
    MergeSides,
    missing_block_message,
)
from timApp.document.version import Version
from timApp.util.logger import StepTimer, profiled_if_configured
from timApp.document.version_blocks import (
    VersionBlocks,
    get_base,
    read_version,
    is_unchanged_since,
)


ZIP_METADATA_NAME = ".tim-metadata.json"
ZIP_SYNC_SCRIPT_NAME = "tim_sync.py"
MAX_ENTRIES = 10000
MAX_UNCOMPRESSED_SIZE = 100 * 1024 * 1024
MISSING_PAR_ATTR = "tim_missing_par"
# How many times a document is read and merged again if another write
# changes it while it is being imported.
MAX_MERGE_ATTEMPTS = 3
# How many seconds an import waits for another one that writes the same document.
LOCK_TIMEOUT = 30


# The kind of a skip that only refused to delete an item: the item is
# still as it was, so the other side may import it.
NOT_DELETED = "not_deleted"


class StructureIssues(ValidationException):
    """Errors in the structure of a document text, such as areas without an
    end or task ids used twice, as a list of plain texts."""

    def __init__(self, issues: list[str], merged: bool) -> None:
        """Keep the issues.

        :param issues: The issues as plain text.
        :param merged: Whether merging the changes caused them; otherwise
            they are in the document as it came.
        """
        super().__init__("; ".join(issues))
        self.issues = issues
        self.merged = merged


def check_structure(
    parser: DocumentParser, merged: bool = False, allowed: Collection[str] = ()
) -> list[str]:
    """Refuse a document text whose structure has errors that TIM would refuse.

    A document as it came has passed the save of the TIM it came from, which
    refuses only the critical errors, such as duplicate paragraph ids. Other
    errors, such as an area end without a start, are left for its author to
    fix there. A merge must not add any error to those of the document as
    it came.

    :param parser: The parsed text.
    :param merged: Whether the text is the result of a merge.
    :param allowed: For a merge, the errors of the document as it came.
    :return: The errors that are let through.
    :raises StructureIssues: If the structure has errors that are refused.
    """
    result = parser.validate_structure()
    # The texts escape the ids for HTML.
    issues = [html.unescape(issue) for issue in result.get_issue_list()]
    if merged:
        refused = [issue for issue in issues if issue not in allowed]
    else:
        refused = issues if result.has_critical_issues else []
    if refused:
        raise StructureIssues(refused, merged)
    return issues


def structure_warning(
    path: str, issues: list[str], url: str, zip_source: dict[str, Any]
) -> dict[str, Any]:
    """Tell that a document was imported with the errors of its structure.

    :param path: The path of the document in the ZIP.
    :param issues: Its errors.
    :param url: The URL of the document here.
    :param zip_source: The source of the ZIP, as in structure_skip.
    :return: The entry: path, reason, issues, url and maybe source_url.
    """
    item = structure_skip(path, StructureIssues(issues, False), zip_source)
    item["reason"] = _(
        "Imported, but the document has errors in its structure, as it has "
        "where it came from. Fix them there."
    )
    item["url"] = url
    return item


def structure_skip(
    path: str, e: StructureIssues, zip_source: dict[str, Any]
) -> dict[str, Any]:
    """Tell that a document was not imported because of its structure.

    :param path: The path of the document in the ZIP.
    :param e: Its errors.
    :param zip_source: The source of the ZIP; with its url and folder, the
        entry gets a link to the document there, where it can be fixed.
    :return: The skipped entry: path, reason, issues and maybe source_url.
    """
    if e.merged:
        reason = _(
            "Merging the changes would break the structure of the document. "
            "Edit it on either side so that the changes do not overlap, and "
            "transfer again."
        )
    else:
        reason = _(
            "The document has errors in its structure. Fix them where it "
            "came from, and transfer again."
        )
    item: dict[str, Any] = {"path": path, "reason": reason, "issues": e.issues}
    url, folder = zip_source.get("url"), zip_source.get("folder")
    if not e.merged and isinstance(url, str) and url and isinstance(folder, str):
        item[
            "source_url"
        ] = f"{url.rstrip('/')}/view/{tim_item_path(folder.strip('/'), path)}"
    return item


def is_translation_in(doc: DocInfo, lang: str) -> bool:
    """Tell whether a document is a translation in a language.

    :param doc: The document that a path found.
    :param lang: The language of the translation looked for.
    :return: True for a translation, not the original, in the language.
    """
    from timApp.document.translation.translation import Translation

    return isinstance(doc, Translation) and doc.lang_id == lang


def create_zip_translation(
    source_path: str,
    lang: str,
    title: str | None,
    user: User,
    block_id: int | None = None,
) -> DocInfo:
    """Create an empty translation of a document for a ZIP import.

    As in creating a translation in TIM, the user needs manage access to
    the original, and the translation gets its rights.

    :param source_path: TIM path of the original document.
    :param lang: Language of the translation.
    :param title: Title of the translation, if any.
    :param user: Importing user.
    :param block_id: The id of the translation in the ZIP, to keep it, or None
        for a new id.
    :return: The translation.
    :raises ValidationException: If the original or the language is missing.
    :raises AccessDenied: Without manage access to the original.
    """
    # The translation routes import much of TIM, so only when needed.
    from timApp.document.docentry import create_document_and_block
    from timApp.document.translation.routes import is_valid_language_id
    from timApp.document.translation.translation import Translation
    from timApp.item.copy_rights import copy_rights

    source = DocEntry.find_by_path(source_path, try_translation=False)
    if not isinstance(source, DocEntry):
        raise ValidationException(
            _("The original document of the translation is not in TIM.")
        )
    if not is_valid_language_id(lang):
        raise ValidationException(_("Unknown language of the translation."))
    if not user.has_manage_access(source):
        raise AccessDenied(
            _("Missing manage access to the original document of the translation.")
        )
    if any(tr.lang_id == lang for tr in source.trs if tr.id != source.id):
        # Normally found by its path before this; never a second one.
        raise ValidationException(
            _("The document already has a translation in this language.")
        )
    owner = user.get_personal_group()
    cite_doc = create_document_and_block(owner, block_id=block_id)
    tr = Translation(doc_id=cite_doc.doc_id, src_docid=source.id, lang_id=lang)
    db.session.add(tr)
    tr.title = title
    source.trs.append(tr)
    copy_rights(source, tr, None, copy_expired=False)
    db.session.flush()
    return tr


def keep_zip_language(doc: DocEntry, lang: Any) -> bool:
    """Give a document the language of the original in the ZIP.

    A ZIP without a language, or with an unknown one, leaves it as it is.

    :param doc: The imported document.
    :param lang: The language in the metadata of the ZIP, if any.
    :return: Whether the language changed.
    """
    # The translation routes import much of TIM, so only when needed.
    from timApp.document.translation.routes import is_valid_language_id

    if not isinstance(lang, str) or not lang or doc.lang_id == lang:
        return False
    if not is_valid_language_id(lang):
        return False
    doc.lang_id = lang
    return True


@dataclass
class ZipEntry:
    path: str
    directory: bool
    modified: datetime | None
    content: str | None = None
    # Raw bytes of an attachment; then content is None.
    data: bytes | None = None
    # Content of a pure text file (see plain_files); the import makes the
    # source of the document of it to content.
    plain: bytes | None = None


def plain_file_source(
    data: bytes, name: str, meta: dict[str, Any], doc: DocInfo | None
) -> str | None:
    """Make the source of the document that a pure text file is.

    :param data: Content of the file.
    :param name: Name of the file.
    :param meta: Metadata item of the document from the ZIP. Its template is
        the document as it was exported, so the merge sees as changes of the
        ZIP side only what was changed in the file.
    :param doc: The existing document at the path, or None.
    :return: The source, or None if the file cannot be kept as it is.
    """
    template = meta.get(PLAIN_TEMPLATE_KEY)
    if isinstance(template, str):
        return fill_plain_template(template, data)
    if doc is None:
        return new_plain_source(name, data)
    # The file was not exported from here, so it has no ids of its own.
    blocks = [par.dict() for par in doc.document]
    if plain_content(blocks) is None:
        # An ordinary document with a dot in the name, such as lib.js.
        return decoded(data)
    return fill_plain_template(plain_template(blocks), data)


def parse_zip_right(right: dict[str, Any]) -> dict[str, Any]:
    """Validate a ZIP right and convert its timestamps and duration.

    :param right: JSON object describing a group right.
    :return: Right with parsed access type, timestamps, and duration.
    :raises RouteException: If the right has invalid fields.
    """
    try:
        group = right["group"]
        access_type = AccessType[right["type"]]
        if not isinstance(group, str) or not group:
            raise ValueError("Invalid group name")
        result: dict[str, Any] = {"group": group, "type": access_type}
        for key in ("accessible_from", "accessible_to", "duration_from", "duration_to"):
            value = right.get(key)
            if value is not None:
                if not isinstance(value, str):
                    raise ValueError(f"Invalid {key}")
                value = datetime.fromisoformat(value)
                if value.tzinfo is None:
                    value = value.replace(tzinfo=timezone.utc)
            result[key] = value
        duration = right.get("duration_microseconds")
        if duration is not None and (type(duration) is not int or duration < 0):
            raise ValueError("Invalid duration")
        result["duration"] = (
            timedelta(microseconds=duration) if duration is not None else None
        )
        confirm = right.get("require_confirm")
        if confirm is not None and not isinstance(confirm, bool):
            raise ValueError("Invalid confirmation flag")
        result["require_confirm"] = confirm
        return result
    except (KeyError, TypeError, ValueError, OverflowError) as e:
        raise RouteException(f"Invalid ZIP right: {e}") from e


MAX_SOURCE_NAME_LENGTH = 500


def folder_display_name(folder_path: str) -> str:
    """Return a folder of this TIM as host/path, for naming it in marker texts.

    :param folder_path: Folder path.
    :return: Name such as tim.jyu.fi/users/me/folder.
    """
    return display_location(get_tim_origin(), folder_path)


def display_location(url: str, folder_path: str) -> str:
    """Return a TIM folder as host/path without the scheme.

    :param url: TIM address.
    :param folder_path: Folder path.
    :return: Name such as tim.jyu.fi/users/me/folder.
    """
    host = re.sub(r"^[a-z][a-z0-9+.-]*://", "", url.strip(), flags=re.I).rstrip("/")
    return f"{host}/{folder_path.strip('/')}" if host else folder_path.strip("/")


def get_tim_origin() -> str:
    """Return this TIM instance's host URL in a normalized, comparable form.

    :return: Lowercase TIM_HOST without trailing slashes, or an empty string.
    """
    return str(current_app.config.get("TIM_HOST") or "").strip().rstrip("/").lower()


def parse_zip_base_info(item: dict[str, Any]) -> None:
    """Validate the optional Base identification fields of a ZIP metadata item.

    Converts exported_at to a timezone-aware datetime in place.

    :param item: Metadata item that may contain doc_id, exported_at and origin.
    :raises RouteException: If a present field has an invalid value.
    """
    doc_id = item.get("doc_id")
    if doc_id is not None and type(doc_id) is not int:
        raise RouteException("Invalid ZIP metadata doc_id.")
    origin = item.get("origin")
    if origin is not None and not isinstance(origin, str):
        raise RouteException("Invalid ZIP metadata origin.")
    version = item.get("version")
    if version is not None:
        if not (
            isinstance(version, list)
            and len(version) == 2
            and all(type(v) is int for v in version)
        ):
            raise RouteException("Invalid ZIP metadata version.")
        item["version"] = (version[0], version[1])
    unchanged = item.get("unchanged_since_base")
    if unchanged is not None and not isinstance(unchanged, bool):
        raise RouteException("Invalid ZIP metadata unchanged_since_base.")
    exported_at = item.get("exported_at")
    if exported_at is None:
        return
    try:
        if not isinstance(exported_at, str):
            raise ValueError
        value = datetime.fromisoformat(exported_at)
    except ValueError as e:
        raise RouteException("Invalid ZIP metadata exported_at.") from e
    item["exported_at"] = (
        value.replace(tzinfo=timezone.utc) if value.tzinfo is None else value
    )


def get_zip_base(doc: DocInfo, meta: dict[str, Any]) -> VersionBlocks | None:
    """Return the Base blocks of a document as they were when the ZIP was exported.

    Base is used only when the metadata identifies this same document on this
    same TIM instance. Otherwise, the ZIP has no known common ancestor.

    :param doc: Existing target document.
    :param meta: Metadata item of the document from the ZIP.
    :return: The Base blocks, or None when no usable Base exists.
    """
    exported = _exported_from_here(meta)
    if exported is None or exported.doc_id != doc.id:
        return None
    return exported.base()


@dataclass(frozen=True)
class ExportedVersion:
    """The version of a document of this TIM that a ZIP was exported from."""

    doc_id: int
    version: Version

    def base(self) -> VersionBlocks:
        """Return the blocks of the exported version, NO_BLOCKS if unknown."""
        return read_version(self.doc_id, self.version)

    def unchanged_since(self) -> bool:
        """Return whether the document has not changed since the export."""
        doc = Document(self.doc_id)
        return doc.exists() and doc.get_version() == self.version


def _exported_from_here(meta: dict[str, Any]) -> ExportedVersion | None:
    """Return the exported document version if metadata names this TIM.

    :param meta: Metadata item of a document from the ZIP.
    :return: The exported version, or None.
    """
    doc_id, version = meta.get("doc_id"), meta.get("version")
    # parse_zip_base_info has made the version a pair of integers.
    if (
        not isinstance(doc_id, int)
        or not isinstance(version, tuple)
        or meta.get("origin") != get_tim_origin()
    ):
        return None
    return ExportedVersion(doc_id, (version[0], version[1]))


def deleted_here_unchanged_in_zip(meta: dict[str, Any], content: str) -> bool:
    """Return whether a ZIP document is the unchanged export of a deleted document.

    The caller has checked that no document is at the path. If the metadata
    names a document of this TIM, and the ZIP content is the same as the
    version that was exported, the document was deleted or moved here after
    the export. The ZIP side did not change it.

    :param meta: Metadata item of the document from the ZIP.
    :param content: Document text in the ZIP.
    :return: True if the document should not be created again.
    """
    exported = _exported_from_here(meta)
    if exported is None:
        return False
    base = exported.base()
    if base.missing:
        # It is not known what the ZIP should be compared with.
        return False
    incoming = DocumentParser(content).get_blocks()
    return base.found and same_blocks(base.blocks, incoming)


def kept_with_files(path: str, doc: DocInfo) -> dict[str, str]:
    """Return the skip of a document that a sync keeps for its files.

    The kind "kept" tells that the document was kept on purpose, not that
    it failed: the next sync does not merge it again, which would create it
    again on the other side.

    :param path: Path of the document relative to the import folder.
    :param doc: The document.
    :return: The skipped item.
    """
    return {
        "path": path,
        "kind": "kept",
        "reason": _(
            "Deleted on the other side, but it has files that no other "
            "document has; not deleted. Delete it in TIM if that is meant."
        ),
        "url": doc.url_relative,
    }


def _same_in_zip(
    meta: dict[str, Any],
    content: str | None,
    exists: bool,
    base_time: datetime | None,
    sync_deletions: bool,
) -> bool:
    """Tell whether the ZIP has a document as it was in the Base.

    :param meta: Metadata item of the document from the ZIP.
    :param content: Document text in the ZIP.
    :param exists: Whether the document is here.
    :param base_time: See ImportOptions.
    :param sync_deletions: See ImportOptions.
    :return: True if the ZIP side has not changed the document since the Base.
        If the document is not here, this is told only in a sync, where it
        means that the document was deleted here.
    """
    unchanged = meta.get("unchanged_since_base") is True
    if exists:
        return unchanged
    return (base_time is not None and unchanged) or (
        sync_deletions
        and content is not None
        and deleted_here_unchanged_in_zip(meta, content)
    )


def _has_path_outside(doc: DocInfo, prefix: str) -> bool:
    """Tell whether a document has a path that is not under a folder.

    :param doc: The document.
    :param prefix: Path of the folder with "/" at the end.
    :return: True if one of its paths does not start with the prefix.
    """
    return isinstance(doc, DocEntry) and any(
        not alias.path.startswith(prefix) for alias in doc.aliases
    )


def not_deleted(path: str, reason: str, doc: DocInfo | None = None) -> dict[str, str]:
    """Return the skip of an item that was not deleted.

    :param path: Path of the item relative to the import folder.
    :param reason: Why it was not deleted.
    :param doc: The item, if it is a document.
    :return: Entry for skipped.
    """
    url = {} if doc is None else {"url": doc.url_relative}
    return {"path": path, "reason": reason, "kind": NOT_DELETED, **url}


def _delete_or_keep(
    action: Action,
    path: str,
    doc: DocInfo,
    user: User,
    skipped: list[dict[str, str]],
    changed_reason: str = "",
    only_path: bool = False,
    keep_files: bool = True,
    dry_run: bool = False,
) -> bool:
    """Do what was decided for a document that is not in the ZIP.

    :param action: The decision: TRASH, KEEP_AND_REPORT or KEEP.
    :param path: Path of the document relative to the import folder.
    :param doc: The document.
    :param user: Importing user, who must own a document that is deleted.
    :param skipped: List to which a reported document is added.
    :param changed_reason: What is told with KEEP_AND_REPORT.
    :param only_path: Delete only this path, as the document has a path
        outside the import folder; moving it to the trash would remove that too.
    :param keep_files: Keep a document with files that no other document has,
        see kept_with_files.
    :param dry_run: Only tell what would be deleted.
    :return: True if the document was deleted, or would be.
    """
    # manage imports this module, so import its helpers only when needed.
    from timApp.item.manage import delete_document_to_trash

    if action not in (Action.TRASH, Action.KEEP_AND_REPORT):
        return False
    if action is Action.KEEP_AND_REPORT:
        skipped.append(not_deleted(path, changed_reason, doc))
        return False
    if not user.has_ownership(doc):
        skipped.append(not_deleted(path, _("Missing owner access; not deleted."), doc))
        return False
    if keep_files and has_own_uploads(doc.id):
        skipped.append(kept_with_files(path, doc))
        return False
    if dry_run:
        return True
    if only_path:
        db.session.delete(doc)
    else:
        delete_document_to_trash(doc)
    db.session.commit()
    return True


def delete_documents_deleted_in_zip(
    root: Folder,
    metadata: dict[str, dict[str, Any]],
    in_zip: set[str],
    user: User,
    skipped: list[dict[str, str]],
    exclude_re: re.Pattern[str] | None = None,
    dry_run: bool = False,
) -> list[str]:
    """Move documents that the ZIP side deleted after exporting them to the trash.

    The ZIP metadata lists the documents of the last export. A document that
    is listed but has no file in the ZIP was deleted on the ZIP side. It is
    moved to the trash only if it is the exported document of this TIM, has
    not changed here since the export and the user owns it; otherwise it is
    kept and reported in skipped. A document that the exclusion pattern
    matches was left out of the ZIP on purpose, as by .timignore, and is
    kept. A document that has paths outside root loses only this path. A
    document with files that no other document has is kept, see
    kept_with_files. A document that the ZIP has at another of its paths is
    kept, as an older metadata may list each path of it.

    :param root: Import destination folder.
    :param metadata: ZIP metadata by relative path.
    :param in_zip: Relative paths of the documents in the ZIP.
    :param user: Importing user.
    :param skipped: List to which kept documents are added.
    :param exclude_re: The exclusion pattern of the ZIP, if any.
    :param dry_run: Only tell what would be deleted.
    :return: Relative paths of the deleted documents.
    """
    deleted: list[str] = []
    for path, meta in sorted(metadata.items()):
        if meta.get("type") != "document" or path in in_zip:
            continue
        # Translations are deleted in TIM, not by leaving them out of a ZIP.
        if translation_parts(path) is not None:
            continue
        full_path = join_location(root.path, path)
        if exclude_re is not None and exclude_re.search(full_path):
            continue
        doc = DocEntry.find_by_path(full_path)
        if doc is None:
            continue
        if isinstance(doc, DocEntry) and any(
            alias.path.startswith(root.path + "/")
            and alias.path[len(root.path) + 1 :] in in_zip
            for alias in doc.aliases
            if alias.path != full_path
        ):
            # The ZIP has the document at another of its paths, as one
            # written once for all its paths.
            continue
        exported = _exported_from_here(meta)
        if exported is None or exported.doc_id != doc.id:
            # No Base: kept, but told, because the ZIP side knows the path.
            reason = _(
                "Missing from the ZIP, but the ZIP was not exported from this "
                "document; not deleted."
            )
            skipped.append(not_deleted(path, reason, doc))
            continue
        action = decide(True, side_state(True, True, exported.unchanged_since()), 0)
        if _delete_or_keep(
            action,
            path,
            doc,
            user,
            skipped,
            _("Deleted in the ZIP but changed here after the export; not deleted."),
            _has_path_outside(doc, root.path + "/"),
            dry_run=dry_run,
        ):
            deleted.append(path)
    return deleted


def zip_modified(info: zipfile.ZipInfo) -> datetime:
    """Read a ZIP entry's modification time.

    :param info: ZIP entry metadata.
    :return: UTC timestamp, using Helsinki time when no extended timestamp exists.
    :raises RouteException: If the timestamp or extra field is invalid.
    """
    data = info.extra
    while data:
        if len(data) < 4:
            raise RouteException(f"Invalid ZIP extra field: {info.filename}")
        tag, size = struct.unpack_from("<HH", data)
        if len(data) < 4 + size:
            raise RouteException(f"Invalid ZIP extra field: {info.filename}")
        field = data[4 : 4 + size]
        if tag == 0x5455 and field and field[0] & 1:
            if len(field) < 5:
                raise RouteException(f"Invalid ZIP timestamp: {info.filename}")
            return datetime.fromtimestamp(
                struct.unpack_from("<I", field, 1)[0], timezone.utc
            )
        data = data[4 + size :]
    try:
        return local_timezone.localize(datetime(*info.date_time)).astimezone(
            timezone.utc
        )
    except ValueError as e:
        raise RouteException(f"Invalid ZIP timestamp: {info.filename}") from e


def _valid_item_path(path: str, directory: bool) -> bool:
    """Tell whether a path of a ZIP may be a path in TIM.

    :param path: Path relative to the folder of the ZIP.
    :param directory: Whether it is of a folder.
    :return: True if the path is valid.
    """
    parts = path.split("/")
    # A translation, such as kissat[en-GB], is checked by its document.
    tr_parts = None if directory else translation_parts(path)
    return not (
        not path
        or "\\" in path
        or any(not part or part in (".", "..") for part in parts)
        or has_special_chars(tr_parts[0] if tr_parts else path)
        or any("." in part for part in parts[:-1])
        or (directory and "." in parts[-1])
        or (not directory and (parts[-1].startswith(".") or parts[-1].endswith(".")))
    )


def _suggested_name(name: str, directory: bool) -> str:
    """Make a name that TIM accepts, like the one it suggests for a title.

    :param name: Name of a file or a folder.
    :param directory: Whether it is of a folder; its name cannot have dots.
    :return: Such as kissa-istuu.txt for "Kissa istuu.txt", or an empty text
        if nothing is left of the name.
    """
    # A translation, such as kissa istuu[en], keeps its language. The name of
    # its document is changed only if it is not valid.
    match = TRANSLATION_PATH.fullmatch(name)
    if match is not None and not directory:
        document = match["doc"] + (match["md"] or "")
        if not _valid_item_path(document, False):
            document = _suggested_name(document, False)
        return translation_zip_path(document, match["lang"]) if document else ""
    base = name
    # The function slugify would change also the underscores, which are valid.
    base = "_".join(slugify(part) for part in base.split("_"))
    if directory:
        base = base.replace(".", "-")
    base = base.strip(".")
    return base if base.strip("-_") else ""


def _bad_name_skip(path: str, directory: bool) -> dict[str, str]:
    """Tell why a file or a folder is skipped because of its name.

    :param path: Path in the ZIP for which _valid_item_path is False.
    :param directory: Whether it is of a folder.
    :return: The skip: the topmost folder with a bad name, or the path.
    """
    parts = path.split("/")
    for i, part in enumerate(parts):
        is_folder = directory or i < len(parts) - 1
        if not _valid_item_path(part, is_folder):
            break
    else:
        raise ValueError(f"The names of the path are valid: {path}")
    suggested = _suggested_name(part, is_folder)
    if is_folder:
        reason = _(
            "The name of a folder in TIM can have only letters a-z, numbers and "
            "the characters - and _. The folder and its contents were skipped."
        )
    else:
        reason = _(
            "A name in TIM can have only letters a-z, numbers and the characters "
            "- _ and . and cannot begin or end with a dot."
        )
    if suggested:
        reason += " " + _("Rename it, for example to %(name)s", name=suggested)
    return {
        "path": "/".join(parts[: i + 1]) + ("/" if is_folder else ""),
        "reason": reason,
    }


def _bad_place_skip(path: str) -> dict[str, str] | None:
    """Tell why a file in local.files is skipped because of its place or name.

    :param path: Path of the file in the ZIP.
    :return: The skip, or None if the file is in the folder of a document and
        the names are valid. Whether there is such a document is not checked.
    """
    owner = owner_path(path)
    if owner is None:
        return {
            "path": path,
            "reason": _(
                "A file in local.files must be right in the folder of a document, "
                "as local.files/document/image.png."
            ),
        }
    folder, name = owner.rpartition("/")[0], path.rsplit("/", 1)[-1]
    if folder and not _valid_item_path(folder, True):
        return _bad_name_skip(folder, True)
    if not _valid_item_path(owner, False):
        return {
            "path": path,
            "reason": _("There is no document %(document)s.") % {"document": owner},
        }
    if not _valid_item_path(name, False):
        return {**_bad_name_skip(name, False), "path": path}
    return None


def _valid_file_path(path: str) -> bool:
    """Tell whether a path of a ZIP may be that of a file of a document.

    :param path: Path relative to the folder of the ZIP.
    :return: True if the path is valid.
    """
    if in_local_files(path):
        return safe_relative_path(path) and _bad_place_skip(path) is None
    return _valid_item_path(path, False)


def listed_aliases(meta: dict[str, Any]) -> list[tuple[str, bool]]:
    """Return the other paths of a document that its ZIP metadata lists.

    :param meta: Metadata item of the document.
    :return: The valid paths relative to the folder of the ZIP, with
        whether each is public.
    """
    value = meta.get("aliases")
    return [
        (item["path"], item.get("public") is not False)
        for item in (value if isinstance(value, list) else [])
        if isinstance(item, dict)
        and isinstance(item.get("path"), str)
        and translation_parts(item["path"]) is None
        and _valid_item_path(item["path"], False)
    ]


def add_listed_aliases(
    root: Folder,
    docs: list[ZipEntry],
    metadata: dict[str, dict[str, Any]],
    imported: list[str],
    user: User,
    skipped: list[dict[str, str]],
) -> list[str]:
    """Give the imported documents the other paths that the ZIP lists.

    The ZIP side writes a document of several paths in its folder once and
    lists its other paths. A path that is free here becomes a path of the
    document, as an alias made on the manage page. A path where another
    document is here is not touched, and it is reported in skipped.

    :param root: Import destination folder.
    :param docs: Document entries of the ZIP.
    :param metadata: ZIP metadata by relative path.
    :param imported: Paths of the documents imported, also unchanged ones.
    :param user: Importing user.
    :param skipped: List to which the paths not added are added.
    :return: The paths added, relative to root.
    """
    added: list[str] = []
    done = set(imported)
    for entry in docs:
        others = listed_aliases(metadata.get(entry.path, {}))
        if not others or entry.path not in done:
            continue
        doc = DocEntry.find_by_path(
            join_location(root.path, entry.path), try_translation=False
        )
        if not isinstance(doc, DocEntry):
            continue
        for path, public in others:
            target = join_location(root.path, path)
            existing = DocEntry.find_by_path(target, try_translation=False)
            if existing is not None:
                if existing.id != doc.id:
                    skipped.append(
                        {
                            "path": path,
                            "reason": _(
                                "On the other side this is another path of "
                                "%(document)s, but here another document is at "
                                "it; not changed."
                            )
                            % {"document": entry.path},
                            "url": existing.url_relative,
                        }
                    )
                continue
            parent = Folder.find_by_path(target.rsplit("/", 1)[0])
            if (
                parent is None
                or not user.can_write_to_folder(parent)
                or not user.has_manage_access(doc)
                or Folder.find_by_path(target) is not None
            ):
                skipped.append(
                    {
                        "path": path,
                        "reason": _(
                            "Could not add this path to %(document)s: the folder "
                            "is missing, a folder is at the path, or edit or "
                            "manage access is missing."
                        )
                        % {"document": entry.path},
                    }
                )
                continue
            doc.add_alias(target, public)
            db.session.commit()
            added.append(path)
    return added


@dataclass
class ZipContents:
    """What a ZIP has."""

    entries: list[ZipEntry] = field(default_factory=list)
    """The documents, folders and files."""

    metadata: dict[str, dict[str, Any]] = field(default_factory=dict)
    """The metadata items by relative path."""

    source: dict[str, Any] = field(default_factory=dict)
    """The url, folder and user of the export, if the ZIP has them, and what else
    the metadata tells of the export, such as exclude and left_out_files."""

    files_manifest: dict[str, FileInfo] = field(default_factory=dict)
    """The files manifest, if the ZIP has one."""

    bad_names: dict[str, dict[str, str]] = field(default_factory=dict)
    """The skip by path of the files and folders whose name TIM does not accept,
    such as one with a space. They are not in the entries."""


def _files_in(
    value: Any,
    is_valid: Callable[[dict[str, Any]], bool] = lambda item: True,
    limit: int | None = MAX_ENTRIES,
) -> list[dict[str, Any]]:
    """Return the valid entries of a list of files in the ZIP metadata.

    :param value: The list.
    :param is_valid: What is required of an entry besides a path.
    :param limit: How many entries are read; None for all.
    :return: Entries with a str path.
    """
    return [
        item
        for item in (value[:limit] if isinstance(value, list) else [])
        if isinstance(item, dict)
        and isinstance(item.get("path"), str)
        and is_valid(item)
    ]


def _read_source(value: dict[str, Any]) -> dict[str, Any]:
    """Read from the ZIP metadata what it tells of the whole export.

    :param value: The metadata.
    :return: See ZipContents.source.
    """
    source: dict[str, Any] = {}
    if isinstance(value.get("source"), dict):
        source.update(value["source"])
    if isinstance(value.get("exclude"), str):
        source["exclude"] = value["exclude"]
    again = value.get("merge_again")
    if isinstance(again, list):
        source["merge_again"] = [p for p in again if isinstance(p, str)]
    source["incomplete"] = value.get("incomplete") is True
    # Left out for their size.
    source["left_out_files"] = _files_in(
        value.get("left_out_files"),
        lambda item: type(item.get("size")) is int
        and item.get("limit") in ("file", "total"),
    )
    # Not found on the disk of the source TIM, or not shown to everyone there.
    for key in ("unavailable_files", "not_shown_files"):
        source[key] = _files_in(value.get(key))
    # The files with their ids and documents; read by kept_files.
    source["attachments"] = _files_in(value.get("attachments"), limit=None)
    return source


def _read_items(items: list[Any]) -> dict[str, dict[str, Any]]:
    """Validate the metadata items of a ZIP.

    :param items: The items.
    :return: The items by relative path.
    :raises RouteException: If an item is invalid.
    """
    metadata: dict[str, dict[str, Any]] = {}
    for item in items:
        if not isinstance(item, dict) or not isinstance(item.get("path"), str):
            raise RouteException("Invalid ZIP metadata item.")
        path = item["path"]
        if path in metadata or item.get("type") not in ("document", "folder"):
            raise RouteException("Duplicate or invalid ZIP metadata item.")
        if "title" in item and not isinstance(item["title"], str):
            raise RouteException("Invalid ZIP metadata title.")
        parse_zip_base_info(item)
        rights = item.get("rights")
        if rights is not None:
            if not isinstance(rights, list) or any(
                not isinstance(r, dict)
                or not isinstance(r.get("group"), str)
                or not isinstance(r.get("type"), str)
                for r in rights
            ):
                raise RouteException("Invalid ZIP metadata rights.")
            item["rights"] = [parse_zip_right(r) for r in rights]
            keys = [(r["group"], r["type"]) for r in item["rights"]]
            if len(keys) != len(set(keys)):
                raise RouteException("Duplicate ZIP metadata right.")
        metadata[path] = item
    return metadata


def read_zip(file: IO[bytes]) -> ZipContents:
    """Validate and read an archive without extracting filesystem paths.

    :param file: Seekable binary ZIP stream.
    :return: What the archive has.
    :raises RouteException: If the archive or its contents are invalid.
    """
    try:
        archive = zipfile.ZipFile(file)
    except zipfile.BadZipFile as e:
        raise RouteException("Invalid ZIP file.") from e
    contents = ZipContents()
    with archive:
        infos = archive.infolist()
        if (
            len(infos) > MAX_ENTRIES
            or sum(i.file_size for i in infos) > MAX_UNCOMPRESSED_SIZE
        ):
            raise RouteException("ZIP archive exceeds the import size or entry limit.")
        paths: set[str] = set()
        files: list[tuple[str, zipfile.ZipInfo, bytes | None]] = []
        # The metadata tells which files with a dot in the name are documents.
        infos.sort(key=lambda i: i.filename != ZIP_METADATA_NAME)
        for info in infos:
            name = info.filename
            if info.flag_bits & 1:
                raise RouteException("Encrypted ZIP entries are not supported.")
            if stat.S_ISLNK(info.external_attr >> 16):
                raise RouteException(f"ZIP symbolic links are not supported: {name}")
            if name == ZIP_SYNC_SCRIPT_NAME and not info.is_dir():
                continue
            if name == FILES_MANIFEST_NAME and not info.is_dir():
                try:
                    manifest = read_files_manifest(json.loads(archive.read(info)))
                except (UnicodeDecodeError, ValueError) as e:
                    raise RouteException(f"Invalid files manifest: {e}") from e
                contents.files_manifest.update(manifest)
                continue
            if name == ZIP_METADATA_NAME:
                if name in paths or info.is_dir():
                    raise RouteException("Duplicate or invalid ZIP metadata file.")
                paths.add(name)
                try:
                    value = json.loads(archive.read(info))
                except (UnicodeDecodeError, json.JSONDecodeError) as e:
                    raise RouteException("Invalid ZIP metadata JSON.") from e
                if (
                    not isinstance(value, dict)
                    or value.get("version") != 1
                    or not isinstance(value.get("items"), list)
                ):
                    raise RouteException("Unsupported or invalid ZIP metadata.")
                contents.source = _read_source(value)
                contents.metadata = _read_items(value["items"])
                continue
            path = name[:-1] if info.is_dir() else name
            if in_local_files(path) and safe_relative_path(path):
                # Its folders are not folders of TIM.
                if info.is_dir():
                    continue
                skip = _bad_place_skip(path)
                if skip is not None:
                    contents.bad_names[path] = skip
                    continue
            elif not _valid_item_path(path, info.is_dir()):
                # A path like ../a is an error in the ZIP or an attack.
                if not safe_relative_path(path):
                    raise RouteException(f"Invalid TIM path in ZIP: {name}")
                contents.bad_names[path] = _bad_name_skip(path, info.is_dir())
                continue
            if path in paths:
                raise RouteException(f"Duplicate ZIP path: {path}")
            paths.add(path)
            files.append((path, info, None if info.is_dir() else archive.read(info)))
    # An attachment stays one also when the documents that refer to it
    # are not in the ZIP.
    known = {item["path"] for item in contents.source.get("attachments", [])}
    # Whether a file is a document may depend on what the others refer to.
    referred = referred_file_names(
        text for _, _, data in files if (text := decoded(data)) is not None
    )
    metadata = contents.metadata
    for path, info, data in files:
        entry = ZipEntry(path, data is None, zip_modified(info))
        if data is None:
            pass
        elif is_attachment(path, data, metadata, referred, known):
            entry.data = data
        elif is_plain_file(path, data, metadata):
            entry.plain = data
        else:
            entry.content = decoded(data)
            if entry.content is None:
                raise RouteException(f"ZIP document is not UTF-8: {info.filename}")
        contents.entries.append(entry)
    for entry in contents.entries:
        meta = metadata.get(entry.path)
        if meta and meta["type"] != ("folder" if entry.directory else "document"):
            raise RouteException(f"ZIP metadata type does not match: {entry.path}")
    return contents


def preserve_missing_paragraphs(
    incoming: list[dict[str, Any]],
    existing: list[DocParagraph],
    delete_missing: bool,
    sides: MergeSides = MergeSides(),
) -> tuple[str, bool]:
    """Keep missing paragraphs and mark them unless deletion is requested.

    :param incoming: Parsed ZIP paragraphs with IDs.
    :param existing: Current document paragraphs in document order.
    :param delete_missing: Whether missing non-settings paragraphs may be deleted.
    :param sides: Names of the sides, for marker texts.
    :return: Merged editor text and whether missing paragraphs were marked.
    """
    incoming_ids = {p["id"] for p in incoming}
    old_ids = {p.get_id() for p in existing}
    common_ids = incoming_ids & old_ids
    missing_ids = old_ids - incoming_ids
    marked_ids = {
        p.get_attr(MISSING_PAR_ATTR)
        for p in existing
        if p.get_attr(MISSING_PAR_ATTR) in missing_ids
    }
    before: dict[str, list[dict[str, Any]]] = {}
    tail: list[dict[str, Any]] = []
    settings: list[dict[str, Any]] = []
    pending: list[dict[str, Any]] = []
    marked = False
    for par in existing:
        par_id = par.get_id()
        if par_id in common_ids:
            if pending:
                before.setdefault(par_id, []).extend(pending)
                pending = []
            continue
        marker_for = par.get_attr(MISSING_PAR_ATTR)
        if marker_for:
            if not (delete_missing and marker_for in missing_ids):
                pending.append(par.dict())
            continue
        if par.is_setting():
            settings.append(par.dict())
            continue
        if delete_missing:
            continue
        if par.get_attr(CONFLICT_ATTR):
            # A note of an earlier merge is only here.
            pending.append(par.dict())
            continue
        if par_id not in marked_ids:
            pending.append(
                {
                    "id": random_id(),
                    "attrs": {MISSING_PAR_ATTR: par_id, "classes": [MERGE_NOTE_CLASS]},
                    "md": missing_block_message(par.dict(), par_id, sides),
                }
            )
        pending.append(par.dict())
        marked = True
    tail.extend(pending)
    merged = settings
    for new_par in incoming:
        merged.extend(before.get(new_par["id"], []))
        merged.append(new_par)
    merged.extend(tail)
    return DocumentWriter(merged).get_text(), marked  # type: ignore[no-untyped-call]


def pair_unchanged_paragraphs(
    incoming: list[dict[str, Any]],
    without_id: list[int],
    existing: list[DocParagraph],
) -> int:
    """Give paragraphs of a ZIP without ids the ids of equal paragraphs here.

    A ZIP made by hand, or a text pasted into one, has paragraphs without
    ids. Such a paragraph with the same text and attributes as a paragraph of
    the document that the ZIP does not have is the same paragraph: it gets
    its id, so that it is not added again and the old one is not marked
    missing. The pairs are found in order, so equal paragraphs pair one to
    one. A paragraph with any change gets a new id, as before.

    :param incoming: Parsed ZIP paragraphs; ids are set in place.
    :param without_id: Indexes of the paragraphs that had no id in the ZIP.
    :param existing: Current paragraphs in document order.
    :return: How many paragraphs got an id.
    """
    if not without_id:
        return 0
    idless = set(without_id)
    given = {p.get("id") for i, p in enumerate(incoming) if i not in idless}
    free = [p for p in existing if p.get_id() not in given]
    paired = 0
    start = 0
    for i in without_id:
        par = incoming[i]
        md = str(par.get("md") or "").rstrip()
        attrs = par.get("attrs") or {}
        for j in range(start, len(free)):
            old = free[j]
            if old.get_markdown().rstrip() == md and (old.get_attrs() or {}) == attrs:
                par["id"] = old.get_id()
                paired += 1
                start = j + 1
                break
    return paired


def add_new_paragraphs(
    incoming: list[dict[str, Any]],
    existing: list[DocParagraph],
    sides: MergeSides = MergeSides(),
) -> tuple[str, bool]:
    """Insert ZIP-only paragraphs without moving existing paragraphs.

    :param incoming: Parsed ZIP paragraphs with stable IDs; those that are here
        too have the content that they get here (see settle_blocks).
    :param existing: Current paragraphs in document order.
    :param sides: Names of the sides, for marker texts.
    :return: Editor text and whether missing paragraphs were marked.
    """
    existing_ids = {p.get_id() for p in existing}
    incoming_by_id = {p["id"]: p for p in incoming}
    marked_ids = {p.get_attr(MISSING_PAR_ATTR) for p in existing}
    before: dict[str, list[dict[str, Any]]] = {}
    pending: list[dict[str, Any]] = []
    for par in incoming:
        if par["id"] in existing_ids:
            before.setdefault(par["id"], []).extend(pending)
            pending = []
        elif not par.get("attrs", {}).get("settings"):
            pending.append(par)
    merged: list[dict[str, Any]] = []
    marked = False
    for old_par in existing:
        par_id = old_par.get_id()
        merged.extend(before.get(par_id, []))
        if (
            par_id not in incoming_by_id
            and not old_par.is_setting()
            and not old_par.get_attr(MISSING_PAR_ATTR)
            and not old_par.get_attr(CONFLICT_ATTR)
        ):
            marked = True
            if par_id not in marked_ids:
                merged.append(
                    {
                        "id": random_id(),
                        "attrs": {
                            MISSING_PAR_ATTR: par_id,
                            "classes": [MERGE_NOTE_CLASS],
                        },
                        "md": missing_block_message(old_par.dict(), par_id, sides),
                    }
                )
        merged.append(incoming_by_id.get(par_id) or old_par.dict())
    merged.extend(pending)
    return DocumentWriter(merged).get_text(), marked  # type: ignore[no-untyped-call]


def restore_zip_rights(
    item: Item, path: str, metadata: dict[str, dict[str, Any]], user: User
) -> list[dict[str, str]]:
    """Restore available group rights on a newly created item.

    :param item: Newly created item whose importer remains an owner.
    :param path: Relative archive path.
    :param metadata: Metadata indexed by path.
    :param user: Importing user.
    :return: Rights that could not be restored and their reasons. The groups
        that this TIM does not have are told once for the item, as a list.
    """
    issues = []
    missing: list[str] = []
    rights = metadata.get(path, {}).get("rights")
    if rights is None:
        if path in metadata:
            issues.append(
                {"path": path, "reason": _("ZIP has no rights for this item.")}
            )
        return issues
    for right in rights:
        group_name = right["group"]
        group = UserGroup.get_by_name(group_name)
        if group is None:
            if group_name not in missing:
                missing.append(group_name)
            continue
        access_type = right["type"]
        if access_type == AccessType.owner:
            allowed = user.has_ownership(item)
        else:
            allowed = user.has_manage_access(item)
        if not allowed:
            issues.append(
                {
                    "path": path,
                    "reason": _("Cannot grant %(access)s to %(group)s.")
                    % {"access": access_type.name, "group": group_name},
                }
            )
            continue
        key = (group.id, access_type.value)
        if key in item.block.accesses:
            continue
        access = BlockAccess(
            block=item.block,
            usergroup=group,
            type=access_type.value,
            accessible_from=right["accessible_from"],
            accessible_to=right["accessible_to"],
            duration=right["duration"],
            duration_from=right["duration_from"],
            duration_to=right["duration_to"],
            require_confirm=right["require_confirm"],
        )
        item.block.accesses[key] = access
    if missing:
        issues.insert(
            0,
            {
                "path": path,
                "reason": _("Groups not found: %(groups)s")
                % {"groups": ", ".join(missing)},
            },
        )
    return issues


def import_zip(folder_id: int, offers_copy: bool = True) -> Response:
    """Import permitted entries from the uploaded ZIP.

    :param folder_id: Destination folder ID.
    :param offers_copy: Whether the request came from the ZIP upload form,
        which has the option Import as a copy; a push from another machine
        has not.
    :return: JSON response with import results and source owners.
    :raises RouteException: If the uploaded archive is missing or invalid.
    :raises AccessDenied: If the user lacks required access to the destination.
    """
    root = get_folder_or_abort(folder_id)
    verify_view_access(root)
    file = request.files.get("file")
    if not file or not file.filename:
        raise RouteException("ZIP file missing.")
    source_name = request.form.get("source_name") or None
    if source_name is not None and len(source_name) > MAX_SOURCE_NAME_LENGTH:
        raise RouteException("Invalid source_name option.")

    def flag(name: str) -> bool:
        """Read an option of the form.

        :param name: Name of the option.
        :return: Whether it is on.
        :raises RouteException: If the value is invalid.
        """
        value = request.form.get(name, "false")
        if value not in ("true", "false"):
            raise RouteException(f"Invalid {name} option.")
        return value == "true"

    options = ImportOptions(
        delete_missing=flag("delete_missing"),
        force=flag("force"),
        base_time=parse_base_time(request.form.get("base_time")),
        source_name=source_name,
        sync_deletions=flag("sync_deletions"),
        allow_deletions=flag("allow_deletions"),
        as_copy=flag("copy"),
        offers_copy=offers_copy,
        adopt=flag("adopt"),
    )
    result = import_zip_result(folder_id, file.stream, options)
    return json_response(result)


def parse_base_time(value: str | None) -> datetime | None:
    """Parse the optional base_time field of a ZIP import request.

    :param value: ISO 8601 time, or None or empty if the field was not given.
    :return: Timezone-aware time, or None.
    :raises RouteException: If the value is not a valid time.
    """
    if not value:
        return None
    try:
        parsed = datetime.fromisoformat(value)
    except ValueError as e:
        raise RouteException("Invalid base_time option.") from e
    return parsed.replace(tzinfo=timezone.utc) if parsed.tzinfo is None else parsed


def _count_different(
    par_ids: frozenset[str],
    incoming_blocks: list[dict[str, Any]],
    existing_pars: list[DocParagraph],
) -> int:
    """Count the blocks that are not the same in the ZIP and here.

    :param par_ids: Ids of the blocks to compare.
    :param incoming_blocks: Blocks of the ZIP.
    :param existing_pars: Current paragraphs of the document.
    :return: How many of them differ or are on one side only.
    """
    if not par_ids:
        return 0
    incoming = {b["id"]: b for b in incoming_blocks if b.get("id") in par_ids}
    here = {p.get_id(): p.dict() for p in existing_pars if p.get_id() in par_ids}
    return sum(
        par_id not in incoming
        or par_id not in here
        or not same_contents([incoming[par_id]], [here[par_id]])
        for par_id in incoming.keys() | here.keys()
    )


def _merge_incoming_paragraphs(
    incoming_blocks: list[dict[str, Any]],
    existing_pars: list[DocParagraph],
    base_blocks: list[dict[str, Any]] | None = None,
    sides: MergeSides = MergeSides(),
) -> tuple[str, bool, dict[str, int]]:
    """Merge incoming ZIP blocks with existing document paragraphs.

    Runs 3-way block merging and serializes the result for the document writer.

    :param incoming_blocks: Parsed block dictionaries from the incoming ZIP.
    :param existing_pars: Current document paragraphs in document order.
    :param base_blocks: Blocks of the version the ZIP was exported from.
    :param sides: Names of the sides, for marker texts.
    :return: Tuple of serialized editor text, whether warnings/conflicts
        occurred, and counts of the changes (see summarize_merge).
    """
    tim_blocks = [par.dict() for par in existing_pars]
    if base_blocks is None:
        base_blocks = []

    final_blocks, warning_blocks, merge_result = build_merged_blocks(
        base_blocks=base_blocks,
        tim_blocks=tim_blocks,
        incoming_blocks=incoming_blocks,
        sides=sides,
    )

    # Order warning blocks are already placed inside final_blocks.
    content = DocumentWriter(final_blocks).get_text()  # type: ignore[no-untyped-call]
    has_issues = bool(
        warning_blocks or merge_result.content_conflicts or merge_result.order_conflicts
    )
    return content, has_issues, summarize_merge(merge_result)


def _source_file_link(
    item: dict[str, Any], zip_source: dict[str, Any]
) -> dict[str, str]:
    """Make a link to a file that the source TIM left out, to see it there.

    :param item: The entry of the file, with its path and maybe its id.
    :param zip_source: The source of the ZIP, with its url.
    :return: The link as source_url, or nothing without the id or the url.
    """
    url, file_id = zip_source.get("url"), item.get("id")
    if not isinstance(url, str) or not url or type(file_id) is not int:
        return {}
    # The export adds the id if another item has the path.
    name = item["path"].rsplit("/", 1)[-1].removeprefix(f"{file_id}_")
    return {"source_url": f"{url.rstrip('/')}/files/{file_id}/{quote(name)}"}


def _left_out_file_notes(
    left_out: list[dict[str, Any]], zip_source: dict[str, Any]
) -> list[dict[str, Any]]:
    """Tell which files the source TIM left out of the ZIP for their size.

    :param left_out: The left_out_files of the source.
    :param zip_source: The source of the ZIP, for links to the files there.
    :return: Skipped entries for the import result, with the size in bytes.
        The reason is the same for all, so that they can be listed under it.
    """
    notes = []
    for item in left_out:
        if item["limit"] == "file":
            reason = _(
                "Left out by the source TIM: the file is larger than its limit "
                "for one file."
            )
        else:
            reason = _(
                "Left out by the source TIM: the files of the transfer "
                "together exceed its limit."
            )
        notes.append(
            {
                "path": item["path"],
                "reason": reason,
                "size": item["size"],
                **_source_file_link(item, zip_source),
            }
        )
    return notes


def _modified_utc(doc: DocInfo) -> datetime:
    """Return when a document was last modified, as an aware UTC time.

    :param doc: The document.
    :return: The modification time of its block, or its creation time.
    """
    modified = doc.block.modified or doc.block.created
    return (
        modified.replace(tzinfo=timezone.utc) if modified.tzinfo is None else modified
    )


def _not_shown_file_reason() -> str:
    """Tell why the source TIM left out a file of a document outside the folder.

    :return: The reason, in the language of the user.
    """
    return _(
        "Left out by the source TIM: the file belongs only to documents "
        "outside the folder, and everyone may not see it. To transfer it, "
        "add it to the document that uses it."
    )


def _unavailable_file_reason() -> str:
    """Tell why the source TIM left out a file that it could not read.

    :return: The reason, in the language of the user.
    """
    return _(
        "Left out by the source TIM: the file is missing from its "
        "disk. Ask its administrator to restore it."
    )


def _file_notes(
    items: list[dict[str, Any]],
    reason: str,
    zip_source: dict[str, Any] | None = None,
) -> list[dict[str, str]]:
    """Tell which files the source TIM left out, by the document that uses them.

    :param items: The unavailable_files or not_shown_files of the source.
    :param reason: Why they were left out.
    :param zip_source: The source of the ZIP, for links to the files there;
        None if they cannot be seen there either.
    :return: Skipped entries for the import result, with the path of the
        document that uses the file, if the source told it, so that the
        files can be listed by document.
    """
    notes = []
    for item in items:
        note = {"path": item["path"], "reason": reason}
        if isinstance(item.get("document"), str) and item["document"]:
            note["document"] = item["document"]
        if zip_source is not None:
            note.update(_source_file_link(item, zip_source))
        notes.append(note)
    return notes


def compile_exclude(exclude: Any) -> re.Pattern[str] | None:
    """Compile the exclusion pattern of a ZIP's metadata.

    :param exclude: The pattern, or None.
    :return: The compiled pattern, or None without one.
    :raises RouteException: If the pattern is invalid.
    """
    if not isinstance(exclude, str) or not exclude:
        return None
    try:
        return compile_user_regex(exclude)
    except re.error as e:
        raise RouteException(f"Invalid exclusion pattern in ZIP metadata: {e}") from e


def folder_visibility(root: Folder, user: User) -> Callable[[str], bool]:
    """Return a function that tells whether an export goes into a folder.

    :param root: The exported folder, which the user can see.
    :param user: The user.
    :return: Function from the TIM path of root or a folder under it to
        whether the user can see it and the folders between it and root.
    """
    visible: dict[str, bool] = {root.path: True}

    def is_visible(folder_path: str) -> bool:
        """Tell whether the user can see a folder and those above it.

        :param folder_path: TIM path of root or a folder under it.
        :return: True if the export goes into the folder.
        """
        if folder_path not in visible:
            folder = Folder.find_by_path(folder_path)
            visible[folder_path] = (
                folder is not None
                and user.has_view_access(folder) is not None
                and is_visible(folder_path.rpartition("/")[0])
            )
        return visible[folder_path]

    return is_visible


def _delete_items_missing_from_zip(
    root: Folder,
    keep: set[str],
    user: User,
    skipped: list[dict[str, str]],
    base_time: datetime | None = None,
    exclude_re: re.Pattern[str] | None = None,
    dry_run: bool = False,
) -> list[str]:
    """Move documents and folders under root that are not in the ZIP to the trash.

    Without base_time (force), everything missing is moved and a folder is
    moved with its contents. With base_time, the ZIP side deleted a document
    only if the document existed then; so only documents unchanged since
    base_time are moved. A document changed since then is kept and reported
    as a conflict, one created since then is a new document of this side and
    is kept silently. Folders are not moved, because they have no versions.
    Items the user does not own are kept and reported in skipped, and so is a
    folder that has something that the user may not copy or see, as the user
    does not know that it would go too. Items in a folder that the user cannot
    see are kept silently: an export does not have them. With
    base_time, a document with files that no other document has is kept too,
    see kept_with_files: the other side may never have had them.

    A document of several paths (aliases) is kept if the ZIP has any of
    them. If it has none, but the document has a path outside root, only
    the paths under root are removed, as the manage page removes an alias;
    moving the document to the trash would remove its other paths too.

    :param root: Import destination folder.
    :param keep: Paths relative to root of all documents and folders in the ZIP.
    :param user: Importing user.
    :param skipped: List to which kept items are added.
    :param base_time: Time when the ZIP side and this folder were last the
        same, or None to make the folder exactly like the ZIP.
    :param exclude_re: Items whose TIM path matches were left out of the
        ZIP on purpose, so they are kept.
    :param dry_run: Only tell what would be deleted.
    :return: Deleted paths relative to root; folders end with "/".
    """
    # manage imports this module, so import its helpers only when needed.
    from timApp.item.manage import delete_folder_to_trash

    prefix = root.path + "/"
    deleted: list[str] = []
    deleted_folders: list[str] = []
    is_visible = folder_visibility(root, user)

    def has_hidden_items(folder: Folder) -> bool:
        """Tell whether a folder has something that the user may not copy or see.

        :param folder: Folder under root.
        :return: True if an export by the user would not have all of it.
        """
        return any(
            not is_visible(f.path)
            for f in Folder.get_all_in_path(folder.path, recurse=True)
        ) or any(
            not user.has_copy_access(d)
            for d in folder.get_all_documents(include_subdirs=True)
        )

    def inside_deleted(item_path: str) -> bool:
        """Tell whether an item was in a folder that was moved to the trash.

        :param item_path: Path of the item relative to root.
        :return: True if a deleted folder contains it.
        """
        return any(item_path.startswith(f + "/") for f in deleted_folders)

    folders = (
        Folder.get_all_in_path(root.path, recurse=True) if base_time is None else []
    )
    for folder in sorted(folders, key=lambda f: f.path):
        rel = folder.path[len(prefix) :]
        if rel in keep or inside_deleted(rel):
            continue
        if exclude_re is not None and exclude_re.search(folder.path):
            continue
        if not is_visible(folder.path):
            continue
        if not user.has_ownership(folder):
            skipped.append(
                not_deleted(rel + "/", _("Missing owner access; not deleted."))
            )
            continue
        if has_hidden_items(folder):
            reason = _("The folder has items that you may not copy; not deleted.")
            skipped.append(not_deleted(rel + "/", reason))
            continue
        if not dry_run:
            try:
                delete_folder_to_trash(folder)
            except (AccessDenied, RouteException) as e:
                db.session.rollback()
                skipped.append(not_deleted(rel + "/", str(e)))
                continue
            db.session.commit()
        deleted_folders.append(rel)
        deleted.append(rel + "/")
    documents = root.get_all_documents(include_subdirs=True)
    # Documents of which the ZIP has a path: their other paths stay.
    kept = {doc.id for doc in documents if doc.path[len(prefix) :] in keep}
    trashed: set[int] = set()
    for doc in documents:
        rel = doc.path[len(prefix) :]
        if rel in keep or inside_deleted(rel) or doc.id in kept | trashed:
            continue
        if exclude_re is not None and exclude_re.search(doc.path):
            continue
        if not is_visible(doc.path.rpartition("/")[0]):
            continue
        if base_time is None:
            action = decide(False, side_state(True, False, False), 0, force=True)
        else:
            unchanged = is_unchanged_since(doc.id, base_time)
            has_base = unchanged or get_base(doc.id, base_time).found
            action = decide(has_base, side_state(True, has_base, unchanged), 0)
        only_path = action is Action.TRASH and _has_path_outside(doc, prefix)
        doc_id = doc.id
        if _delete_or_keep(
            action,
            rel,
            doc,
            user,
            skipped,
            _(
                "Deleted on the other side but changed here "
                "after the last sync; not deleted."
            ),
            only_path,
            keep_files=base_time is not None,
            dry_run=dry_run,
        ):
            deleted.append(rel)
            if dry_run or not only_path:
                trashed.add(doc_id)
    return deleted


def may_lack_documents(source: dict[str, Any], root_path: str, user: User) -> bool:
    """Tell whether documents missing from a ZIP may exist where it was made.

    The export leaves out what its user may not copy or see, and tells only
    that something was left out. A ZIP that the same user made of this same
    folder lacks nothing that the import could delete: only documents that
    the user owns are deleted, and an owner may copy them.

    :param source: The source of the ZIP metadata, as read_zip fills it.
    :param root_path: TIM path of the folder imported to.
    :param user: Importing user.
    :return: True if a missing document does not mean a deleted one.
    """
    if not source.get("incomplete"):
        return False
    folder = source.get("folder")
    # tim_sync may have several URLs there.
    urls = {
        url.strip().rstrip("/").lower()
        for url in str(source.get("url") or "").split(",")
    }
    from_here = (
        isinstance(folder, str)
        and folder.strip("/") == root_path
        and get_tim_origin() in urls
    )
    return not (
        (from_here or comes_back(source, root_path)) and source.get("user") == user.name
    )


def deletion_brake(
    root: Folder,
    planned: list[str],
    skipped: list[dict[str, str]],
) -> bool:
    """Stop a sync that would move a large part of a folder to the trash.

    A sync deletes what the other side deleted. If the other side lost
    most of its files by mistake, as with a wrong .timignore, a sync
    would empty the folder. So when more than ZIP_SYNC_DELETION_BRAKE_MIN
    documents, and more than the share ZIP_SYNC_DELETION_BRAKE_SHARE of
    the documents of the folder, would go, nothing is deleted and each of
    them is reported in skipped.

    :param root: The synced folder.
    :param planned: Paths relative to root that the sync would delete;
        folders end with "/".
    :param skipped: List to which the kept items are added.
    :return: True if the deletions are stopped.
    """
    documents = [path for path in planned if not path.endswith("/")]
    minimum = current_app.config.get("ZIP_SYNC_DELETION_BRAKE_MIN")
    share = current_app.config.get("ZIP_SYNC_DELETION_BRAKE_SHARE", 1.0)
    if minimum is None or len(documents) <= minimum:
        return False
    total = len(root.get_all_documents(include_subdirs=True))
    if len(documents) <= share * total:
        return False
    reason = _(
        "Not deleted: the sync would have moved %(count)s of the %(total)s "
        "documents of the folder to the trash. If that is meant, delete them "
        "in TIM, or transfer again allowing large deletions (tim_sync "
        "--allow-deletions, or the option of the manage page)."
    ) % {"count": len(documents), "total": total}
    # Kept on purpose, as by kept_with_files: not saved as skipped in the
    # sync state, which would keep them also from a sync allowed to delete.
    skipped.extend(
        {"path": path, "reason": reason, "kind": "braked"} for path in sorted(planned)
    )
    return True


def modified_since(root: Folder, since: datetime) -> list[tuple[str, int, datetime]]:
    """List the documents of a folder, and translations, modified after a time.

    :param root: The folder.
    :param since: The time.
    :return: Path relative to the folder (a translation as in a ZIP), id
        and modification time of each.
    """
    from timApp.document.translation.translation import Translation

    prefix = root.path + "/"
    under_root = DocEntry.name.startswith(prefix, autoescape=True)
    found = [
        (name[len(prefix) :], doc_id, modified)
        for name, doc_id, modified in run_sql(
            select(DocEntry.name, Block.id, Block.modified)
            .join(Block, Block.id == DocEntry.id)
            .filter(under_root, Block.modified > since)
        ).all()
    ]
    found += [
        (translation_zip_path(name[len(prefix) :], lang), doc_id, modified)
        for name, lang, doc_id, modified in run_sql(
            select(DocEntry.name, Translation.lang_id, Block.id, Block.modified)
            .join(Translation, Translation.src_docid == DocEntry.id)
            .join(Block, Block.id == Translation.doc_id)
            .filter(
                under_root,
                Translation.doc_id != Translation.src_docid,
                Block.modified > since,
            )
        ).all()
    ]
    return found


def _earliest_export_time(metadata: dict[str, dict[str, Any]]) -> str | None:
    """Return the earliest export time in the ZIP metadata.

    The earliest time is used because a document exported later in the same
    ZIP can only be newer, so the folder had at least this content then.

    :param metadata: Metadata items by path, with exported_at as datetime.
    :return: ISO 8601 time, or None if the metadata has no export times.
    """
    times = [
        item["exported_at"]
        for item in metadata.values()
        if isinstance(item.get("exported_at"), datetime)
    ]
    return min(times).isoformat() if times else None


# Fetches files that the source TIM left out of the ZIP, given their entries in
# left_out_files. Returns those that it got, and notes of those that failed;
# the others were not tried.
FetchLeftOut = Callable[
    [list[dict[str, Any]]], tuple[list[Attachment], list[dict[str, str]]]
]


def _link_shared_files(
    root_path: str,
    zip_source: dict[str, Any],
    imported: set[str],
    file_ids: dict[str, int],
    user: User,
) -> list[dict[str, str]]:
    """Attach the files of an import with new ids to all the documents that
    they belong to in the ZIP, as a copy of documents that share a file
    shares its copy. An import that keeps the ids does this when it saves
    the files.

    The caller commits.

    :param root_path: TIM path of the imported folder.
    :param zip_source: The source of the ZIP metadata, with its attachments.
    :param imported: Paths of the imported documents.
    :param file_ids: The id here of each file of the ZIP by path.
    :param user: The importing user.
    :return: {path, document} of each file attached.
    """
    attached: list[dict[str, str]] = []
    paths = Counter(item["path"] for item in zip_source.get("attachments", []))
    for item in zip_source.get("attachments", []):
        path, documents = item["path"], item.get("documents")
        file_id = file_ids.get(path)
        if file_id is None or not isinstance(documents, list):
            continue
        block: Block | None = db.session.get(Block, file_id)
        if block is None:
            continue
        for doc_path in documents:
            if not isinstance(doc_path, str) or doc_path not in imported:
                continue
            doc = DocEntry.find_by_path(tim_item_path(root_path, doc_path))
            if (
                doc is None
                or block in doc.block.children
                or not user.has_edit_access(doc)
            ):
                continue
            # Files of the same content may have one path, see KeptFile.also.
            own = (
                UploadedFile.find_first_child(doc.block, path.rsplit("/", 1)[-1])
                if paths[path] > 1
                else None
            )
            upload = UploadedFile.find_by_id(file_id) if own is not None else None
            if (
                own is not None
                and upload is not None
                and own.sha1_digest == upload.sha1_digest
            ):
                continue
            doc.block.children.append(block)
            attached.append({"path": path, "document": doc_path})
    return attached


def _ids_in(
    metadata: dict[str, dict[str, Any]], paths: Iterable[str], key: str
) -> dict[str, int]:
    """Return the ids that the ZIP metadata gives to paths.

    :param metadata: The metadata by path.
    :param paths: The paths.
    :param key: The key of the id, such as doc_id.
    :return: The id of each path that has one.
    """
    ids: dict[str, int] = {}
    for path in paths:
        value = given_id(metadata.get(path), key)
        if value is not None:
            ids[path] = value
    return ids


def _change_references(
    documents: Iterable[tuple[str, DocInfo]],
    ids: dict[int, int],
    document_ids: set[int],
    partial: list[dict[str, str]],
) -> list[str]:
    """Change the id references in the texts of documents.

    The ids of the items have changed already, so a document whose text cannot
    be saved does not stop the others: it is reported. Structure errors that
    the document has already are not a reason to leave its references.

    :param documents: Path in the ZIP and the document.
    :param ids: The new id of each old id.
    :param document_ids: The old ids that are documents.
    :param partial: List to which the documents not changed are added.
    :return: Paths of the changed documents.
    """
    changed: list[str] = []
    for path, doc in documents:
        document = doc.document_as_current_user
        text = document.export_markdown()
        new_text = replace_ids(text, ids, document_ids)
        if new_text == text:
            continue
        try:
            document.update(new_text, text, strict_validation=False)
        except (ValidationException, TimDbException) as e:
            partial.append(
                {
                    "path": path,
                    "url": doc.url_relative,
                    "reason": _("References to the old ids were not changed: %(error)s")
                    % {"error": e},
                }
            )
            continue
        changed.append(path)
    return changed


def _documents_in(root_path: str) -> Iterable[tuple[str, DocInfo]]:
    """List the documents of a folder and their translations, each once.

    :param root_path: TIM path of the folder.
    :return: Path relative to the folder (a translation as in a ZIP) and the document.
    """
    seen: set[int] = set()
    for doc in run_sql(
        select(DocEntry).filter(
            DocEntry.name.startswith(root_path + "/", autoescape=True)
        )
    ).scalars():
        if doc.id in seen:
            continue
        seen.add(doc.id)
        path = doc.name[len(root_path) + 1 :]
        yield path, doc
        for tr in doc.trs:
            if tr.doc_id != doc.id:
                yield translation_zip_path(path, tr.lang_id), tr


def _adopt(
    root_path: str, adoptions: list[Adoption], partial: list[dict[str, str]]
) -> list[str]:
    """Give documents here the ids of the ZIP and refer to the new ids.

    The references are changed in every document of the imported folder and
    in their translations, so that the texts here agree with the ZIP, which refers to its own ids.
    Both are committed.

    :param root_path: TIM path of the imported folder.
    :param adoptions: The documents and their ids in the ZIP.
    :param partial: List to which documents whose references could not be
        changed are added.
    :return: Paths of the documents that got the ids of the ZIP.
    :raises RouteException: If the ids cannot be adopted; nothing was changed.
    """
    if not adoptions:
        return []
    try:
        adopt_ids(adoptions, get_files_path())
    except AdoptionError as e:
        raise RouteException(str(e)) from e
    ids = {a.old: a.new for a in adoptions}
    _change_references(list(_documents_in(root_path)), ids, set(ids), partial)
    db.session.commit()
    return [a.path for a in adoptions]


def _refer_to_new_ids(
    root_path: str,
    docs: list[ZipEntry],
    dirs: Iterable[str],
    metadata: dict[str, dict[str, Any]],
    zip_source: dict[str, Any],
    imported: set[str],
    file_ids: dict[str, int],
    partial: list[dict[str, str]],
) -> list[str]:
    """Change the id references of the imported documents to the items that
    got another id here than in the ZIP, as in a copy.

    The caller has committed the import; this commits the changes.

    :param root_path: TIM path of the imported folder.
    :param docs: The documents of the ZIP.
    :param dirs: The folders of the ZIP.
    :param metadata: The metadata of the ZIP by path.
    :param zip_source: The source of the ZIP metadata, with its attachments.
    :param imported: Paths of the imported documents.
    :param file_ids: The id here of each file of the ZIP by path.
    :param partial: List to which documents whose references could not be
        changed are added.
    :return: Paths of the documents whose references were changed.
    """
    found_docs: dict[str, DocInfo] = {}
    for entry in docs:
        if entry.path in imported:
            found = DocEntry.find_by_path(tim_item_path(root_path, entry.path))
            if found is not None:
                found_docs[entry.path] = found
    doc_ids = {p: d.id for p, d in found_docs.items()}
    documents = changed_ids(_ids_in(metadata, doc_ids, "doc_id"), doc_ids)
    folder_ids: dict[str, int] = {}
    for path in dirs:
        folder = Folder.find_by_path(join_location(root_path, path))
        if folder is not None:
            folder_ids[path] = folder.id
    ids = {
        **changed_ids(_ids_in(metadata, folder_ids, "folder_id"), folder_ids),
        **documents,
    }
    files_meta = {item["path"]: item for item in zip_source.get("attachments", [])}
    given_files = _ids_in(files_meta, file_ids, "id")
    for old, new in changed_ids(given_files, file_ids).items():
        ids.setdefault(old, new)
    if not ids:
        return []
    remapped = _change_references(found_docs.items(), ids, set(documents), partial)
    db.session.commit()
    return sorted(remapped)


@dataclass(frozen=True)
class ImportOptions:
    """The options of an import."""

    delete_missing: bool = False
    """Delete missing non-settings paragraphs instead of marking them."""

    force: bool = False
    """Make the folder exactly like the ZIP: documents get the ZIP content without
    merging, and documents and folders not in the ZIP are moved to the trash."""

    base_time: datetime | None = None
    """Use the version of each existing document at this time as the Base of the
    3-way merge, instead of the Base identified by the ZIP metadata. A document
    without a version at that time has no Base. Documents missing from the ZIP
    that are unchanged since base_time are moved to the trash, because the ZIP
    side deleted them. Documents missing here that the ZIP marks
    unchanged_since_base are not created again, because this side deleted them;
    they are listed in not_recreated."""

    source_name: str | None = None
    """Name of the folder the ZIP came from, such as tim.jyu.fi/users/me/folder. If
    given, marker texts name both folders instead of calling them TIM and the ZIP."""

    sync_deletions: bool = False
    """Propagate document deletions with the Base that the ZIP metadata has for
    each document, as tim_sync asks: a document listed in the metadata but missing
    from the ZIP is moved to the trash if unchanged here since the export, and a
    document deleted here is not created again if the ZIP has it unchanged (see
    not_recreated)."""

    fetch_left_out: FetchLeftOut | None = None
    """Fetches files that the ZIP left out for their size, to be attached as if
    they were in the ZIP."""

    allow_deletions: bool = False
    """Delete also when a sync would delete a large part of the folder (see
    deletion_brake)."""

    merge_again: set[str] = field(default_factory=set)
    """Paths that the last sync skipped: unchanged_since_base of the ZIP is not
    trusted for them, so they are merged again, and they are not deleted, as they
    were not the same at the last sync. The ZIP of a push lists those of the
    pushing side in its metadata."""

    leave_alone: set[str] = field(default_factory=set)
    """Paths of documents and folders that are neither imported nor deleted, with
    what is in the folders: those that the push of a sync skipped, so that the
    other side does not have them as they are here. Those that the ZIP has are
    listed in skipped."""

    edits_since: datetime | None = None
    """The time after which a save of a document here was not in what the other
    side got; by default the start of the import. In a sync it is the time of the
    push."""

    as_copy: bool = False
    """Give all items new ids, also from another machine, so that a ZIP can be
    imported beside the items it came from; id references between the imported
    items are changed to the new ids."""

    offers_copy: bool = False
    """Whether the import was asked with the ZIP upload form, which has the option
    as_copy; the advice of an id collision depends on it."""

    adopt: bool = False
    """Give a document here the id of the same path in the ZIP, when they differ,
    instead of stopping (see zip_adopt). An official TIM refuses, as its ids are the
    right ones."""


@dataclass(frozen=True)
class ImportTarget:
    """Where a document of the ZIP goes."""

    path: str
    """Path in the ZIP."""

    tim_path: str
    """Path in TIM."""

    item_path: str
    """Path in TIM of the document, also for a translation of it."""

    lang: str | None
    """The language, if this is a translation."""

    parent: Folder | None
    """The folder of the document."""

    doc: DocInfo | None
    """The document or the translation, if it is here already."""


class IncomingText:
    """The text of a document in the ZIP as blocks."""

    def __init__(self, text: str) -> None:
        """Parse a text.

        :param text: The text.
        """
        self.text = text
        self.parser = DocumentParser(text)
        self.blocks = self.parser.get_blocks()
        self.without_id = [i for i, p in enumerate(self.blocks) if not p.get("id")]
        """Indexes of the blocks that had no id."""
        self.parser.add_missing_attributes()  # type: ignore[no-untyped-call]


@dataclass(frozen=True)
class PreparedDocument:
    """A document here and its text in the ZIP, ready to be merged."""

    doc: DocInfo
    is_new: bool
    incoming: IncomingText
    source_issues: Any
    """The structure errors that the text has in the ZIP."""

    version: Version
    """The version of the text here, read before the text."""

    original: str
    """The text here."""

    old_modified: datetime
    modified: datetime
    """When the file in the ZIP was saved."""

    action: Action
    base: VersionBlocks | None
    """The common version, or None if there is none or it is not known."""

    older: bool
    """Whether the ZIP is older and there is no Base: then the order of the blocks
    and the settings here stay."""

    stable_ids: bool
    """Whether every block of the ZIP has an id or was found here."""


@dataclass(frozen=True)
class MergedDocument:
    """The result of a merge, not saved yet."""

    content: str
    original: str
    """The text here that the content was merged with."""

    pars: list[DocParagraph]
    issues: Any
    """The structure errors that came with the document."""

    blocks: list[dict[str, Any]]
    has_conflicts: bool
    summary: dict[str, int] | None
    without_base: int
    """How many blocks differ, but it is not known which side changed them,
    because their text in the Base is missing from the disk."""

    settled: int
    """How many blocks here were changed or marked by settle_blocks."""

    denied: frozenset[str]
    """The ids of the blocks that the user may not edit. They are unchanged."""


class ZipImport:
    """One import of a ZIP into a folder. See import_zip_result."""

    def __init__(self, root: Folder, stream: IO[bytes], options: ImportOptions) -> None:
        """Read the ZIP and check that it may be imported. Nothing is changed yet.

        :param root: The destination folder.
        :param stream: Seekable binary ZIP stream.
        :param options: The options.
        :raises RouteException: If the archive is invalid or an option not allowed.
        :raises AccessDenied: If the user has no personal group.
        """
        self.root = root
        self.options = options
        self.edits_since = options.edits_since or get_current_time()
        self.alone = {path.rstrip("/") for path in options.leave_alone}
        # Another TIM names its folder as host/path; a ZIP of a person, such as
        # from tim_sync or an upload, has no name.
        name = options.source_name
        self.sides = (
            MergeSides(
                folder_display_name(root.path), name, source=name.split("/", 1)[0]
            )
            if name
            else MergeSides(source="zip")
        )
        self.timer = StepTimer(f"ZIP import into {root.path}")
        try:
            contents = read_zip(stream)
        except (zipfile.BadZipFile, NotImplementedError, RuntimeError) as e:
            raise RouteException(f"Cannot read ZIP archive: {e}") from e
        self.entries, self.metadata = contents.entries, contents.metadata
        self.source, self.bad_names = contents.source, contents.bad_names
        self.files_manifest = contents.files_manifest
        self.timer.step(f"read {len(self.entries)} entries")
        check_ids_have_machine(self.source, self.metadata.values())
        check_private_ids(self.source, self.metadata.values(), options.as_copy)
        report_progress(_("Importing folders"))
        self.again = options.merge_again | set(self.source.get("merge_again") or ())
        for path in self.again:
            self.meta(path).pop("unchanged_since_base", None)
        self.exclude_re = compile_exclude(self.source.get("exclude"))
        self.user = get_current_user_object()
        owner = self.user.get_personal_group()
        if owner is None:
            raise AccessDenied("A personal group is required to import documents.")
        self.owner = owner
        if options.adopt and is_official(current_app.config.get("TIM_MACHINE_ID", -1)):
            raise RouteException(
                _(
                    "This machine is an official TIM, so its ids are the right ones: it "
                    "does not take the ids of another machine. Pull the folder from this "
                    "machine on the other machine with the option Match the same paths by "
                    "id, or push it from here with the same option."
                )
            )
        self.dirs: dict[str, ZipEntry | None] = {}
        self.docs: list[ZipEntry] = []
        self.attachments: list[Attachment] = []
        self.sort_entries()
        self.upload_index = UploadIndex(root.path)
        self.keeps_ids = keeps_ids(self.source, options.as_copy)
        self.kept_ids = KeptIds()
        folder = self.source.get("folder")
        self.from_here = isinstance(folder, str) and folder.strip("/") == root.path
        """Whether the ZIP was exported from this folder, as in a sync. Then the
        metadata tells which document of this folder each file came from."""
        self.left_out: list[dict[str, Any]] = self.source.get("left_out_files", [])

        self.imported: list[str] = []
        self.created_documents: list[str] = []
        self.restored_documents: list[str] = []
        self.updated_documents: list[str] = []
        self.unchanged_documents: list[str] = []
        self.created_folders: list[str] = []
        self.not_recreated: list[str] = []
        self.marked: list[str] = []
        self.deleted: list[str] = []
        self.skipped: list[dict[str, str]] = []
        # A folder with a bad name is told once, not for each file in it.
        self.file_skips = list({s["path"]: s for s in self.bad_names.values()}.values())
        self.partial: list[dict[str, str]] = []
        self.rights_issues: list[dict[str, str]] = []
        self.structure_warnings: list[dict[str, Any]] = []
        """Documents imported with the errors of their structure."""
        self.summary: dict[str, dict[str, int]] = {}
        self.blocked: set[str] = set()
        """Folders that were skipped, with all that is in them."""
        self.unsaved_id: int | None = None
        """The id of the document that write_document has created, if any."""
        self.imported_from: dict[int, str] = {}
        """The ZIP path that each document of this TIM was imported from."""
        self.written: dict[int, datetime] = {}
        """The modification time that the import gave each document it saved."""
        self.saved_before: set[int] = set()
        """The documents that were saved by others before the import."""

    # Helpers

    def meta(self, path: str) -> dict[str, Any]:
        """Give the metadata item of an item of the ZIP.

        :param path: Path in the ZIP.
        :return: The item; empty if there is none.
        """
        return self.metadata.get(path, {})

    def tim_path_of(self, path: str) -> str:
        """Give the TIM path of an item of the ZIP.

        :param path: Path in the ZIP.
        :return: The TIM path.
        """
        return tim_item_path(self.root.path, path)

    def skip(self, path: str, reason: str, doc: DocInfo | None = None) -> None:
        """Report an item that is not imported.

        :param path: Path in the ZIP.
        :param reason: Why.
        :param doc: The document here, if the report has a link to it.
        """
        item = {"path": path, "reason": reason}
        if doc is not None:
            item["url"] = doc.url_relative
        self.skipped.append(item)

    def left_alone(self, path: str) -> bool:
        """Tell whether the import leaves an item alone (see leave_alone).

        :param path: Path of the item relative to the folder.
        :return: True if it or a folder that contains it is left alone.
        """
        return any(path == p or path.startswith(p + "/") for p in self.alone)

    def in_blocked_folder(self, path: str) -> bool:
        """Report an item whose folder was skipped.

        :param path: Path in the ZIP.
        :return: True if the folder was skipped, so the item is too.
        """
        if not any(path.startswith(p + "/") for p in self.blocked):
            return False
        self.skip(path, _("Parent folder was skipped."))
        return True

    # The steps

    def run(self) -> dict[str, Any]:
        """Do the import.

        :return: See import_zip_result.
        """
        self.find_known_files()
        self.fetch_left_out_files()
        adopted = self.plan_ids()
        for path in sorted(self.dirs, key=lambda p: (p.count("/"), p)):
            self.import_folder(path)
        self.timer.step(f"imported {len(self.dirs)} folders")
        moved = apply_moves(self.kept_ids, self.tim_path_of)
        if moved:
            # The index has the documents at their old paths.
            self.upload_index = UploadIndex(self.root.path)
        for number, entry in enumerate(self.docs, 1):
            report_progress(
                _("Importing documents: %(done)s/%(total)s")
                % {"done": number, "total": len(self.docs)},
                count=True,
            )
            self.import_document(entry)
        self.file_skips.extend(_left_out_file_notes(self.left_out, self.source))
        aliases = add_listed_aliases(
            self.root, self.docs, self.metadata, self.imported, self.user, self.skipped
        )
        self.timer.step(
            f"imported {len(self.docs)} documents, added {len(aliases)} other paths"
        )
        files, remapped = self.attach()
        self.delete_missing(files.documents)
        self.timer.done(
            f"{len(self.created_documents)} created, "
            f"{len(self.updated_documents)} updated, "
            f"{len(self.unchanged_documents)} unchanged, {len(self.deleted)} deleted"
        )
        return {
            "imported": self.imported,
            "created_documents": self.created_documents,
            "updated_documents": self.updated_documents,
            "unchanged_documents": self.unchanged_documents,
            "created_folders": self.created_folders,
            "moved_documents": moved,
            "restored_documents": self.restored_documents,
            "adopted_documents": adopted,
            "remapped_documents": remapped,
            "added_aliases": aliases,
            "file_counts": files.counts(),
            "attached_files": files.attached,
            "unchanged_files": files.unchanged,
            "missing_files": files.missing,
            "unreferenced_files": files.unreferenced,
            "deleted": self.deleted,
            "not_recreated": self.not_recreated,
            "skipped": self.skipped,
            "marked": self.marked,
            "summary": self.summary,
            "partial": self.partial,
            "structure_warnings": self.structure_warnings,
            "rights_issues": self.rights_issues,
            "source_owners": self.source_owners(),
            "exported_at": _earliest_export_time(self.metadata),
            "imported_at": get_current_time().isoformat(),
            "edited_meanwhile": self.edited_meanwhile(),
        }

    def sort_entries(self) -> None:
        """Divide the entries of the ZIP into folders, documents and files."""
        for entry in self.entries:
            if entry.directory:
                self.dirs[entry.path] = entry
            elif entry.data is not None:
                self.attachments.append(Attachment(entry.path, entry.data))
            else:
                self.docs.append(entry)
            # The folders of local.files are not folders of TIM.
            parent_path = PurePosixPath(beside_document(entry.path)).parent
            while str(parent_path) != ".":
                self.dirs.setdefault(str(parent_path), None)
                parent_path = parent_path.parent
        # A new translation needs its original document first.
        self.docs.sort(key=lambda d: translation_parts(d.path) is not None)

    def find_known_files(self) -> None:
        """Find the files that the manifest lists but the ZIP leaves out, because
        TIM has them already."""
        in_zip = {entry.path for entry in self.entries}
        for path, info in sorted(self.files_manifest.items()):
            if path in in_zip or path in self.bad_names:
                continue
            known = find_known_upload(
                self.root.path, path, info, self.user, self.upload_index
            )
            if known is not None:
                self.attachments.append(Attachment(path, b"", info.sha1, known))
                continue
            self.file_skips.append(
                {
                    "path": path,
                    "reason": _(
                        "The file is not in the ZIP and TIM does not have it; push again."
                    ),
                }
            )

    def fetch_left_out_files(self) -> None:
        """Fetch the files that the ZIP left out for their size, if asked.

        Fetched before the documents are imported, because it may take
        long: imported_at must not be much later than the import of the
        documents, or edits made meanwhile would look like imported ones.
        """
        if self.options.fetch_left_out is None:
            return
        in_zip = {entry.path for entry in self.entries}
        wanted: dict[str, dict[str, Any]] = {}
        for item in self.left_out:
            path = item["path"]
            if (
                path not in in_zip
                and _valid_file_path(path)
                and type(item.get("id")) is int
            ):
                wanted.setdefault(path, item)
        # No transaction is kept open while fetching.
        db.session.commit()
        fetched, failed = self.options.fetch_left_out(list(wanted.values()))
        self.timer.step(f"fetched {len(fetched)} left-out files, {len(failed)} failed")
        self.attachments.extend(fetched)
        self.file_skips.extend(failed)
        tried = {a.path for a in fetched} | {item["path"] for item in failed}
        self.left_out = [item for item in self.left_out if item["path"] not in tried]

    def plan_ids(self) -> list[str]:
        """Decide the ids of the new items, and give documents here the ids of the
        ZIP if asked. With global ids, the items keep the ids of the other machine.
        The collisions are found before anything is changed.

        :return: Paths of the documents that got the ids of the ZIP.
        :raises RouteException: If ids collide.
        """
        if not self.keeps_ids:
            if not self.options.as_copy and comes_back(self.source, self.root.path):
                self.kept_ids = plan_restores(
                    [d.path for d in self.docs if translation_parts(d.path) is None],
                    self.metadata,
                    self.upload_index.document,
                    self.tim_path_of,
                )
            return []
        user = self.user
        self.kept_ids = plan_kept_ids(
            self.root.path,
            [d.path for d in self.docs if translation_parts(d.path) is None],
            list(self.dirs),
            self.metadata,
            self.upload_index.document,
            self.tim_path_of,
            user,
            self.options.offers_copy,
            (lambda d: user.has_manage_access(d) is not None)
            if self.options.adopt
            else None,
            [
                (d.path, parts[1])
                for d in self.docs
                if (parts := translation_parts(d.path)) is not None
            ],
            is_translation_in,
        )
        adopted = _adopt(self.root.path, self.kept_ids.adoptions, self.partial)
        if adopted:
            # The index has the documents with their old ids.
            self.upload_index = UploadIndex(self.root.path)
        return adopted

    def import_folder(self, path: str) -> None:
        """Create a folder of the ZIP, if it is not here.

        :param path: Path in the ZIP.
        """
        if self.in_blocked_folder(path):
            self.blocked.add(path)
            return
        target = join_location(self.root.path, path)
        parent = Folder.find_by_path(target.rsplit("/", 1)[0])
        existing = Folder.find_by_path(target)
        reason = None
        if existing:
            if self.user.has_view_access(existing):
                return
            reason = _("Missing view access to folder.")
        elif parent is None or not self.user.can_write_to_folder(parent):
            reason = _("Missing edit access to parent folder.")
        elif DocEntry.find_by_path(target):
            reason = _("A document exists at this path.")
        if reason is not None:
            self.skip(path, reason)
            self.blocked.add(path)
            return
        validate_item(target, BlockType.Folder)
        meta = self.meta(path)
        folder = Folder.create(
            target,
            self.owner,
            title=meta.get("title"),
            creation_opts=FolderCreationOptions(get_templates_rights_from_parent=False),
            block_id=self.kept_ids.folders.get(path),
        )
        db.session.flush()
        block = folder.block
        assert block is not None
        directory_entry = self.dirs[path]
        if directory_entry is not None:
            block.modified = directory_entry.modified
        created = given_time(meta)
        if path in self.kept_ids.folders and created is not None:
            block.created = created
        self.rights_issues.extend(
            restore_zip_rights(folder, path, self.metadata, self.user)
        )
        db.session.commit()
        self.imported.append(path + "/")
        self.created_folders.append(path)

    # One document

    def import_document(self, entry: ZipEntry) -> None:
        """Import a document of the ZIP: first what prevents it, then what
        DOCUMENT_TABLE or FORCE_TABLE decides.

        :param entry: The document in the ZIP.
        """
        path = entry.path
        if self.in_blocked_folder(path):
            return
        if self.left_alone(path):
            self.skip(
                path,
                _("The push of this sync skipped this, so it was kept as it is here."),
            )
            return
        target = self.find_target(path)
        doc = target.doc
        if not self.fill_plain_file(entry, doc) or not self.has_place(target):
            return
        # Whether the ZIP side changed the document is known already; if it did,
        # the Base is needed, and merge_prepared decides with it.
        action = self.decide_unchanged(entry, doc)
        if action is Action.NOT_RECREATED:
            self.not_recreated.append(path)
            return
        if doc is not None and not self.user.has_edit_access(doc):
            if action is Action.KEEP:
                # Nothing to import, so the missing access does not matter,
                # and a pull after this may update the file.
                self.unchanged_documents.append(path)
            else:
                self.skip(path, _("Missing edit access to document."))
            return
        if self.is_other_item(target):
            return
        if doc is not None and action is Action.KEEP:
            self.keep_document(entry, doc)
        else:
            self.write_document(entry, target)

    def find_target(self, path: str) -> ImportTarget:
        """Find where a document of the ZIP goes.

        :param path: Path in the ZIP.
        :return: The place, and the document if it is here.
        """
        parts = translation_parts(path)
        item_path = join_location(self.root.path, parts[0] if parts else path)
        tim_path = self.tim_path_of(path)
        doc = self.upload_index.document(tim_path)
        if (
            parts is not None
            and doc is not None
            and not is_translation_in(doc, parts[1])
        ):
            # Without the translation, the path finds the original. The path
            # of a translation found is not compared, because it has the
            # path of the first alias of its document, which can be another.
            doc = None
        return ImportTarget(
            path,
            tim_path,
            item_path,
            parts[1] if parts else None,
            self.upload_index.folder(item_path.rsplit("/", 1)[0]),
            doc,
        )

    def fill_plain_file(self, entry: ZipEntry, doc: DocInfo | None) -> bool:
        """Make the document text of a plain text file.

        :param entry: The file in the ZIP; it gets the text. Others stay as they are.
        :param doc: The document, if it is here.
        :return: False if TIM cannot keep the text; that is reported.
        """
        if entry.plain is None:
            return True
        path = entry.path
        entry.content = plain_file_source(
            entry.plain, path.rsplit("/", 1)[-1], self.meta(path), doc
        )
        if entry.content is not None:
            return True
        self.skip(
            path,
            _(
                "TIM cannot keep the text of this file exactly as it "
                "is, for example because of mixed line ends or "
                "control characters."
            ),
        )
        return False

    def has_place(self, target: ImportTarget) -> bool:
        """Check that a document has a place of its own here.

        :param target: Where the document goes.
        :return: False if the document was imported already from another path or
            cannot be created; that is reported.
        """
        path, doc = target.path, target.doc
        if doc is not None:
            other = self.imported_from.setdefault(doc.id, path)
            if other == path:
                return True
            # Two paths of the ZIP are paths of one document here, as when
            # the ZIP side has separate documents at them.
            reason = _(
                "Here this is another path of the document at "
                "%(other)s, which was imported already; not imported "
                "again."
            ) % {"other": other}
            self.skip(path, reason, doc)
            return False
        if target.parent is None or not self.user.can_write_to_folder(target.parent):
            self.skip(path, _("Missing edit access to parent folder."))
            return False
        return True

    def decide_unchanged(self, entry: ZipEntry, doc: DocInfo | None) -> Action | None:
        """Decide about a document that the ZIP side has not changed.

        :param entry: The document in the ZIP.
        :param doc: The document, if it is here.
        :return: The action, or None if the ZIP side may have changed the document
            or the import is forced.
        """
        options = self.options
        exists = doc is not None
        if options.force or not _same_in_zip(
            self.meta(entry.path),
            entry.content,
            exists,
            options.base_time,
            options.sync_deletions,
        ):
            return None
        return decide(True, side_state(exists, False, False), 1)

    def is_other_item(self, target: ImportTarget) -> bool:
        """Check whether something else is at the path of a document.

        :param target: Where the document goes.
        :return: True if there is a folder, or another document than the one that
            the file came from; that is reported.
        """
        path, doc = target.path, target.doc
        if doc is None:
            if not Folder.find_by_path(target.tim_path):
                return False
            self.skip(path, _("A folder exists at this path."))
            return True
        exported = _exported_from_here(self.meta(path)) if self.from_here else None
        if self.options.force or exported is None or exported.doc_id == doc.id:
            return False
        # The file came from a document that was deleted or moved
        # away, and another document is at the path now. Merging them
        # would keep both texts, as they have no blocks in common.
        self.skip(
            path,
            _(
                "The file was fetched from another document than the one "
                "now at this path in TIM. Pull first, or push with --force."
            ),
        )
        return True

    def keep_document(self, entry: ZipEntry, doc: DocInfo) -> None:
        """Keep the text of a document that the ZIP side has not changed since the
        last sync. A merge would give the text here, so it is not read or merged.
        The title and the language are not in the text, so they may change.

        :param entry: The document in the ZIP.
        :param doc: The document.
        """
        assert entry.modified is not None
        path, meta = entry.path, self.meta(entry.path)
        if _modified_utc(doc) > self.edits_since:
            self.saved_before.add(doc.id)
        language_changed = (
            translation_parts(path) is None
            and isinstance(doc, DocEntry)
            and keep_zip_language(doc, meta.get("lang"))
        )
        title_changed = self.change_title(
            path, doc, entry.modified > _modified_utc(doc)
        )
        if title_changed or language_changed:
            db.session.commit()
            self.updated_documents.append(path)
        else:
            self.unchanged_documents.append(path)
        self.imported.append(path)

    def change_title(self, path: str, doc: DocInfo, newer: bool) -> bool:
        """Give a document the title of the ZIP.

        :param path: Path in the ZIP.
        :param doc: The document.
        :param newer: Whether the title of the ZIP is to be used.
        :return: True if the title changed.
        """
        title = self.meta(path).get("title")
        if title is None or not newer or doc.title == title:
            return False
        doc.title = title
        return True

    def write_document(self, entry: ZipEntry, target: ImportTarget) -> None:
        """Create or merge a document and save it. If that fails, nothing is left
        of a new document, so that it can be imported again.

        Two imports do not write the same document at the same time. The editor
        does not use the lock; its saves are noticed until this begins to save.

        :param entry: The document in the ZIP.
        :param target: Where it goes.
        """
        self.unsaved_id = None
        try:
            if target.doc is None:
                self.merge_and_save(entry, target)
            else:
                with target.doc.document.get_lock().acquire(timeout=LOCK_TIMEOUT):
                    self.merge_and_save(entry, target)
        except Timeout:
            self.skip(
                entry.path,
                _("Another transfer is changing the document; try again."),
                target.doc,
            )
        except Exception:
            db.session.rollback()
            self.remove_unsaved()
            raise

    def remove_unsaved(self) -> None:
        """Remove the files of a new document that a rollback removed from the
        database. A later document with the same id could not be created else.
        """
        doc_id, self.unsaved_id = self.unsaved_id, None
        if doc_id is not None and db.session.get(Block, doc_id) is None:
            Document.remove(doc_id, ignore_exists=True)

    def merge_and_save(self, entry: ZipEntry, target: ImportTarget) -> None:
        """Do write_document; what prevents the import of a document is reported.

        :param entry: The document in the ZIP.
        :param target: Where it goes.
        """
        path = entry.path
        try:
            prepared = self.prepare(entry, target)
            if prepared.older and not prepared.stable_ids:
                self.skip(
                    path,
                    _(
                        "ZIP is older and contains blocks without IDs; cannot safely import additions."
                    ),
                    prepared.doc,
                )
                return
            merged = self.merge_until_stable(prepared)
        except (
            AccessDenied,
            ValidationException,
            TimDbException,
            DocExistsError,
        ) as e:
            db.session.rollback()
            self.remove_unsaved()
            if isinstance(e, DocExistsError):
                self.skip(
                    path,
                    _(
                        "TIM has on its disk the files of another document with the "
                        "same id. Ask the administrator of TIM to remove them."
                    ),
                )
            elif isinstance(e, StructureIssues):
                self.skipped.append(structure_skip(path, e, self.source))
            else:
                self.skip(path, str(e))
            return
        self.save(entry, prepared, merged)

    def create_document(self, target: ImportTarget) -> DocInfo:
        """Create a document or a translation of the ZIP, still empty.

        :param target: Where it goes.
        :return: The document.
        """
        path, meta = target.path, self.meta(target.path)
        doc: DocInfo
        is_original = target.lang is None
        ids = self.kept_ids.documents if is_original else self.kept_ids.translations
        if path in ids:
            # An interrupted import may have left an empty folder of the document.
            with contextlib.suppress(OSError):
                Document(ids[path]).get_doc_dir().rmdir()
        if target.lang is not None:
            doc = create_zip_translation(
                target.item_path,
                target.lang,
                meta.get("title"),
                self.user,
                ids.get(path),
            )
        else:
            validate_item(target.tim_path, BlockType.Document)
            doc = DocEntry.create(
                target.tim_path,
                self.owner,
                # Without a title in the metadata, the title is the file name.
                # The extension .md is left out of the title only: the name
                # keeps it, and URLs work without it (find_by_url_path).
                title=meta.get("title") or path.rsplit("/", 1)[-1].removesuffix(".md"),
                block_id=ids.get(path),
            )
        self.unsaved_id = doc.id
        created = given_time(meta)
        if path in ids and created is not None:
            # The same document as in the other TIM, so created then.
            doc.block.created = created
        if target.lang is None:
            db.session.flush()
            self.rights_issues.extend(
                restore_zip_rights(doc, path, self.metadata, self.user)
            )
        return doc

    def restore_document(self, target: ImportTarget, doc: DocEntry) -> DocInfo:
        """Move a document from the trash to its path in the ZIP. It keeps its id,
        answers, rights and history. If the import of the document fails, the
        rollback leaves it in the trash.

        :param target: Where it goes.
        :param doc: The document in the trash.
        :return: The document.
        :raises AccessDenied: If the user may not move the document.
        """
        if not may_move(doc, target.tim_path, self.user):
            raise AccessDenied(
                _(
                    "The document is in the trash of this TIM, and you do not have "
                    "the right to restore it."
                )
            )
        validate_item(target.tim_path, BlockType.Document)
        doc.name = target.tim_path
        title = self.meta(target.path).get("title")
        if title is not None:
            doc.title = title
        db.session.flush()
        return doc

    def prepare(self, entry: ZipEntry, target: ImportTarget) -> PreparedDocument:
        """Read both texts of a document and decide how they are merged. A new
        document is created.

        :param entry: The document in the ZIP.
        :param target: Where it goes.
        :return: What the merge needs.
        :raises ValidationException: If the text has errors that TIM does not save.
        """
        assert entry.content is not None and entry.modified is not None
        options = self.options
        incoming = IncomingText(entry.content)
        source_issues = check_structure(incoming.parser)
        is_new = target.doc is None
        trashed = self.kept_ids.trashed.get(entry.path) if is_new else None
        if trashed is not None:
            doc: DocInfo = self.restore_document(target, trashed)
        elif target.doc is None:
            doc = self.create_document(target)
        else:
            doc = target.doc
        if target.lang is None and isinstance(doc, DocEntry):
            keep_zip_language(doc, self.meta(entry.path).get("lang"))
        document = doc.document_as_current_user
        document.preload_option = PreloadOption.all
        version = document.get_version()
        original = document.export_markdown()
        paired = 0
        if not is_new:
            paired = pair_unchanged_paragraphs(
                incoming.blocks, incoming.without_id, document.get_paragraphs()
            )
        old_modified = _modified_utc(doc)
        if not is_new and old_modified > self.edits_since:
            self.saved_before.add(doc.id)
        if is_new or options.force:
            base = None
        elif options.base_time is not None:
            base = get_base(doc.id, options.base_time)
        elif options.edits_since is not None:
            # The pull of a first sync: the other side merged what was here at
            # the push, so its text already has the changes of this side.
            base = get_base(doc.id, options.edits_since)
        else:
            base = get_zip_base(doc, self.meta(entry.path))
        if base is not None and not base.found:
            base = None
        # A document here counts as changed, because it is not known whether it
        # is: a merge gives the same result if it is not.
        here = side_state(not is_new, False, False)
        action = decide(base is not None, here, 2, options.force)
        return PreparedDocument(
            doc,
            is_new,
            incoming,
            source_issues,
            version,
            original,
            old_modified,
            entry.modified,
            action,
            base,
            older=action is Action.MERGE_WITHOUT_BASE
            and original != incoming.text
            and entry.modified < old_modified,
            stable_ids=paired == len(incoming.without_id),
        )

    def merge_until_stable(self, prepared: PreparedDocument) -> MergedDocument:
        """Merge a document so that nobody else changed it meanwhile.

        Another write (a push or the block editor) may change the
        document while it is merged here. Then the merge is done again
        from the new TIM content, so that write is kept or marked.

        :param prepared: The document and its text in the ZIP.
        :return: The merged document.
        :raises TimDbException: If the document changes all the time.
        """
        document = prepared.doc.document_as_current_user
        original, read_version = prepared.original, prepared.version
        for attempt in range(MAX_MERGE_ATTEMPTS):
            if attempt:
                document.clear_mem_cache()
                read_version = document.get_version()
                original = document.export_markdown()
            merged = self.merge(prepared, original)
            if Document(prepared.doc.id).get_version() == read_version:
                return merged
        raise TimDbException(
            "The document changed in TIM during the import; try again."
        )

    def merge(self, prepared: PreparedDocument, original: str) -> MergedDocument:
        """Merge the text of the ZIP with the text here, as was decided.

        :param prepared: The document and its text in the ZIP.
        :param original: The text here now.
        :return: The merged document.
        :raises AccessDenied: If the merge changes a block that the user may not
            edit, or the user may not change the settings or refer to a block.
        :raises ValidationException: If the result has errors that TIM does not save.
        """
        document = prepared.doc.document_as_current_user
        incoming = prepared.incoming
        pars = get_pars_from_editor_text(
            document, incoming.text, break_on_elements=True, skip_access_check=True
        )
        old_pars = document.get_paragraphs()
        denied = denied_pars(old_pars)
        # A reference that the document has already is not checked,
        # so that a reference made by someone else does not stop the
        # import.
        verify_reference_access(
            document,
            pars,
            {str(p.get_attr("rd")) for p in old_pars if p.get_attr("rd")},
        )
        has_conflicts = False
        without_base = 0
        settled_count = 0
        summary: dict[str, int] | None = None
        if self.options.force or (prepared.is_new and original):
            # A document restored from the trash gets the text of the ZIP too: it
            # was deleted here, so its text here is not kept.
            content = DocumentWriter(incoming.parser.get_blocks()).get_text()  # type: ignore[no-untyped-call]
        elif prepared.action is Action.MERGE and prepared.base is not None:
            # Same document exported from this TIM: real 3-way merge.
            # Deletions follow MERGE_TABLE, so delete_missing is not applied.
            # A block whose Base text is missing is merged as a block without
            # a Base: a difference is a conflict, and it is never deleted.
            content, has_conflicts, summary = _merge_incoming_paragraphs(
                incoming.blocks, old_pars, prepared.base.blocks, self.sides
            )
            without_base = _count_different(
                prepared.base.missing, incoming.blocks, old_pars
            )
        else:
            settled = settle_blocks(
                document, incoming.blocks, old_pars, prepared.modified, self.sides
            )
            has_conflicts = settled.conflicts > 0
            settled_count = settled.changed + settled.conflicts
            if has_conflicts:
                summary = {
                    "changed": settled.changed,
                    "added": 0,
                    "deleted": 0,
                    "moved": 0,
                    "conflicts": settled.conflicts,
                }
            if prepared.older:
                content, _marked = add_new_paragraphs(
                    settled.blocks, old_pars, self.sides
                )
            else:
                content, _marked = preserve_missing_paragraphs(
                    settled.blocks, old_pars, self.options.delete_missing, self.sides
                )
        parser = DocumentParser(content)
        issues = check_structure(parser, merged=True, allowed=prepared.source_issues)
        # Without the conflict class, conflict lines are text.
        broken = broken_notes_error(
            [
                str(b.get("md") or "")
                for b in parser.get_blocks()
                if has_conflict_class((b.get("attrs") or {}).get("classes"))
            ]
        )
        if broken:
            raise ValidationException(broken)
        # The final text is checked, not that of the ZIP, because a merge may
        # keep the blocks and the settings here. The right comes from the settings here.
        verify_update_access(
            document, denied, content, original, strict_validation=not issues
        )
        verify_settings_change(
            document, [DocParagraph.from_dict(document, b) for b in parser.get_blocks()]
        )
        return MergedDocument(
            content,
            original,
            pars,
            issues,
            parser.get_blocks(),
            has_conflicts,
            summary,
            without_base,
            settled_count,
            frozenset(denied),
        )

    def save(
        self, entry: ZipEntry, prepared: PreparedDocument, merged: MergedDocument
    ) -> None:
        """Save a merged document and report what was done.

        :param entry: The document in the ZIP.
        :param prepared: The document before the merge.
        :param merged: The merged document.
        """
        assert entry.modified is not None
        path, doc, is_new = entry.path, prepared.doc, prepared.is_new
        document = doc.document_as_current_user
        # Nobody uses a new document before the commit, so all its blocks can be
        # flushed to the disk at once.
        with flushed_together(get_files_path()) if is_new else contextlib.nullcontext():
            # The errors that came with the document are not refused here either.
            _old, _new, result = document.update(
                merged.content, merged.original, strict_validation=not merged.issues
            )
            drop_resolved_conflict_classes(document, skip=merged.denied)
            check_and_rename_pluginnamehere(merged.pars, document)
            synchronize_translations(doc, result)
        title_changed = not is_new and self.change_title(
            path, doc, self.options.force or entry.modified > prepared.old_modified
        )
        if is_new or not result.empty:
            doc.block.modified = (
                entry.modified if is_new else max(prepared.old_modified, entry.modified)
            )
        db.session.commit()
        if doc.block.modified is not None:
            self.written[doc.id] = doc.block.modified
        self.imported.append(path)
        if merged.issues:
            self.structure_warnings.append(
                structure_warning(path, merged.issues, doc.url_relative, self.source)
            )
        if prepared.older and not merged.settled:
            self.partial.append(
                {
                    "path": path,
                    "url": doc.url_relative,
                    "reason": _(
                        "ZIP is older; only new blocks were imported. Existing blocks were not modified or removed."
                    ),
                }
            )
        if merged.without_base:
            self.partial.append(
                {
                    "path": path,
                    "url": doc.url_relative,
                    "reason": _(
                        "The text of %(count)s blocks at the last transfer is missing from the disk of this TIM. Their differences are marked as conflicts, and a block deleted on one side was kept."
                    )
                    % {"count": merged.without_base},
                }
            )
        if is_new:
            self.created_documents.append(path)
            if path in self.kept_ids.trashed:
                self.restored_documents.append(path)
        elif not result.empty or title_changed:
            self.updated_documents.append(path)
        else:
            self.unchanged_documents.append(path)
        # A block may differ only in how TIM writes it, as an id in the
        # Markdown of a heading; it is counted only if the document changed.
        if merged.summary and any(merged.summary.values()) and not result.empty:
            self.summary[path] = merged.summary
        if merged.has_conflicts or any(
            b.get("attrs", {}).get(MISSING_PAR_ATTR) for b in merged.blocks
        ):
            self.marked.append(path)

    # After the documents

    def attach(self) -> tuple[AttachedFiles, list[str]]:
        """Attach the files to the documents, and change the id references of the
        documents to the ids that the items got here.

        :return: The result of attach_files, and paths of the documents whose
            references changed.
        """
        source = self.source
        unavailable = source.get("unavailable_files", [])
        not_shown = source.get("not_shown_files", [])
        self.file_skips += [
            *_file_notes(unavailable, _unavailable_file_reason()),
            *_file_notes(not_shown, _not_shown_file_reason(), source),
        ]
        report_progress(_("Attaching files"))
        files = attach_files(
            self.root.path,
            self.attachments,
            {e.path for e in self.docs},
            set(self.imported),
            set(self.created_documents) | set(self.updated_documents),
            self.user,
            self.owner,
            index=self.upload_index,
            exclude_re=self.exclude_re,
            kept=self.files_with_ids(),
            told_ids=self.told_file_ids() if self.keeps_ids else None,
            told_paths=self.told_file_paths(),
            replaced_ids=self.replaced_file_ids(),
        )
        db.session.commit()
        if not self.keeps_ids:
            files.attached.extend(
                _link_shared_files(
                    self.root.path,
                    self.source,
                    set(self.imported),
                    files.ids,
                    self.user,
                )
            )
            db.session.commit()
        remapped = _refer_to_new_ids(
            self.root.path,
            self.docs,
            self.dirs,
            self.metadata,
            self.source,
            set(self.imported),
            files.ids,
            self.partial,
        )
        self.timer.step(
            f"attached {len(files.attached)} files of {len(self.attachments)}, "
            f"{len(files.unchanged)} unchanged"
        )
        self.file_skips.extend(files.skipped)
        # Marked, so that a skipped file does not stop saving the sync state.
        self.skipped.extend({**item, "kind": "file"} for item in self.file_skips)
        return files, remapped

    def told_file_paths(self) -> set[str]:
        """List the files that are not missing although the ZIP lacks them.

        :return: Paths of the files that the import tells about otherwise, and
            the path that a file shared by documents would have in the folder
            of each of them.
        """
        paths = {
            item["path"]
            for key in ("left_out_files", "unavailable_files")
            for item in self.source.get(key, [])
        }
        here = paths | {attachment.path for attachment in self.attachments}
        for item in self.source.get("attachments", []):
            path, documents = item["path"], item.get("documents")
            if path in here and isinstance(documents, list):
                name = path.rsplit("/", 1)[-1]
                paths |= {
                    own_file_path(document, name)
                    for document in documents
                    if isinstance(document, str)
                }
        return paths

    def told_file_ids(self) -> set[int]:
        """List the files that the ZIP metadata tells about.

        :return: The ids of the files of the documents, also of those that are
            not in the ZIP because of their size, because their content is
            missing or because everyone may not see them; the import tells about them otherwise.
        """
        return {
            item["id"]
            for key in (
                "attachments",
                "left_out_files",
                "unavailable_files",
                "not_shown_files",
            )
            for item in self.source.get(key, [])
            if type(item.get("id")) is int
        }

    def replaced_file_ids(self) -> dict[str, int]:
        """Tell which uploads here the files of a ZIP that comes back were.

        :return: The ids by path in the ZIP; empty for other ZIPs.
        """
        if self.options.as_copy or not comes_back(self.source, self.root.path):
            return {}
        files = kept_files(self.source.get("attachments", []))
        return {path: file.id for path, file in files.items()}

    def files_with_ids(self) -> dict[str, KeptFile]:
        """Give the files of the ZIP that are saved by the metadata.

        :return: The files by path; the others are attached by their names.
        """
        files = kept_files(self.source.get("attachments", []))
        if self.keeps_ids:
            return files
        if self.options.as_copy or not comes_back(self.source, self.root.path):
            return renamed_copies(files)
        return files_here(files, {a.path: a.sha1 for a in self.attachments})

    def paths_to_keep(self, attached: set[str]) -> set[str]:
        """List what is not deleted although it might be missing from the ZIP.

        :param attached: Paths of the documents that attach_files knows.
        :return: Paths relative to the folder, also those that are in the ZIP.
        """
        keep = set(self.dirs) | {entry.path for entry in self.docs} | attached
        # Skipped at the last sync, so maybe never on the other side.
        keep |= {path.rstrip("/") for path in self.again}
        if self.alone:
            prefix = self.root.path + "/"
            paths = [
                doc.path[len(prefix) :]
                for doc in self.root.get_all_documents(include_subdirs=True)
            ]
            keep |= self.alone | {path for path in paths if self.left_alone(path)}
        # The other paths of the documents are not documents of the ZIP.
        keep |= {
            path
            for entry in self.docs
            for path, _public in listed_aliases(self.meta(entry.path))
        }
        return keep

    def delete_missing(self, attached: set[str]) -> None:
        """Delete what the other side deleted, or with force all that the ZIP does
        not have, unless something tells that it may be a mistake.

        :param attached: Paths of the documents that attach_files knows.
        """
        options = self.options
        keep = self.paths_to_keep(attached)
        report_progress(_("Checking what was deleted on the other side"))
        by_time = options.force or options.base_time is not None
        by_metadata = options.sync_deletions and not options.force

        def missing(skipped: list[dict[str, str]], dry_run: bool) -> list[str]:
            """Delete the items that are not in the ZIP.

            :param skipped: List to which kept items are added.
            :param dry_run: Only tell what would be deleted.
            :return: Paths of the deleted items.
            """
            return _delete_items_missing_from_zip(
                self.root,
                keep,
                self.user,
                skipped,
                None if options.force else options.base_time,
                self.exclude_re,
                dry_run,
            )

        def delete(skipped: list[dict[str, str]], dry_run: bool) -> list[str]:
            """Delete in both ways that the options ask for.

            :param skipped: List to which kept items are added.
            :param dry_run: Only tell what would be deleted.
            :return: Paths of the deleted items.
            """
            deleted = missing(skipped, dry_run) if by_time else []
            if by_metadata:
                deleted += delete_documents_deleted_in_zip(
                    self.root,
                    self.metadata,
                    {entry.path for entry in self.docs},
                    self.user,
                    skipped,
                    self.exclude_re,
                    dry_run,
                )
            return deleted

        if by_time and may_lack_documents(self.source, self.root.path, self.user):
            reason = _(
                "Not deleted: the other side left out items that its user may not "
                "copy, so this may still be there."
            )
            # As by deletion_brake, not saved as skipped in the sync state.
            self.skipped.extend(
                {"path": path, "reason": reason, "kind": "braked"}
                for path in missing([], True)
            )
            return
        if not options.force and not options.allow_deletions:
            # Skips of the trial run would be reported twice.
            planned = sorted(set(delete([], True)))
            if deletion_brake(self.root, planned, self.skipped):
                return
        self.deleted = delete(self.skipped, False)

    # The report

    def source_owners(self) -> list[dict[str, Any]]:
        """List the owners that the items have in the ZIP.

        :return: Path and names of the owner groups of each item with rights.
        """
        return [
            {
                "path": path,
                "owners": [
                    r["group"] for r in item["rights"] if r["type"] == AccessType.owner
                ],
            }
            for path, item in self.metadata.items()
            if item.get("rights") is not None
        ]

    def edited_meanwhile(self) -> list[str]:
        """List the documents saved here by someone else than the import.

        :return: Their paths, see import_zip_result.
        """
        return sorted(
            {
                path
                for path, doc_id, modified in modified_since(
                    self.root, self.edits_since
                )
                if doc_id in self.saved_before or self.written.get(doc_id) != modified
            }
        )


@profiled_if_configured("ZIP import", "ZIP_TRANSFER_PROFILE")
def import_zip_result(
    folder_id: int, stream: IO[bytes], options: ImportOptions | None = None
) -> dict[str, Any]:
    """Import a seekable ZIP stream using the current user's permissions.

    Existing items are checked individually and imports may be partial.

    :param folder_id: Existing destination folder ID.
    :param stream: Seekable binary ZIP stream.
    :param options: The options; None for the defaults.
    :return: Import results and source owners, the earliest export time in
        the ZIP metadata as exported_at (or None), and the time when the
        import ended as imported_at, both as ISO 8601 text. edited_meanwhile
        lists the documents saved here after edits_since by someone else
        than the import: the time when the import ended does not hold for
        them, so the next sync must merge them again. The import gives a
        document that it saves the time of the ZIP, which may be later, so
        such a time is not taken as a save by someone else.
    :raises RouteException: If the archive is invalid.
    :raises AccessDenied: If the user lacks required access to the root.
    """
    root = get_folder_or_abort(folder_id)
    verify_view_access(root)
    return ZipImport(root, stream, options or ImportOptions()).run()
