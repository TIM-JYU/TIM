"""Import documents and folders from a ZIP archive."""

import html
import json
import re
import stat
import struct
import zipfile
from dataclasses import dataclass
from datetime import datetime, timedelta, timezone
from pathlib import PurePosixPath
from typing import IO, Any, Callable, Collection, Iterable

from flask import Response, current_app, request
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
from timApp.document.editing.routes import verify_par_edit_access
from timApp.document.exceptions import ValidationException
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
    attach_files,
    decoded,
    find_known_upload,
    has_own_uploads,
    UploadIndex,
    is_attachment,
    is_plain_file,
    read_files_manifest,
    referred_file_names,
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
from timApp.timdb.machine_id import is_official
from timApp.timdb.sqa import db, run_sql
from timApp.user.user import User
from timApp.user.usergroup import UserGroup
from timApp.util.flask.requesthelper import RouteException
from timApp.item.zip_adopt import (
    Adoption,
    AdoptionError,
    adopt_ids,
    replace_ids,
)
from timApp.item.zip_ids import (
    KeptIds,
    apply_moves,
    changed_ids,
    given_id,
    given_time,
    files_here,
    comes_back,
    keeps_ids,
    kept_files,
    plan_kept_ids,
)
from timApp.util.flask.responsehelper import json_response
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
    summarize_merge,
)
from timApp.document.block_merge_warnings import MergeSides, missing_block_message
from timApp.document.version import Version
from timApp.util.logger import StepTimer, profiled_if_configured
from timApp.document.version_blocks import (
    get_base_blocks,
    get_version_blocks,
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


# The kind of a skip that only refused to delete an item: the item is
# still as it was, so the other side may import it.
NOT_DELETED = "not_deleted"


def tim_item_path(root_path: str, path: str) -> str:
    """Return the TIM path of an item of a ZIP.

    :param root_path: TIM path of the imported folder.
    :param path: Path in the ZIP; kissat[en-GB] is the translation
        kissat/en-GB.
    :return: The TIM path.
    """
    parts = translation_parts(path)
    if parts is None:
        return join_location(root_path, path)
    return f"{join_location(root_path, parts[0])}/{parts[1]}"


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


def keep_reference_forms(content: str, document: Document, folder: str) -> str:
    """Give the references of a document text the rd that TIM has for them.

    ZIP export writes rd="<id>" as the path of the document, so a file that
    comes back unchanged would change the references in TIM. When a block
    refers to the same document as the TIM block with its id, only in
    another form (an id, a full path or a relative path), the form of TIM
    is kept; a reference changed to another document is imported as such.

    :param content: Text of the document from the ZIP.
    :param document: The document in TIM.
    :param folder: Folder of the document, for relative paths.
    :return: The text, with the rd values of TIM where they mean the same.
    """
    tim_refs = {
        par.get_id(): str(par.get_attr("rd"))
        for par in document.get_paragraphs()
        if par.get_attr("rd")
    }
    if not tim_refs:
        return content
    targets: dict[str, int] = {}

    def target(value: str) -> int:
        if value not in targets:
            targets[value] = (
                int(value)
                if value.isdigit()
                else DocEntry.find_id_by_path(value, folder)
            )
        return targets[value]

    lines = content.split("\n")
    for block in DocumentParser(content).get_blocks():
        attr = (block.get("attrs") or {}).get("rd")
        if not isinstance(attr, str):
            continue
        rd = str(attr)
        tim_rd = tim_refs.get(block.get("id") or "")
        if tim_rd is None or rd == tim_rd:
            continue
        if not target(rd) or target(rd) != target(tim_rd):
            continue
        # The attribute line of the block, which has its id.
        marks = [
            i
            for i, line in enumerate(lines)
            if line.lstrip().startswith(("#-", "```", "~~~"))
            and f'id="{block["id"]}"' in line
            and f'rd="{rd}"' in line
        ]
        if len(marks) == 1:
            i = marks[0]
            lines[i] = lines[i].replace(f'rd="{rd}"', f'rd="{tim_rd}"', 1)
    return "\n".join(lines)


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


def get_zip_base_blocks(
    doc: DocInfo, meta: dict[str, Any]
) -> list[dict[str, Any]] | None:
    """Return the Base blocks of a document as they were when the ZIP was exported.

    Base is used only when the metadata identifies this same document on this
    same TIM instance. Otherwise, the ZIP has no known common ancestor.

    :param doc: Existing target document.
    :param meta: Metadata item of the document from the ZIP.
    :return: Base block dictionaries, or None when no usable Base exists.
    """
    exported = _exported_from_here(meta)
    if exported is None or exported.doc_id != doc.id:
        return None
    return exported.base_blocks() or None


@dataclass(frozen=True)
class ExportedVersion:
    """The version of a document of this TIM that a ZIP was exported from.

    The version is exact; ZIPs from before it was saved have only the export
    time, and then the version active at that time is used.
    """

    doc_id: int
    version: Version | None
    exported_at: datetime | None

    def base_blocks(self) -> list[dict[str, Any]]:
        """Return the blocks of the exported version, or [] if unknown."""
        if self.version is not None:
            return get_version_blocks(self.doc_id, self.version)
        return get_base_blocks(self.doc_id, self.exported_at)

    def unchanged_since(self) -> bool:
        """Return whether the document has not changed since the export."""
        if self.version is not None:
            doc = Document(self.doc_id)
            return doc.exists() and doc.get_version() == self.version
        assert self.exported_at is not None
        return is_unchanged_since(self.doc_id, self.exported_at)


def _exported_from_here(meta: dict[str, Any]) -> ExportedVersion | None:
    """Return the exported document version if metadata names this TIM.

    :param meta: Metadata item of a document from the ZIP.
    :return: The exported version, or None.
    """
    doc_id, exported_at = meta.get("doc_id"), meta.get("exported_at")
    version = meta.get("version")
    if not isinstance(exported_at, datetime):
        exported_at = None
    # A version is a pair of integers; anything else is not used.
    if not (
        isinstance(version, tuple)
        and len(version) == 2
        and all(isinstance(v, int) for v in version)
    ):
        version = None
    else:
        version = (version[0], version[1])
    if (
        not isinstance(doc_id, int)
        or (exported_at is None and version is None)
        or meta.get("origin") != get_tim_origin()
    ):
        return None
    return ExportedVersion(doc_id, version, exported_at)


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
    base = exported.base_blocks()
    incoming = DocumentParser(content).get_blocks()
    return bool(base) and same_blocks(base, incoming)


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
    :param base_time: See import_zip_result.
    :param sync_deletions: See import_zip_result.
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
    reason = None
    if action is Action.KEEP_AND_REPORT:
        reason = changed_reason
    elif not user.has_ownership(doc):
        reason = _("Missing owner access; not deleted.")
    if reason is not None:
        skipped.append(
            {
                "path": path,
                "reason": reason,
                "url": doc.url_relative,
                "kind": NOT_DELETED,
            }
        )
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
            skipped.append(
                {
                    "path": path,
                    "reason": _(
                        "Missing from the ZIP, but the ZIP was not exported from this "
                        "document; not deleted."
                    ),
                    "url": doc.url_relative,
                    "kind": NOT_DELETED,
                }
            )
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


def _is_unsafe_path(path: str) -> bool:
    """Tell whether a path is not one that a file of a folder can have.

    Such a path, like ../a, is an error in the ZIP or an attack.

    :param path: Path in the ZIP.
    :return: True if the whole ZIP must be refused.
    """
    return "\\" in path or any(part in ("", ".", "..") for part in path.split("/"))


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


def read_zip(
    file: IO[bytes],
    files_manifest: dict[str, FileInfo] | None = None,
    source: dict[str, Any] | None = None,
    bad_names: dict[str, dict[str, str]] | None = None,
) -> tuple[list[ZipEntry], dict[str, dict[str, Any]]]:
    """Validate and read an archive without extracting filesystem paths.

    :param file: Seekable binary ZIP stream.
    :param files_manifest: Filled with the SHA-1 by path of the files
        manifest of the ZIP, if it has one.
    :param source: Filled with the source of the metadata: the url, folder
        and user of the export, if the ZIP has them, and the exclusion
        pattern of the export under "exclude", and the paths that the last
        sync skipped under "merge_again", and the files of the export
        with their ids under "attachments", and whether the export left out
        items that its user may not copy under "incomplete".
    :param bad_names: Filled with the skip by path of the files and folders
        whose name TIM does not accept, such as one with a space. They are
        left out of the entries; without this they are an error.
    :return: Document and folder entries, and metadata indexed by relative path.
    :raises RouteException: If the archive or its contents are invalid.
    """
    try:
        archive = zipfile.ZipFile(file)
    except zipfile.BadZipFile as e:
        raise RouteException("Invalid ZIP file.") from e
    with archive:
        infos = archive.infolist()
        if (
            len(infos) > MAX_ENTRIES
            or sum(i.file_size for i in infos) > MAX_UNCOMPRESSED_SIZE
        ):
            raise RouteException("ZIP archive exceeds the import size or entry limit.")
        paths: set[str] = set()
        entries: list[ZipEntry] = []
        files: list[tuple[str, zipfile.ZipInfo, bytes | None]] = []
        metadata: dict[str, dict[str, Any]] = {}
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
                if files_manifest is not None:
                    files_manifest.update(manifest)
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
                if source is not None and isinstance(value.get("source"), dict):
                    source.update(value["source"])
                if source is not None and isinstance(value.get("exclude"), str):
                    source["exclude"] = value["exclude"]
                again = value.get("merge_again")
                if source is not None and isinstance(again, list):
                    source["merge_again"] = [p for p in again if isinstance(p, str)]
                if source is not None:
                    source["incomplete"] = value.get("incomplete") is True
                    source["left_out_files"] = _left_out_files(
                        value.get("left_out_files")
                    )
                    source["file_conflicts"] = _file_conflicts(
                        value.get("file_conflicts")
                    )
                    source["unavailable_files"] = _unavailable_files(
                        value.get("unavailable_files")
                    )
                    # The files with their ids and documents, for an import
                    # that keeps the ids; read by kept_files.
                    source["attachments"] = value.get("attachments")
                for item in value["items"]:
                    if not isinstance(item, dict) or not isinstance(
                        item.get("path"), str
                    ):
                        raise RouteException("Invalid ZIP metadata item.")
                    path = item["path"]
                    if path in metadata or item.get("type") not in (
                        "document",
                        "folder",
                    ):
                        raise RouteException("Duplicate or invalid ZIP metadata item.")
                    if "title" in item and not isinstance(item["title"], str):
                        raise RouteException("Invalid ZIP metadata title.")
                    parse_zip_base_info(item)
                    rights = item.get("rights")
                    if rights is not None and (
                        not isinstance(rights, list)
                        or any(
                            not isinstance(r, dict)
                            or not isinstance(r.get("group"), str)
                            or not isinstance(r.get("type"), str)
                            for r in rights
                        )
                    ):
                        raise RouteException("Invalid ZIP metadata rights.")
                    if rights is not None:
                        item["rights"] = [parse_zip_right(r) for r in rights]
                        keys = [(r["group"], r["type"]) for r in item["rights"]]
                        if len(keys) != len(set(keys)):
                            raise RouteException("Duplicate ZIP metadata right.")
                    metadata[path] = item
                continue
            path = name[:-1] if info.is_dir() else name
            if not _valid_item_path(path, info.is_dir()):
                if bad_names is None or _is_unsafe_path(path):
                    raise RouteException(f"Invalid TIM path in ZIP: {name}")
                bad_names[path] = _bad_name_skip(path, info.is_dir())
                continue
            if path in paths:
                raise RouteException(f"Duplicate ZIP path: {path}")
            paths.add(path)
            files.append((path, info, None if info.is_dir() else archive.read(info)))
        # An attachment stays one also when the documents that refer to it
        # are not in the ZIP.
        listed = source.get("attachments") if source is not None else None
        known = {
            item["path"]
            for item in (listed if isinstance(listed, list) else [])
            if isinstance(item, dict) and isinstance(item.get("path"), str)
        }
        # Whether a file is a document may depend on what the others refer to.
        referred = referred_file_names(
            text for _, _, data in files if (text := decoded(data)) is not None
        )
        for path, info, data in files:
            if data is None:
                entries.append(ZipEntry(path, True, zip_modified(info)))
            elif is_attachment(path, data, metadata, referred, known):
                entries.append(ZipEntry(path, False, zip_modified(info), data=data))
            elif is_plain_file(path, data, metadata):
                entries.append(ZipEntry(path, False, zip_modified(info), plain=data))
            else:
                content = decoded(data)
                if content is None:
                    raise RouteException(f"ZIP document is not UTF-8: {info.filename}")
                entries.append(ZipEntry(path, False, zip_modified(info), content))
        for entry in entries:
            meta = metadata.get(entry.path)
            if meta and meta["type"] != ("folder" if entry.directory else "document"):
                raise RouteException(f"ZIP metadata type does not match: {entry.path}")
        return entries, metadata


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
    """Insert ZIP-only paragraphs without modifying or moving existing paragraphs.

    :param incoming: Parsed ZIP paragraphs with stable IDs.
    :param existing: Current paragraphs in document order.
    :param sides: Names of the sides, for marker texts.
    :return: Editor text and whether missing paragraphs were marked.
    """
    existing_ids = {p.get_id() for p in existing}
    incoming_ids = {p["id"] for p in incoming}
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
            par_id not in incoming_ids
            and not old_par.is_setting()
            and not old_par.get_attr(MISSING_PAR_ATTR)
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
        merged.append(old_par.dict())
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
    options = {}
    for name in (
        "delete_missing",
        "force",
        "sync_deletions",
        "allow_deletions",
        "copy",
        "adopt",
    ):
        value = request.form.get(name, "false")
        if value not in ("true", "false"):
            raise RouteException(f"Invalid {name} option.")
        options[name] = value == "true"
    return import_zip_stream(
        folder_id,
        file.stream,
        options["delete_missing"],
        options["force"],
        parse_base_time(request.form.get("base_time")),
        source_name,
        options["sync_deletions"],
        options["allow_deletions"],
        options["copy"],
        options["adopt"],
        offers_copy,
    )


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


def _merge_incoming_paragraphs(
    incoming_blocks: list[dict[str, Any]],
    existing_pars: list[DocParagraph],
    delete_missing: bool,
    base_blocks: list[dict[str, Any]] | None = None,
    sides: MergeSides = MergeSides(),
) -> tuple[str, bool, dict[str, int]]:
    """Merge incoming ZIP blocks with existing document paragraphs.

    Runs 3-way block merging, optionally removes blocks absent from the
    incoming archive when deletion is requested, and serializes the result
    for the document writer.

    :param incoming_blocks: Parsed block dictionaries from the incoming ZIP.
    :param existing_pars: Current document paragraphs in document order.
    :param delete_missing: Whether blocks absent from incoming may be dropped.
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

    merged_blocks = list(final_blocks)
    if delete_missing:
        incoming_ids = {
            str(block["id"]) for block in incoming_blocks if block.get("id")
        }
        merged_blocks = [
            block
            for block in merged_blocks
            if not block.get("id") or str(block["id"]) in incoming_ids
        ]

    # Order warning blocks are already placed inside final_blocks.
    content = DocumentWriter(merged_blocks).get_text()  # type: ignore[no-untyped-call]
    has_issues = bool(
        warning_blocks or merge_result.content_conflicts or merge_result.order_conflicts
    )
    return content, has_issues, summarize_merge(merge_result)


def _left_out_files(value: Any) -> list[dict[str, Any]]:
    """Return the valid entries of the files that the export left out.

    :param value: The left_out_files of the ZIP metadata.
    :return: Entries with a str path, an int size and a str limit.
    """
    if not isinstance(value, list):
        return []
    return [
        item
        for item in value[:MAX_ENTRIES]
        if isinstance(item, dict)
        and isinstance(item.get("path"), str)
        and type(item.get("size")) is int
        and item.get("limit") in ("file", "total")
    ]


def _left_out_file_notes(left_out: list[dict[str, Any]]) -> list[dict[str, str]]:
    """Tell which files the source TIM left out of the ZIP for their size.

    :param left_out: Entries from _left_out_files.
    :return: Skipped entries for the import result.
    """
    notes = []
    for item in left_out:
        size = f"{float(item['size']) / (1024 * 1024):.1f} MB"
        if item["limit"] == "file":
            reason = _(
                "Left out by the source TIM: the file (%(size)s) is larger "
                "than its limit for one file."
            ) % {"size": size}
        else:
            reason = _(
                "Left out by the source TIM: the files of the transfer "
                "together exceed its limit (this file %(size)s)."
            ) % {"size": size}
        notes.append({"path": item["path"], "reason": reason})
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


def _unavailable_files(value: Any) -> list[dict[str, Any]]:
    """Return the valid entries of the files whose content the source TIM
    did not find on its disk.

    :param value: The unavailable_files of the ZIP metadata.
    :return: Entries with a str path.
    """
    if not isinstance(value, list):
        return []
    return [
        item
        for item in value[:MAX_ENTRIES]
        if isinstance(item, dict) and isinstance(item.get("path"), str)
    ]


def _unavailable_file_notes(items: list[dict[str, Any]]) -> list[dict[str, str]]:
    """Tell which files the source TIM could not read from its disk.

    :param items: Entries from _unavailable_files.
    :return: Skipped entries for the import result, with the path of the
        document that uses the file, if the source told it, so that the
        files can be listed by document.
    """
    reason = _(
        "Left out by the source TIM: the file is missing from its "
        "disk. Ask its administrator to restore it."
    )
    notes = []
    for item in items:
        note = {"path": item["path"], "reason": reason}
        if isinstance(item.get("document"), str) and item["document"]:
            note["document"] = item["document"]
        notes.append(note)
    return notes


def _file_conflicts(value: Any) -> list[dict[str, str]]:
    """Return the valid entries of the files that the export left out for
    their path, or that a local folder got so from TIM.

    :param value: The file_conflicts of the ZIP metadata.
    :return: Entries with a str path and maybe a str document.
    """
    if not isinstance(value, list):
        return []
    return [
        item
        for item in value[:MAX_ENTRIES]
        if isinstance(item, dict)
        and isinstance(item.get("path"), str)
        and isinstance(item.get("document", ""), str)
    ]


def _file_conflict_notes(conflicts: list[dict[str, str]]) -> list[dict[str, str]]:
    """Tell which files are left out of the ZIP for their path.

    :param conflicts: Entries from _file_conflicts.
    :return: Skipped entries for the import result.
    """
    notes = []
    for item in conflicts:
        document = item.get("document")
        if document:
            reason = _(
                "Not attached to %(document)s: it has its own file of this "
                "name, but another document of the folder has a different "
                "one. Rename one of them in TIM."
            ) % {"document": document}
        else:
            reason = _("Left out of the ZIP: a document or folder has the same path.")
        notes.append({"path": item["path"], "reason": reason})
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
        return re.compile(exclude)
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
                {
                    "path": rel + "/",
                    "reason": _("Missing owner access; not deleted."),
                    "kind": NOT_DELETED,
                }
            )
            continue
        if has_hidden_items(folder):
            skipped.append(
                {
                    "path": rel + "/",
                    "reason": _(
                        "The folder has items that you may not copy; not deleted."
                    ),
                    "kind": NOT_DELETED,
                }
            )
            continue
        if dry_run:
            deleted_folders.append(rel)
            deleted.append(rel + "/")
            continue
        try:
            delete_folder_to_trash(folder)
        except (AccessDenied, RouteException) as e:
            db.session.rollback()
            skipped.append({"path": rel + "/", "reason": str(e), "kind": NOT_DELETED})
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
            has_base = unchanged or bool(get_base_blocks(doc.id, base_time))
            action = decide(has_base, side_state(True, has_base, unchanged), 0)
        if action is Action.TRASH and not user.has_ownership(doc):
            skipped.append(
                {
                    "path": rel,
                    "reason": _("Missing owner access; not deleted."),
                    "kind": NOT_DELETED,
                }
            )
            continue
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


def import_zip_stream(
    folder_id: int,
    stream: IO[bytes],
    delete_missing: bool = False,
    force: bool = False,
    base_time: datetime | None = None,
    source_name: str | None = None,
    sync_deletions: bool = False,
    allow_deletions: bool = False,
    as_copy: bool = False,
    adopt: bool = False,
    offers_copy: bool = True,
) -> Response:
    """Import a seekable ZIP stream and return the result as a JSON response.

    :param folder_id: Existing destination folder ID.
    :param stream: Seekable binary ZIP stream.
    :param delete_missing: As in import_zip_result.
    :param force: As in import_zip_result.
    :param base_time: As in import_zip_result.
    :param source_name: As in import_zip_result.
    :param sync_deletions: As in import_zip_result.
    :param allow_deletions: As in import_zip_result.
    :param as_copy: As in import_zip_result.
    :param adopt: As in import_zip_result.
    :param offers_copy: As in import_zip_result.
    :return: JSON response with import results and source owners.
    """
    result = import_zip_result(
        folder_id,
        stream,
        delete_missing,
        force,
        base_time,
        source_name,
        sync_deletions,
        allow_deletions=allow_deletions,
        as_copy=as_copy,
        offers_copy=offers_copy,
        adopt=adopt,
    )
    return json_response(result)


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
    listed = zip_source.get("attachments")
    if not isinstance(listed, list):
        return []
    attached: list[dict[str, str]] = []
    for item in listed:
        if not isinstance(item, dict):
            continue
        path = item.get("path")
        documents = item.get("documents")
        if not isinstance(path, str) or not isinstance(documents, list):
            continue
        file_id = file_ids.get(path)
        if file_id is None:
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
    listed = zip_source.get("attachments")
    if isinstance(listed, list):
        files_meta = {
            item["path"]: item
            for item in listed
            if isinstance(item, dict) and isinstance(item.get("path"), str)
        }
        given_files = _ids_in(files_meta, file_ids, "id")
        for old, new in changed_ids(given_files, file_ids).items():
            ids.setdefault(old, new)
    if not ids:
        return []
    remapped = _change_references(found_docs.items(), ids, set(documents), partial)
    db.session.commit()
    return sorted(remapped)


@profiled_if_configured("ZIP import", "ZIP_TRANSFER_PROFILE")
def import_zip_result(
    folder_id: int,
    stream: IO[bytes],
    delete_missing: bool = False,
    force: bool = False,
    base_time: datetime | None = None,
    source_name: str | None = None,
    sync_deletions: bool = False,
    fetch_left_out: FetchLeftOut | None = None,
    allow_deletions: bool = False,
    merge_again: set[str] | None = None,
    leave_alone: set[str] | None = None,
    edits_since: datetime | None = None,
    as_copy: bool = False,
    offers_copy: bool = False,
    adopt: bool = False,
) -> dict[str, Any]:
    """Import a seekable ZIP stream using the current user's permissions.

    Existing items are checked individually and imports may be partial.

    :param folder_id: Existing destination folder ID.
    :param stream: Seekable binary ZIP stream.
    :param delete_missing: Delete missing non-settings paragraphs instead of marking them.
    :param force: Make the folder exactly like the ZIP: documents get the ZIP
        content without merging, and documents and folders not in the ZIP are
        moved to the trash.
    :param base_time: Use the version of each existing document at this time
        as the Base of the 3-way merge, instead of the Base identified by the
        ZIP metadata. A document without a version at that time has no Base.
        Documents missing from the ZIP that are unchanged since base_time are
        moved to the trash, because the ZIP side deleted them. Documents
        missing here that the ZIP marks unchanged_since_base are not created
        again, because this side deleted them; they are listed in
        not_recreated.
    :param source_name: Name of the folder the ZIP came from, such as
        tim.jyu.fi/users/me/folder. If given, marker texts name both folders
        instead of calling them TIM and the ZIP.
    :param sync_deletions: Propagate document deletions with the Base that
        the ZIP metadata has for each document, as tim_sync asks: a document listed in the
        metadata but missing from the ZIP is moved to the trash if unchanged
        here since the export, and a document deleted here is not created
        again if the ZIP has it unchanged (see not_recreated).
    :param fetch_left_out: Fetches files that the ZIP left out for their
        size, to be attached as if they were in the ZIP.
    :param allow_deletions: Delete also when a sync would delete a large
        part of the folder (see deletion_brake).
    :param merge_again: Paths that the last sync skipped: unchanged_since_base
        of the ZIP is not trusted for them, so they are merged again, and
        they are not deleted, as they were not the same at the last sync.
        The ZIP of a push lists those of the pushing side in its metadata.
    :param leave_alone: Paths of documents and folders that are neither
        imported nor deleted, with what is in the folders: those that the
        push of a sync skipped, so that the other side does not have them as
        they are here. Those that the ZIP has are listed in skipped.
    :param edits_since: The time after which a save of a document here was
        not in what the other side got; by default the start of the import.
        In a sync it is the time of the push.
    :param as_copy: Give all items new ids, also from another machine, so
        that a ZIP can be imported beside the items it came from; id
        references between the imported items are changed to the new ids.
    :param offers_copy: Whether the import was asked with the ZIP upload form,
        which has the option as_copy; the advice of an id collision depends on it.
    :param adopt: Give a document here the id of the same path in the ZIP,
        when they differ, instead of stopping (see zip_adopt). An official
        TIM refuses, as its ids are the right ones.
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
    edits_since = edits_since or get_current_time()
    # The modification time that the import gave each document it saved,
    # and the documents that were saved by others before the import.
    written: dict[int, datetime] = {}
    saved_before: set[int] = set()
    alone = {path.rstrip("/") for path in leave_alone or ()}

    def left_alone(path: str) -> bool:
        """Tell whether the import leaves an item alone (see leave_alone).

        :param path: Path of the item relative to the folder.
        :return: True if it or a folder that contains it is left alone.
        """
        return any(path == p or path.startswith(p + "/") for p in alone)

    # Another TIM names its folder as host/path; a ZIP of a person, such as
    # from tim_sync or an upload, has no name.
    sides = (
        MergeSides(
            folder_display_name(root.path),
            source_name,
            source=source_name.split("/", 1)[0],
        )
        if source_name
        else MergeSides(source="zip")
    )
    timer = StepTimer(f"ZIP import into {root.path}")
    try:
        files_manifest: dict[str, FileInfo] = {}
        zip_source: dict[str, Any] = {}
        bad_names: dict[str, dict[str, str]] = {}
        entries, metadata = read_zip(stream, files_manifest, zip_source, bad_names)
    except (zipfile.BadZipFile, NotImplementedError, RuntimeError) as e:
        raise RouteException(f"Cannot read ZIP archive: {e}") from e
    timer.step(f"read {len(entries)} entries")
    report_progress(_("Importing folders"))
    again = set(merge_again or ()) | set(zip_source.get("merge_again") or ())
    for path in again:
        metadata.get(path, {}).pop("unchanged_since_base", None)

    # Checked before anything is imported.
    exclude_re = compile_exclude(zip_source.get("exclude"))
    user = get_current_user_object()
    owner = user.get_personal_group()
    if owner is None:
        raise AccessDenied("A personal group is required to import documents.")
    if adopt and is_official(current_app.config.get("TIM_MACHINE_ID", -1)):
        raise RouteException(
            _(
                "This machine is an official TIM, so its ids are the right ones: it "
                "does not take the ids of another machine. Pull the folder from this "
                "machine on the other machine with the option Match the same paths by "
                "id, or push it from here with the same option."
            )
        )
    dirs: dict[str, ZipEntry | None] = {}
    docs: list[ZipEntry] = []
    attachments: list[Attachment] = []
    for entry in entries:
        if entry.directory:
            dirs[entry.path] = entry
        elif entry.data is not None:
            attachments.append(Attachment(entry.path, entry.data))
        else:
            docs.append(entry)
        parent_path = PurePosixPath(entry.path).parent
        while str(parent_path) != ".":
            dirs.setdefault(str(parent_path), None)
            parent_path = parent_path.parent
    # A new translation needs its original document first.
    docs.sort(key=lambda d: translation_parts(d.path) is not None)
    imported: list[str] = []
    created_documents: list[str] = []
    updated_documents: list[str] = []
    unchanged_documents: list[str] = []
    created_folders: list[str] = []
    skipped: list[dict[str, str]] = []
    # A folder with a bad name is told once, not for each file in it.
    file_skips = list({skip["path"]: skip for skip in bad_names.values()}.values())
    # Files that the manifest lists but the ZIP leaves out, because TIM has
    # them already.
    in_zip = {entry.path for entry in entries}
    upload_index = UploadIndex(root.path)
    for path, info in sorted(files_manifest.items()):
        if path in in_zip or path in bad_names:
            continue
        known = find_known_upload(root.path, path, info, user, upload_index)
        if known is None:
            file_skips.append(
                {
                    "path": path,
                    "reason": _(
                        "The file is not in the ZIP and TIM does not have it; push again."
                    ),
                }
            )
        else:
            attachments.append(Attachment(path, b"", info.sha1, known))
    left_out = zip_source.get("left_out_files") or []
    if fetch_left_out is not None:
        # Fetched before the documents are imported, because it may take
        # long: imported_at must not be much later than the import of the
        # documents, or edits made meanwhile would look like imported ones.
        wanted: dict[str, dict[str, Any]] = {}
        for item in left_out:
            path = item["path"]
            if (
                path not in in_zip
                and _valid_item_path(path, False)
                and type(item.get("id")) is int
            ):
                wanted.setdefault(path, item)
        # No transaction is kept open while fetching.
        db.session.commit()
        fetched, failed = fetch_left_out(list(wanted.values()))
        timer.step(f"fetched {len(fetched)} left-out files, {len(failed)} failed")
        attachments.extend(fetched)
        file_skips.extend(failed)
        tried = {a.path for a in fetched} | {item["path"] for item in failed}
        left_out = [item for item in left_out if item["path"] not in tried]
    marked: list[str] = []
    summary: dict[str, dict[str, int]] = {}
    partial: list[dict[str, str]] = []
    # Documents imported with the errors of their structure.
    structure_warnings: list[dict[str, Any]] = []
    rights_issues: list[dict[str, str]] = []
    not_recreated: list[str] = []
    blocked: set[str] = set()

    def tim_path_of(zip_path: str) -> str:
        """Give the TIM path of an item of the ZIP.

        :param zip_path: Path in the ZIP.
        :return: The TIM path.
        """
        return tim_item_path(root.path, zip_path)

    # With global ids, the items keep the ids of the other machine. The
    # collisions are found before anything is changed.
    kept_ids = (
        plan_kept_ids(
            root.path,
            [d.path for d in docs if translation_parts(d.path) is None],
            list(dirs),
            metadata,
            upload_index.document,
            tim_path_of,
            offers_copy,
            (lambda d: user.has_manage_access(d) is not None) if adopt else None,
            [
                (d.path, parts[1])
                for d in docs
                if (parts := translation_parts(d.path)) is not None
            ],
            is_translation_in,
        )
        if keeps_ids(zip_source, as_copy)
        else KeptIds()
    )
    adopted_documents = _adopt(root.path, kept_ids.adoptions, partial)
    if adopted_documents:
        # The index has the documents with their old ids.
        upload_index = UploadIndex(root.path)
    for path in sorted(dirs, key=lambda p: (p.count("/"), p)):
        if any(path.startswith(p + "/") for p in blocked):
            skipped.append({"path": path, "reason": _("Parent folder was skipped.")})
            blocked.add(path)
            continue
        target = join_location(root.path, path)
        parent = Folder.find_by_path(target.rsplit("/", 1)[0])
        existing = Folder.find_by_path(target)
        if existing:
            if not user.has_view_access(existing):
                skipped.append(
                    {"path": path, "reason": _("Missing view access to folder.")}
                )
                blocked.add(path)
                continue
        else:
            if parent is None or not user.can_write_to_folder(parent):
                skipped.append(
                    {"path": path, "reason": _("Missing edit access to parent folder.")}
                )
                blocked.add(path)
                continue
            if DocEntry.find_by_path(target):
                skipped.append(
                    {"path": path, "reason": _("A document exists at this path.")}
                )
                blocked.add(path)
                continue
            validate_item(target, BlockType.Folder)
            meta = metadata.get(path, {})
            existing = Folder.create(
                target,
                owner,
                title=meta.get("title"),
                creation_opts=FolderCreationOptions(
                    get_templates_rights_from_parent=False
                ),
                block_id=kept_ids.folders.get(path),
            )
            db.session.flush()
            block = existing.block
            assert block is not None
            directory_entry = dirs[path]
            if directory_entry is not None:
                block.modified = directory_entry.modified
            created = given_time(meta)
            if path in kept_ids.folders and created is not None:
                block.created = created
            rights_issues.extend(restore_zip_rights(existing, path, metadata, user))
            db.session.commit()
            imported.append(path + "/")
            created_folders.append(path)
    # The ZIP was exported from this folder, as in a sync. Then the
    # metadata tells which document of this folder each file came from.
    from_here = (
        isinstance(zip_source.get("folder"), str)
        and zip_source["folder"].strip("/") == root.path
    )
    timer.step(f"imported {len(dirs)} folders")
    moved_documents = apply_moves(kept_ids, tim_path_of)
    if moved_documents:
        # The index has the documents at their old paths.
        upload_index = UploadIndex(root.path)
    # The ZIP path that each document of this TIM was imported from.
    imported_from: dict[int, str] = {}
    for number, entry in enumerate(docs, 1):
        report_progress(
            _("Importing documents: %(done)s/%(total)s")
            % {"done": number, "total": len(docs)},
            count=True,
        )
        path = entry.path
        if any(path.startswith(p + "/") for p in blocked):
            skipped.append({"path": path, "reason": _("Parent folder was skipped.")})
            continue
        if left_alone(path):
            skipped.append(
                {
                    "path": path,
                    "reason": _(
                        "The push of this sync skipped this, so it was kept as "
                        "it is here."
                    ),
                }
            )
            continue
        target = tim_item_path(root.path, path)
        tr_parts = translation_parts(path)
        # The folder of the document, also for a translation of it.
        item_path = join_location(root.path, tr_parts[0] if tr_parts else path)
        parent = upload_index.folder(item_path.rsplit("/", 1)[0])
        doc = upload_index.document(target)
        if (
            tr_parts is not None
            and doc is not None
            and not is_translation_in(doc, tr_parts[1])
        ):
            # Without the translation, the path finds the original. The path
            # of a translation found is not compared, because it has the
            # path of the first alias of its document, which can be another.
            doc = None
        if entry.plain is not None:
            entry.content = plain_file_source(
                entry.plain, path.rsplit("/", 1)[-1], metadata.get(path, {}), doc
            )
            if entry.content is None:
                skipped.append(
                    {
                        "path": path,
                        "reason": _(
                            "TIM cannot keep the text of this file exactly as it "
                            "is, for example because of mixed line ends or "
                            "control characters."
                        ),
                    }
                )
                continue
        if doc is not None and imported_from.setdefault(doc.id, path) != path:
            # Two paths of the ZIP are paths of one document here, as when
            # the ZIP side has separate documents at them.
            skipped.append(
                {
                    "path": path,
                    "reason": _(
                        "Here this is another path of the document at "
                        "%(other)s, which was imported already; not imported "
                        "again."
                    )
                    % {"other": imported_from[doc.id]},
                    "url": doc.url_relative,
                }
            )
            continue
        if doc is None and (parent is None or not user.can_write_to_folder(parent)):
            skipped.append(
                {"path": path, "reason": _("Missing edit access to parent folder.")}
            )
            continue
        item_meta = metadata.get(path, {})
        # A document here counts as changed, because it is not known yet
        # whether it is: a merge gives the same result if it is not.
        here = side_state(doc is not None, False, False)
        same_in_zip = not force and _same_in_zip(
            item_meta, entry.content, doc is not None, base_time, sync_deletions
        )
        action = decide(True, here, 1) if same_in_zip else None
        if action is Action.NOT_RECREATED:
            not_recreated.append(path)
            continue
        if doc is not None and not user.has_edit_access(doc):
            if action is Action.KEEP:
                # Nothing to import, so the missing access does not matter,
                # and a pull after this may update the file.
                unchanged_documents.append(path)
                continue
            skipped.append(
                {"path": path, "reason": _("Missing edit access to document.")}
            )
            continue
        exported = _exported_from_here(metadata.get(path, {})) if from_here else None
        if (
            doc is not None
            and not force
            and exported is not None
            and exported.doc_id != doc.id
        ):
            # The file came from a document that was deleted or moved
            # away, and another document is at the path now. Merging them
            # would keep both texts, as they have no blocks in common.
            skipped.append(
                {
                    "path": path,
                    "reason": _(
                        "The file was fetched from another document than the one "
                        "now at this path in TIM. Pull first, or push with --force."
                    ),
                }
            )
            continue
        if doc is None and Folder.find_by_path(target):
            skipped.append({"path": path, "reason": _("A folder exists at this path.")})
            continue
        assert entry.content is not None and entry.modified is not None
        if doc is not None and action is Action.KEEP:
            # The ZIP side has not changed the text since the last sync, so a
            # merge would give the text here; it is not read or merged.
            if _modified_utc(doc) > edits_since:
                saved_before.add(doc.id)
            title = item_meta.get("title")
            # The language is not in the text, so it is kept here too.
            language_changed = (
                translation_parts(path) is None
                and isinstance(doc, DocEntry)
                and keep_zip_language(doc, item_meta.get("lang"))
            )
            title_changed = (
                title is not None
                and doc.title != title
                and entry.modified > _modified_utc(doc)
            )
            if title_changed:
                doc.title = title
            if title_changed or language_changed:
                db.session.commit()
                updated_documents.append(path)
            else:
                unchanged_documents.append(path)
            imported.append(path)
            continue
        try:
            parser = DocumentParser(entry.content)
            blocks = parser.get_blocks()
            without_id = [i for i, p in enumerate(blocks) if not p.get("id")]
            parser.add_missing_attributes()  # type: ignore[no-untyped-call]
            source_issues = check_structure(parser)
            is_new = doc is None
            if is_new and tr_parts is not None:
                doc = create_zip_translation(
                    item_path,
                    tr_parts[1],
                    metadata.get(path, {}).get("title"),
                    user,
                    kept_ids.translations.get(path),
                )
                created = given_time(metadata.get(path))
                if path in kept_ids.translations and created is not None:
                    doc.block.created = created
            elif is_new:
                validate_item(target, BlockType.Document)
                doc = DocEntry.create(
                    target,
                    owner,
                    # Without a title in the metadata, the title is the file name.
                    # The extension .md is left out of the title only: the name
                    # keeps it, and URLs work without it (find_by_url_path).
                    title=metadata.get(path, {}).get("title")
                    or path.rsplit("/", 1)[-1].removesuffix(".md"),
                    block_id=kept_ids.documents.get(path),
                )
                created = given_time(metadata.get(path))
                if path in kept_ids.documents and created is not None:
                    # The same document as in the other TIM, so created then.
                    doc.block.created = created
                db.session.flush()
                rights_issues.extend(restore_zip_rights(doc, path, metadata, user))
            assert doc is not None
            if tr_parts is None and isinstance(doc, DocEntry):
                keep_zip_language(doc, metadata.get(path, {}).get("lang"))
            document = doc.document_as_current_user
            document.preload_option = PreloadOption.all
            original = document.export_markdown()
            incoming: str = entry.content
            if not is_new:
                kept = keep_reference_forms(incoming, document, doc.location)
                if kept != incoming:
                    entry.content = incoming = kept
                    parser = DocumentParser(kept)
                    blocks = parser.get_blocks()
                    without_id = [i for i, p in enumerate(blocks) if not p.get("id")]
                    parser.add_missing_attributes()  # type: ignore[no-untyped-call]
            paired = (
                0
                if is_new
                else pair_unchanged_paragraphs(
                    blocks, without_id, document.get_paragraphs()
                )
            )
            stable_ids = paired == len(without_id)
            old_modified = _modified_utc(doc)
            if not is_new and old_modified > edits_since:
                saved_before.add(doc.id)
            if is_new or force:
                base_blocks = None
            elif base_time is not None:
                base_blocks = get_base_blocks(doc.id, base_time) or None
            else:
                base_blocks = get_zip_base_blocks(doc, metadata.get(path, {}))
            action = decide(base_blocks is not None, here, 2, force)
            older = (
                action is Action.MERGE_WITHOUT_BASE
                and original != incoming
                and entry.modified < old_modified
            )
            if older and not stable_ids:
                skipped.append(
                    {
                        "path": path,
                        "reason": _(
                            "ZIP is older and contains blocks without IDs; cannot safely import additions."
                        ),
                        "url": doc.url_relative,
                    }
                )
                continue
            # Another write (a push or the block editor) may change the
            # document while it is merged here. Then the merge is done again
            # from the new TIM content, so that write is kept or marked.
            for attempt in range(MAX_MERGE_ATTEMPTS):
                if attempt:
                    document.clear_mem_cache()
                    original = document.export_markdown()
                read_version = document.get_version()
                pars = get_pars_from_editor_text(
                    document,
                    incoming,
                    break_on_elements=True,
                    skip_access_check=True,
                )
                old_pars = document.get_paragraphs()
                for par in old_pars:
                    verify_par_edit_access(par)
                # A reference that the document has already is not checked,
                # so that a reference made by someone else does not stop the
                # import.
                verify_reference_access(
                    document,
                    pars,
                    {str(p.get_attr("rd")) for p in old_pars if p.get_attr("rd")},
                )
                has_merge_issues = False
                merge_summary: dict[str, int] | None = None
                if force:
                    content = DocumentWriter(parser.get_blocks()).get_text()  # type: ignore[no-untyped-call]
                elif action is Action.MERGE and base_blocks is not None:
                    # Same document exported from this TIM: real 3-way merge.
                    # Deletions follow MERGE_TABLE, so delete_missing is not applied.
                    (
                        content,
                        has_merge_issues,
                        merge_summary,
                    ) = _merge_incoming_paragraphs(
                        blocks, old_pars, False, base_blocks, sides
                    )
                elif older:
                    content, _marked = add_new_paragraphs(blocks, old_pars, sides)
                else:
                    content, _marked = preserve_missing_paragraphs(
                        blocks, old_pars, delete_missing, sides
                    )
                merged_parser = DocumentParser(content)
                content_issues = check_structure(
                    merged_parser, merged=True, allowed=source_issues
                )
                # Without the conflict class, conflict lines are text.
                broken = broken_notes_error(
                    [
                        str(b.get("md") or "")
                        for b in merged_parser.get_blocks()
                        if has_conflict_class((b.get("attrs") or {}).get("classes"))
                    ]
                )
                if broken:
                    raise ValidationException(broken)
                if Document(doc.id).get_version() == read_version:
                    break
            else:
                raise TimDbException(
                    "The document changed in TIM during the import; try again."
                )
        except (AccessDenied, ValidationException, TimDbException) as e:
            db.session.rollback()
            if isinstance(e, StructureIssues):
                skipped.append(structure_skip(path, e, zip_source))
            else:
                skipped.append({"path": path, "reason": str(e)})
            continue
        # The errors that came with the document are not refused here either.
        _old, _new, result = document.update(
            content, original, strict_validation=not content_issues
        )
        drop_resolved_conflict_classes(document)
        check_and_rename_pluginnamehere(pars, document)
        synchronize_translations(doc, result)
        title = metadata.get(path, {}).get("title")
        title_changed = (
            not is_new
            and title is not None
            and (force or entry.modified > old_modified)
            and doc.title != title
        )
        if title_changed:
            doc.title = title
        if is_new or not result.empty:
            doc.block.modified = (
                entry.modified if is_new else max(old_modified, entry.modified)
            )
        db.session.commit()
        if doc.block.modified is not None:
            written[doc.id] = doc.block.modified
        imported.append(path)
        if content_issues:
            structure_warnings.append(
                structure_warning(path, content_issues, doc.url_relative, zip_source)
            )
        if older:
            partial.append(
                {
                    "path": path,
                    "url": doc.url_relative,
                    "reason": _(
                        "ZIP is older; only new blocks were imported. Existing blocks were not modified or removed."
                    ),
                }
            )
        if is_new:
            created_documents.append(path)
        elif not result.empty or title_changed:
            updated_documents.append(path)
        else:
            unchanged_documents.append(path)
        # A block may differ only in how TIM writes it, as an id in the
        # Markdown of a heading; it is counted only if the document changed.
        if (
            merge_summary is not None
            and any(merge_summary.values())
            and not result.empty
        ):
            summary[path] = merge_summary
        if has_merge_issues or any(
            p.get("attrs", {}).get(MISSING_PAR_ATTR) for p in merged_parser.get_blocks()
        ):
            marked.append(path)
    file_skips.extend(_left_out_file_notes(left_out))
    added_aliases = add_listed_aliases(root, docs, metadata, imported, user, skipped)
    timer.step(
        f"imported {len(docs)} documents, added {len(added_aliases)} other paths"
    )
    file_skips.extend(
        _unavailable_file_notes(zip_source.get("unavailable_files") or [])
    )
    conflicts = zip_source.get("file_conflicts") or []
    file_skips.extend(_file_conflict_notes(conflicts))
    report_progress(_("Attaching files"))
    files = attach_files(
        root.path,
        attachments,
        {e.path for e in docs},
        set(imported),
        set(created_documents) | set(updated_documents),
        user,
        owner,
        {(c["path"], c["document"]) for c in conflicts if c.get("document")},
        upload_index,
        exclude_re,
        (
            kept_files(zip_source.get("attachments"))
            if keeps_ids(zip_source, as_copy)
            else (
                files_here(
                    kept_files(zip_source.get("attachments")),
                    {a.path: a.sha1 for a in attachments},
                )
                if not as_copy and comes_back(zip_source, root.path)
                else None
            )
        ),
    )
    db.session.commit()
    if not keeps_ids(zip_source, as_copy):
        files["attached"].extend(
            _link_shared_files(root.path, zip_source, set(imported), files["ids"], user)
        )
        db.session.commit()
    remapped_documents = _refer_to_new_ids(
        root.path,
        docs,
        dirs,
        metadata,
        zip_source,
        set(imported),
        files["ids"],
        partial,
    )
    timer.step(
        f"attached {len(files['attached'])} files of {len(attachments)}, "
        f"{len(files['unchanged'])} unchanged"
    )
    file_skips.extend(files["skipped"])
    # Marked, so that a skipped file does not stop saving the sync state.
    skipped.extend({**item, "kind": "file"} for item in file_skips)
    deleted: list[str] = []
    keep = set(dirs) | {entry.path for entry in docs} | files["documents"]
    # Skipped at the last sync, so maybe never on the other side.
    keep |= {path.rstrip("/") for path in again}
    if alone:
        root_prefix = root.path + "/"
        local_paths = [
            local_doc.path[len(root_prefix) :]
            for local_doc in root.get_all_documents(include_subdirs=True)
        ]
        keep |= alone | {path for path in local_paths if left_alone(path)}
    # The other paths of the documents are not documents of the ZIP.
    keep |= {
        path
        for entry in docs
        for path, _public in listed_aliases(metadata.get(entry.path, {}))
    }
    in_zip = {entry.path for entry in docs}
    braked = False
    report_progress(_("Checking what was deleted on the other side"))
    if (force or base_time is not None) and may_lack_documents(
        zip_source, root.path, user
    ):
        braked = True
        reason = _(
            "Not deleted: the other side left out items that its user may not "
            "copy, so this may still be there."
        )
        # As by deletion_brake, not saved as skipped in the sync state.
        skipped.extend(
            {"path": path, "reason": reason, "kind": "braked"}
            for path in _delete_items_missing_from_zip(
                root,
                keep,
                user,
                [],
                None if force else base_time,
                exclude_re,
                dry_run=True,
            )
        )
    if (
        not braked
        and not force
        and not allow_deletions
        and (base_time or sync_deletions)
    ):
        # Skips of the trial run would be reported twice.
        planned: set[str] = set()
        if base_time is not None:
            planned.update(
                _delete_items_missing_from_zip(
                    root, keep, user, [], base_time, exclude_re, dry_run=True
                )
            )
        if sync_deletions:
            planned.update(
                delete_documents_deleted_in_zip(
                    root, metadata, in_zip, user, [], exclude_re, dry_run=True
                )
            )
        braked = deletion_brake(root, sorted(planned), skipped)
    if not braked and (force or base_time is not None):
        deleted = _delete_items_missing_from_zip(
            root,
            keep,
            user,
            skipped,
            None if force else base_time,
            exclude_re,
        )
    if not braked and sync_deletions and not force:
        deleted += delete_documents_deleted_in_zip(
            root, metadata, in_zip, user, skipped, exclude_re
        )
    timer.done(
        f"{len(created_documents)} created, {len(updated_documents)} updated, "
        f"{len(unchanged_documents)} unchanged, {len(deleted)} deleted"
    )
    owners = [
        {
            "path": path,
            "owners": [
                r["group"] for r in item["rights"] if r["type"] == AccessType.owner
            ],
        }
        for path, item in metadata.items()
        if item.get("rights") is not None
    ]
    return {
        "imported": imported,
        "created_documents": created_documents,
        "updated_documents": updated_documents,
        "unchanged_documents": unchanged_documents,
        "created_folders": created_folders,
        "moved_documents": moved_documents,
        "adopted_documents": adopted_documents,
        "remapped_documents": remapped_documents,
        "added_aliases": added_aliases,
        "attached_files": files["attached"],
        "unchanged_files": files["unchanged"],
        "missing_files": files["missing"],
        "deleted": deleted,
        "not_recreated": not_recreated,
        "skipped": skipped,
        "marked": marked,
        "summary": summary,
        "partial": partial,
        "structure_warnings": structure_warnings,
        "rights_issues": rights_issues,
        "source_owners": owners,
        "exported_at": _earliest_export_time(metadata),
        "imported_at": get_current_time().isoformat(),
        "edited_meanwhile": sorted(
            {
                path
                for path, doc_id, modified in modified_since(root, edits_since)
                if doc_id in saved_before or written.get(doc_id) != modified
            }
        ),
    }
