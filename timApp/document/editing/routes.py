"""Routes for editing a document."""

import os
import re
import tempfile
import zipfile
import dataclasses
import json
from dataclasses import field
from typing import Any, Callable, TypeVar

from flask_babel import gettext as _
from flask import Blueprint, render_template
from flask import current_app
from flask import request
from pypandoc import convert_file

from timApp.admin.associate_old_uploads import upload_regexes
from timApp.auth.accesshelper import (
    verify_access,
    verify_edit_access,
    verify_view_access,
    get_doc_or_abort,
    verify_teacher_access,
    verify_manage_access,
    verify_ownership,
    verify_seeanswers_access,
    has_edit_access,
    verify_route_access,
    verify_logged_in,
    verify_copy_access,
)

from timApp.auth.get_user_rights_for_item import get_user_rights_for_item
from timApp.auth.sessioninfo import (
    get_current_user_object,
    logged_in,
    get_current_user_group,
    user_context_with_logged_in,
)
from timApp.bookmark.bookmarks import LAST_EDITED_GROUP
from timApp.document.docentry import DocEntry, create_document_and_block
from timApp.document.docinfo import DocInfo
from timApp.document.docparagraph import DocParagraph
from timApp.document.docsettings import DocSettings
from timApp.document.editing.documenteditresult import DocumentEditResult
from timApp.document.editing.editrequest import get_pars_from_editor_text, EditRequest
from timApp.document.editing.globalparid import GlobalParId
from timApp.document.editing.proofread import proofread_pars, process_spelling_errors
from timApp.document.exceptions import ValidationException, ValidationWarning
from timApp.document.hide_names import is_hide_names
from timApp.document.post_process import post_process_pars, should_hide_readmarks
from timApp.document.preloadoption import PreloadOption
from timApp.document.prepared_par import PreparedPar
from timApp.document.renameids import (
    check_and_rename_pluginnamehere,
    check_duplicates,
    abort_if_duplicate_ids,
    check_and_rename_new_name,
)
from timApp.document.translation.synchronize_translations import (
    synchronize_translations,
)
from timApp.document.translation.translation import Translation
from timApp.document.validationresult import DoValidation, list_to_html
from timApp.document.version import Version
from timApp.document.version_blocks import get_version_blocks
from timApp.document.block_merge import same_contents
from timApp.document.conflict_notes import (
    CONFLICT_CLASS,
    NEW_CONFLICT_CLASS,
    START_MARKER,
    has_conflict_class,
    has_conflict_notes,
)
from timApp.document.in_block_conflicts import (
    broken_notes_error,
    drop_resolved_conflict_classes,
)
from timApp.document.block_merge_warnings import CONFLICT_ATTR, MergeSides
from timApp.document.document import Document, MISSING_AREA_END_PAR_ID
from timApp.document.documentparseroptions import DocumentParserOptions
from timApp.document.documentwriter import DocumentWriter
from timApp.document.documentparser import DocumentParser
from timApp.document.viewcontext import ViewRoute, ViewContext, default_view_ctx
from timApp.document.yamlblock import YamlBlock
from timApp.item.block import BlockType
from timApp.item.copy_rights import copy_rights
from timApp.item.validation import validate_uploaded_document_content
from timApp.markdown.markdownconverter import md_to_html
from timApp.notification.notification import NotificationType
from timApp.notification.notify import notify_doc_watchers
from timApp.plugin.plugin import Plugin
from timApp.plugin.qst.qst import question_convert_js_to_yaml
from timApp.plugin.save_plugin import save_plugin
from timApp.readmark.readings import mark_read

# from timApp.timdb.dbaccess import get_timdb
from timApp.timdb.exceptions import TimDbException
from timApp.timdb.sqa import db
from timApp.upload.upload import save_file_and_grant_access
from timApp.upload.uploadedfile import (
    is_script_safe_mimetype,
    ALLOWED_DOC_IMPORT_EXT_MIMETYPES,
    UploadedFile,
)
from timApp.util.flask.requesthelper import (
    verify_json_params,
    use_model,
    RouteException,
    NotExist,
)
from timApp.util.flask.responsehelper import json_response, ok_response, Response
from timApp.util.utils import (
    get_error_html,
    strip_not_allowed,
    get_g_errors,
    clear_g_errors,
    add_g_error,
)
from timApp.util.utils import temp_folder_path
from tim_common.marshmallow_dataclass import dataclass

edit_page = Blueprint("edit_page", __name__, url_prefix="")  # TODO: Better URL prefix.


def parse_editor_version(value: Any) -> Version | None:
    """Parse the document version that an editor loaded.

    :param value: A changelog entry with "ver", or a [major, minor] list.
    :return: The version, or None if it is missing or invalid.
    """
    if isinstance(value, dict):
        value = value.get("ver")
    if (
        isinstance(value, (list, tuple))
        and len(value) == 2
        and all(isinstance(v, int) and not isinstance(v, bool) for v in value)
    ):
        return value[0], value[1]
    return None


def editor_sides() -> MergeSides:
    """Return the side names of merges of editor saves, in the user's language."""
    return MergeSides(
        here_text=_("the saved document"),
        there_text=_("your editor"),
        there_first=True,
    )


def merge_editor_text(
    doc: Document, content: str, base_version: Version
) -> tuple[str, str, str, bool] | None:
    """Merge an editor's full text with changes saved after it was loaded.

    The 3-way merge is the same as in ZIP import: Base is the loaded version,
    TIM is the saved document and Incoming is the editor text. Conflicts get
    red TODO markers instead of losing either change.

    :param doc: Document to save.
    :param content: Full text from the editor.
    :param base_version: Version that the editor loaded.
    :return: Merged text, the saved text it was merged with, the loaded
        version's text and whether conflicts were marked; or None if the
        loaded version is not found.
        With conflicts the caller does not save, but returns the merged text
        to the editor for the user to resolve.
    """
    from timApp.item.zip_import import MAX_MERGE_ATTEMPTS, _merge_incoming_paragraphs

    base_blocks = get_version_blocks(doc.doc_id, base_version)
    if not base_blocks:
        return None
    parser = DocumentParser(content)
    blocks = parser.get_blocks()
    parser.add_missing_attributes()
    sides = editor_sides()
    for attempt in range(MAX_MERGE_ATTEMPTS):
        if attempt:
            doc.clear_mem_cache()
        read_version = doc.get_version()
        saved = doc.export_markdown()
        merged, has_issues, _summary = _merge_incoming_paragraphs(
            blocks, doc.get_paragraphs(), base_blocks, sides
        )
        if Document(doc.doc_id).get_version() == read_version:
            merged = mark_new_conflicts(merged, doc)
            return merged, saved, blocks_text(base_blocks), has_issues
    raise RouteException(_("The document changed during the save; try again."))


def one_block_editor_text(text: str, par_id: str) -> str:
    """Write a merged text in the form that the editor of one block uses.

    The editor of one block gets its block without its ID and without an
    atom fence, as getBlock exports one paragraph, and its save does not
    split the first block at headings. The save gives the first block the
    ID of the edited block anyway. Other blocks keep their IDs, so that
    they are not split into the first block.

    :param text: Merged text in the form of a whole document.
    :param par_id: ID of the edited block.
    :return: The text for the editor, or text if its first block is not par_id.
    """
    blocks = DocumentParser(text).get_blocks()
    if not blocks or blocks[0].get("id") != par_id:
        return text
    first = DocumentWriter([blocks[0]], export_ids=False).get_text(
        DocumentParserOptions.single_paragraph()
    )
    rest = DocumentWriter(blocks[1:]).get_text()
    return (first.strip("\n") + "\n" + rest).strip("\n")


def blocks_text(blocks: list[dict[str, Any]]) -> str:
    """Write blocks as an editor text, without their hashes.

    :param blocks: Block dictionaries, as for merging.
    :return: The text as the manage page shows a document.
    """
    return DocumentWriter(
        [{k: v for k, v in b.items() if k not in ("t", "expected_t")} for b in blocks]
    ).get_text()


def same_editor_text(first: str, second: str) -> bool:
    """Return whether two editor texts have the same blocks, ignoring IDs.

    :param first: Editor text.
    :param second: Editor text.
    :return: True if the blocks have the same Markdown and attributes.
    """
    return same_contents(
        DocumentParser(first).get_blocks(), DocumentParser(second).get_blocks()
    )


def _is_note_block(block: dict[str, Any]) -> bool:
    """Return whether a block has conflict notes or is a note about a block."""
    from timApp.item.zip_import import MISSING_PAR_ATTR

    attrs = block.get("attrs") or {}
    return (
        has_conflict_notes(str(block.get("md") or ""))
        or bool(attrs.get(CONFLICT_ATTR))
        or bool(attrs.get(MISSING_PAR_ATTR))
    )


def mark_new_conflicts(text: str, doc: Document) -> str:
    """Give the notes that a merge returns to an editor the new conflict class.

    A note that the document already has as such stays as it is: it was
    saved earlier, for example by a ZIP import, and may be saved again.

    :param text: Merged text in the form of a whole document.
    :param doc: Document that the text was merged with.
    :return: The text with the new conflict class on its new notes.
    """
    saved = {p.get_id(): _block_dict(p) for p in doc.get_paragraphs()}
    blocks = DocumentParser(text).get_blocks()
    changed = False
    for block in blocks:
        if not _is_note_block(block):
            continue
        old = saved.get(str(block.get("id")))
        if old is not None and same_contents([block], [old]):
            continue
        # The other conflict classes, such as the source of the conflict,
        # stay.
        attrs = dict(block.get("attrs") or {})
        attrs["classes"] = [
            *(
                c
                for c in attrs.get("classes") or []
                if c not in (CONFLICT_CLASS, NEW_CONFLICT_CLASS)
            ),
            NEW_CONFLICT_CLASS,
        ]
        block["attrs"] = attrs
        changed = True
    return DocumentWriter(blocks).get_text() if changed else text


def abort_if_new_merge_notes(editor_pars: list[DocParagraph]) -> None:
    """Refuse a save that has new conflicts or broken conflict lines.

    A merge of the editor text returns its conflicts to the editor with the
    new conflict class, for a person to resolve, so they are not saved.
    Conflicts saved earlier, such as by a ZIP import, may stay until someone
    resolves them, and a person may change a new conflict to such a one.

    :param editor_pars: Blocks of the editor text.
    """
    # Without the conflict class, conflict lines are text like any other.
    broken = broken_notes_error(
        [p.md for p in editor_pars if has_conflict_class(p.classes)]
    )
    if broken:
        raise RouteException(broken)
    # A block whose notes were deleted is resolved, and the save drops its
    # class.
    new_notes = [
        p
        for p in editor_pars
        if p.has_class(NEW_CONFLICT_CLASS) and _is_note_block(_block_dict(p))
    ]
    if new_notes:
        # The first line of the note, because the block may be new, as when
        # an example of a guide ends a code fence too early, and its ID is
        # then found nowhere.
        lines = new_notes[0].md.split("\n")
        line = next((l for l in lines if l.startswith(START_MARKER)), lines[0])
        raise RouteException(
            _(
                "The text has unresolved notes, starting at \u201c%(line)s\u201d. "
                "Combine the changes and delete the notes before saving. If the "
                "notes are an example in a code fence, make the outer fence "
                "longer than the inner ones, for example ````` around ```."
            )
            % {"line": line[:60]}
        )


def _block_dict(par: DocParagraph) -> dict[str, Any]:
    """Return a block dictionary of a paragraph for merging."""
    return {
        "id": par.get_id(),
        "md": par.get_markdown(),
        "attrs": dict(par.get_attrs()),
        "t": par.get_hash(),
    }


def _section_blocks(
    blocks: list[dict[str, Any]], first_id: str, last_id: str
) -> list[dict[str, Any]] | None:
    """Return the blocks from first_id to last_id, or None if either is missing."""
    ids = [b["id"] for b in blocks]
    if first_id not in ids:
        return None
    start = ids.index(first_id)
    if last_id == MISSING_AREA_END_PAR_ID:
        return blocks[start:]
    if last_id not in ids[start:]:
        return None
    return blocks[start : ids.index(last_id, start) + 1]


def _block_title(block: dict[str, Any]) -> str:
    """Return a short plain-text description of a block for dialogs."""
    for line in str(block.get("md") or "").splitlines():
        line = line.strip().lstrip("#").strip()
        if line:
            return line if len(line) <= 60 else line[:57] + "..."
    return str(block.get("id"))


T = TypeVar("T")


def moved_out_ids(
    doc: Document,
    editor_pars: list[DocParagraph],
    first_id: str,
    last_id: str,
    opened_version: Version | None,
) -> list[str]:
    """Return the blocks of an area editor that others moved out of the area.

    Such a block was in the area when the editor was opened and is in the
    editor text, but it is now elsewhere in the document. Its changes are
    saved where it is, not in the area, which would make a copy of it. A
    block with the ID of a block that was never in the area is not one of
    them, so that text pasted with IDs does not change blocks elsewhere.

    :param doc: Document to save.
    :param editor_pars: Blocks of the editor text.
    :param first_id: ID of the first block of the area.
    :param last_id: ID of the last block of the area.
    :param opened_version: Version when the editor was opened.
    :return: IDs of the blocks in the order of the editor text.
    """
    if opened_version is None:
        return []
    opened = _section_blocks(
        get_version_blocks(doc.doc_id, opened_version), first_id, last_id
    )
    try:
        current = {p.get_id() for p in doc.get_section(first_id, last_id)}
    except TimDbException:
        return []
    if not opened:
        return []
    opened_ids = {b["id"] for b in opened}
    elsewhere = set(doc.get_par_ids()) - current
    return [
        p.get_id()
        for p in editor_pars
        if p.get_id() in opened_ids and p.get_id() in elsewhere
    ]


def _in_editor_order(
    items: list[T],
    extra: dict[str, T],
    editor_ids: list[str],
    id_of: Callable[[T], str],
) -> list[T]:
    """Insert items to a list of blocks where the editor text has them.

    Each extra item goes after the nearest block before it in the editor
    text that the list has, or first if there is none.

    :param items: Blocks of an area.
    :param extra: Blocks to insert, by ID.
    :param editor_ids: IDs of the blocks of the editor text.
    :param id_of: Function that gives the ID of an item.
    :return: The blocks with the extra ones inserted.
    """
    result = list(items)
    for i, block_id in enumerate(editor_ids):
        if block_id not in extra:
            continue
        ids = [id_of(b) for b in result]
        at = 0
        for previous in reversed(editor_ids[:i]):
            if previous in ids:
                at = ids.index(previous) + 1
                break
        result.insert(at, extra[block_id])
    return result


@dataclasses.dataclass
class SectionMerge:
    """Result of merging a block editor save with changes saved meanwhile."""

    # Blocks to save, as editor text, or None when there is nothing to merge.
    text: str | None = None
    has_conflicts: bool = False
    # Blocks that the save would delete although the editor never showed them.
    unseen_deleted: list[str] = dataclasses.field(default_factory=list)
    # Blocks that others moved out of the area; they stay where they were
    # moved, although the merged area no longer has them.
    moved_out: list[str] = dataclasses.field(default_factory=list)
    # The area as the editor loaded it and as others saved it, for showing
    # whose each line of the text is; None when nothing was merged.
    base_text: str | None = None
    theirs_text: str | None = None


@dataclasses.dataclass
class MergedBlocks:
    """Blocks of a block editor save merged with changes saved meanwhile."""

    pars: list[DocParagraph]
    # The area as the editor loaded it and as others saved it.
    review: dict[str, str]


def merge_editor_section(
    doc: Document,
    editor_pars: list[DocParagraph],
    current_pars: list[DocParagraph],
    first_id: str,
    last_id: str,
    base_version: Version | None,
    opened_version: Version | None,
    hidden_id: str | None = None,
    moved: list[str] | None = None,
) -> SectionMerge:
    """Merge a block editor save with changes saved after the editor opened.

    Only the edited block or area is compared: if it is the same as in the
    version the editor loaded, the save is done as before, whatever changed
    elsewhere. Otherwise the 3-way merge of ZIP import is done for the area.

    Blocks that someone else added or moved into the area after the editor
    opened are not deleted without confirmation, because the user may not
    know them.

    :param doc: Document to save.
    :param editor_pars: Blocks of the editor text.
    :param current_pars: Blocks of the area in the document now.
    :param first_id: ID of the first block of the area.
    :param last_id: ID of the last block of the area.
    :param base_version: Version that the editor text is based on.
    :param opened_version: Version when the editor was opened.
    :param hidden_id: ID of the block of a one-block editor, which the
        editor does not show, or None.
    :param moved: Blocks of the editor text that others moved out of the
        area (see moved_out_ids). They are merged as if they were where the
        editor text has them, and the save puts them where they are.
    :return: The merge result.
    """
    from timApp.item.zip_import import _merge_incoming_paragraphs

    result = SectionMerge()
    moved_set = set(moved or [])
    editor_ids = [p.get_id() for p in editor_pars]
    if moved_set:
        current_pars = _in_editor_order(
            current_pars,
            {i: doc.get_paragraph(i) for i in moved_set},
            editor_ids,
            lambda p: p.get_id(),
        )
    current = [_block_dict(p) for p in current_pars]
    final_ids = editor_ids
    outside: set[str] = set()
    if base_version is not None and base_version != doc.get_version():
        base_all = get_version_blocks(doc.doc_id, base_version)
        base = _section_blocks(base_all, first_id, last_id)
        if base is not None:
            # A block moved out of the area is still elsewhere in the
            # document, so it is not restored here.
            outside = set(doc.get_par_ids()) - {b["id"] for b in current}
            result.moved_out = [
                _block_title(b)
                for b in base
                if b["id"] in outside or b["id"] in moved_set
            ]
            base_ids = {b["id"] for b in base}
            base = _in_editor_order(
                base,
                {
                    b["id"]: b
                    for b in base_all
                    if b["id"] in moved_set and b["id"] not in base_ids
                },
                editor_ids,
                lambda b: str(b["id"]),
            )
        same = base is not None and [(b["id"], b["t"]) for b in base] == [
            (b["id"], b["t"]) for b in current
        ]
        if base is not None and not same:
            sides = dataclasses.replace(editor_sides(), hidden_id=hidden_id)
            text, has_issues, _summary = _merge_incoming_paragraphs(
                [_block_dict(p) for p in editor_pars], current_pars, base, sides
            )
            parsed = DocumentParser(text).get_blocks()
            if any(b.get("id") in outside for b in parsed):
                has_issues = True
            result.text = mark_new_conflicts(text, doc)
            result.has_conflicts = has_issues
            result.base_text = blocks_text(base)
            result.theirs_text = blocks_text(current)
            final_ids = [str(b.get("id")) for b in parsed]
    if opened_version is not None and opened_version != base_version:
        opened = _section_blocks(
            get_version_blocks(doc.doc_id, opened_version), first_id, last_id
        )
        seen = {b["id"] for b in opened or []}
        kept = set(final_ids)
        result.unseen_deleted = [
            _block_title(b)
            for b in current
            if b["id"] not in kept and b["id"] not in seen
        ]
    return result


@edit_page.post("/update/<int:doc_id>")
def update_document(doc_id):
    """Route for updating a document as a whole.

    :param doc_id: The id of the document to be modified.
    :return: A JSON object containing the versions of the document.

    """
    # timdb = get_timdb()
    docinfo = get_doc_or_abort(doc_id)
    verify_edit_access(docinfo)
    base_version: Version | None = None
    if "file" in request.files:
        file = request.files["file"]
        content = validate_uploaded_document_content(file)
        original = request.form["original"]
        strict_validation = not request.form.get("ignore_warnings", False)
    elif "template_name" in request.get_json():
        template = DocEntry.find_by_path(request.get_json()["template_name"])
        if not template:
            raise NotExist("Template not found")
        original_doc = template.src_doc
        assert isinstance(original_doc, DocEntry)
        return import_template(docinfo, template)
    else:
        request_json = request.get_json()
        if "fulltext" not in request_json:
            raise RouteException("Malformed request - fulltext missing.")
        content = request_json["fulltext"]
        original = request_json["original"]
        strict_validation = not request_json.get("ignore_warnings", False)
        base_version = parse_editor_version(request_json.get("version"))

    if original is None:
        raise RouteException("Missing parameter: original")
    if content is None:
        return json_response({"message": "Failed to convert the file to UTF-8."}, 400)
    doc = docinfo.document_as_current_user
    doc.preload_option = PreloadOption.all
    ver_before = doc.get_version()
    merged = False
    has_conflicts = False
    try:
        if base_version is not None and base_version != ver_before:
            # Someone else saved the document after the editor loaded it.
            merge = merge_editor_text(doc, content, base_version)
            if merge is not None:
                merged_text, original, base_text, has_conflicts = merge
                merged = True
                if has_conflicts or not same_editor_text(merged_text, content):
                    # A person is present, so they resolve the conflicts or
                    # review the merge in the editor before anything is saved.
                    return json_response(
                        {
                            "versions": doc.get_changelog(),
                            "fulltext": original,
                            "editor_text": merged_text,
                            # For showing whose each line of the text is.
                            "base_text": base_text,
                            "duplicates": [],
                            "merged": True,
                            "conflicts": has_conflicts,
                            "saved": False,
                        }
                    )
        # To verify view rights for possible referenced paragraphs, we call this first:
        editor_pars = get_pars_from_editor_text(
            doc, content, break_on_elements=True, skip_access_check=True
        )
        abort_if_new_merge_notes(editor_pars)

        # TODO: Access check should be more fine-grained. Should only check pars that were actually edited.
        for p in doc.get_paragraphs():
            verify_par_edit_access(p)

        _, _, edit_result = doc.update(content, original, strict_validation)
        drop_resolved_conflict_classes(doc)
        check_and_rename_pluginnamehere(editor_pars, doc)
        """
        old_pars = doc.get_paragraphs()
        for op, ep in zip(old_pars, editor_pars):
            if ep.get_attr("taskId") and op.get_attr("taskId"):
                if ep.get_attr("taskId") != op.get_attr("taskId"):
                    p = doc.modify_paragraph(
                        par_id=op.get_id(),
                        new_text=op.get_markdown(),
                        new_attrs=ep.get_attrs(),
                    )
                    edit_result.changed.append(p)
        """
        if not edit_result.empty:
            docinfo.update_last_modified()
            db.session.commit()
        synchronize_translations(docinfo, edit_result)
    except ValidationWarning as e:
        return json_response({"error": str(e), "is_warning": True}, status_code=400)
    except TimDbException as e:
        if "Paragraph not found" in str(e):
            # The original text names a block that is no longer in the
            # document: it was loaded before someone saved the document.
            raise RouteException(
                "The document has changed since the editor was opened "
                f"({e}). Copy your text, reload the page and save again."
            )
        raise RouteException(str(e))
    except ValidationException as e:
        raise RouteException(str(e))
    pars = doc.get_paragraphs()
    return manage_response(
        docinfo, pars, ver_before, merged=merged, has_conflicts=has_conflicts
    )


def import_template(docinfo: DocInfo, template: DocInfo):
    docinfo_doc = docinfo.document_as_current_user
    ver_before = docinfo_doc.get_version()
    docentry_translations = {tl.lang_id: tl for tl in docinfo.translations}

    if len(docentry_translations) > 1:
        raise RouteException(
            "Cannot load a template into a document that has translations."
        )

    existing_pars = docinfo.document_as_current_user.get_paragraphs()
    if existing_pars:
        raise RouteException(
            "Cannot load a template because the document is not empty."
        )

    for template_doc in template.translations:
        verify_view_access(template_doc)

    for template_doc in template.translations:
        template_content = template_doc.document.export_markdown(with_tl=True)

        if template_doc.is_original_translation:
            target_doc = next(
                (
                    tl
                    for _, tl in docentry_translations.items()
                    if tl.is_original_translation
                ),
                None,
            )
            assert (
                target_doc is not None
            ), f"Document {docinfo.id} does not have a Translation object"
            target_doc.lang_id = template_doc.lang_id
        else:
            tl_doc = create_document_and_block(
                get_current_user_object().get_personal_group()
            )
            target_doc = Translation(
                doc_id=tl_doc.doc_id,
                src_docid=docinfo.id,
                lang_id=template_doc.lang_id,
            )
            db.session.add(target_doc)
            target_doc.title = docinfo.title
            copy_rights(docinfo, target_doc, None, copy_expired=False)

        try:
            doc = target_doc.document_as_current_user
            doc.preload_option = PreloadOption.all

            _, _, edit_result = doc.update(template_content, "", True)
            if not edit_result.empty:
                docinfo.update_last_modified()

        except ValidationWarning as e:
            return json_response({"error": str(e), "is_warning": True}, status_code=400)
        except (TimDbException, ValidationException) as e:
            raise RouteException(str(e))

    db.session.commit()
    pars = docinfo_doc.get_paragraphs()
    return manage_response(docinfo, pars, ver_before)


def manage_response(
    docentry: DocInfo,
    pars: list[DocParagraph],
    ver_before: Version,
    merged: bool = False,
    has_conflicts: bool = False,
):
    doc = docentry.document_as_current_user
    chg = doc.get_changelog()
    notify_doc_watchers(
        docentry, "", NotificationType.DocModified, old_version=ver_before
    )
    duplicates = check_duplicates(pars, doc)
    db.session.commit()
    return json_response(
        {
            "versions": chg,
            "fulltext": doc.export_markdown(),
            "duplicates": duplicates,
            # Whether the text was merged with changes saved meanwhile, and
            # whether the merge marked conflicts.
            "merged": merged,
            "conflicts": has_conflicts,
            "saved": True,
        }
    )


@edit_page.post("/postNewTaskNames/")
def rename_task_ids():
    # timdb = get_timdb()
    doc_id, duplicates = verify_json_params("docId", "duplicates")
    manage_view = verify_json_params("manageView", require=False, default=False)
    docinfo = get_doc_or_abort(doc_id)
    verify_edit_access(docinfo)
    doc = docinfo.document_as_current_user
    ver_before = doc.get_version()
    pars = []
    old_pars = doc.get_paragraphs()

    # Get paragraphs with taskIds
    old_pars = [p for p in old_pars if p.get_attr("taskId")]
    # TODO: next would be wrong
    # for paragraph in old_pars:
    #    if not paragraph.is_task():
    #        old_pars.remove(paragraph)
    i = 0
    while len(duplicates) > i:
        duplicate = duplicates[i]
        # Check that paragraphs that were to be modified aren't deleted
        if not doc.has_paragraph(duplicate[2]):
            duplicates.remove(duplicate)
            continue
        else:
            original_par = doc.get_paragraph(duplicate[2])
            verify_par_edit_access(original_par)
            attrs = original_par.get_attrs()
            if attrs["taskId"]:
                # If a new taskId was given use that
                if duplicate[1]:
                    attrs["taskId"] = duplicate[1]
                    duplicates.remove(duplicate)
                # Otherwise determine a new one
                else:
                    if old_pars:
                        # Remove the duplicate in question from duplicates
                        duplicates.remove(duplicate)
                        task_id = get_next_available_task_id(
                            attrs, old_pars, duplicates, duplicate[2]
                        )
                        attrs["taskId"] = task_id
            # Modify the paragraph with the new taskId
            par = doc.modify_paragraph(
                par_id=duplicate[2],
                new_text=original_par.get_markdown(),
                new_attrs=attrs,
            )
            pars.append(par)
            # Update old pars
            for old_par in old_pars:
                if old_par.get_id() == duplicate[2]:
                    old_pars.remove(old_par)
                    break
            old_pars.append(par)

    if not manage_view:
        return par_response(
            pars,
            docinfo,
            spellcheck=False,
            update_cache=current_app.config["IMMEDIATE_PRELOAD"],
        )
    else:
        return manage_response(docinfo, pars, ver_before)


@edit_page.post("/postParagraphQ/")
def modify_paragraph_q():
    """Route for modifying a question editor paragraph in a document.

    :return: A JSON object containing the paragraphs in HTML form along with JS, CSS and Angular module dependencies.

    """
    question_data, doc_id, par_id, is_task = verify_json_params(
        "question", "docId", "par", "isTask"
    )
    (task_id,) = verify_json_params("taskId", require=False)
    md = question_convert_js_to_yaml(question_data, is_task, task_id)
    ret = modify_paragraph_common(doc_id, md, par_id, par_next_id=None)
    return ret


@edit_page.post("/postParagraph/")
def modify_paragraph():
    """Route for modifying a paragraph in a document.

    :return: A JSON object containing the paragraphs in HTML form along with JS, CSS and Angular module dependencies.

    """
    doc_id, md, par_id = verify_json_params("docId", "text", "par")
    (par_next_id,) = verify_json_params("par_next", require=False)
    return modify_paragraph_common(doc_id, md, par_id, par_next_id)


def verify_par_edit_access(par: DocParagraph):
    """
    Verifies that the current user has edit access
    to the specified DocParagraph.
    User can edit if
      - he is owner of the document
      - in edit attribute there is a group that the user is in
      - in edit attribute there is a right that the user has
      - document is set to parAuthorOnlyEdit and the user
        is an author of the paragraph or has the right given as its value
        (manage or teacher)
    Else: Even the user has normal edit right, if the document is set to
    parAuthorOnlyEdit and the user is not an author of the paragraph,
    he can't edit, unless the edit attribute of the paragraph gives the right.
    :param par: The DocParagraph for which to verify edit access.
    :raises AccessDenied: If the user does not have edit access to the paragraph.
    """
    d = par.doc.get_docinfo()
    if verify_ownership(d, require=False):  # Owners can always edit
        return

    edit_attrs = par.get_attr("edit", "edit")
    attrs = [a.strip() for a in edit_attrs.split(",")] if edit_attrs else []
    known = {"view", "copy", "edit", "teacher", "see_answers", "manage", "owner"}
    access_attrs = [a for a in attrs if a in known]
    group_attrs = [a for a in attrs if a not in known]
    groups = []
    group_access = True
    if group_attrs:
        group_access = False
        groups = get_current_user_object().effective_groups

    # If the user has at least one of the group accesses, they have
    # edit access to the paragraph. Otherwise, we check the other access attributes.
    for edit_attr in group_attrs:
        b = any(gr.name == edit_attr for gr in groups)
        if b:
            return

    # If parAuthorOnlyEdit is set, the edit right of the document is not enough:
    # the user must be an author of the paragraph or have the right that the
    # setting names. If the paragraph has its own edit attribute, it is checked
    # below instead of the right of the setting.
    doc = par.doc
    settings = doc.get_settings()
    needed_access = settings.par_author_only_edit() if settings else None
    if needed_access:
        authors = doc.get_changelog(-1).get_authorinfo([par])
        par_authors_info = authors.get(par.get_id(), None)
        if par_authors_info:
            if get_current_user_object().name in par_authors_info.usernames:
                return
            if par.get_attr("edit") is None:
                verify_access(
                    d,
                    needed_access,
                    message=f"Only the author can edit this paragraph ({par.get_id()}).",
                )
                return

    if not access_attrs:
        access_attrs = ["owner"]
    for edit_attr in access_attrs:
        message = f"Only users with {edit_attr} access can edit this paragraph ({par.get_id()})."
        if edit_attr == "view":
            verify_view_access(d, message=message)
            return
        if edit_attr == "copy":
            verify_copy_access(d, message=message)
            return
        if edit_attr == "edit":
            verify_edit_access(d, message=message)
            return
        elif edit_attr == "teacher":
            verify_teacher_access(d, message=message)
            return
        elif edit_attr == "see_answers":
            verify_seeanswers_access(d, message=message)
            return
        elif edit_attr == "manage":
            verify_manage_access(d, message=message)
            return
        elif edit_attr == "owner":
            verify_ownership(d, message=message)
            return

    if not group_access:
        raise RouteException(f"No edit access for paragraph {par.get_id()}!")


def verify_area_structure_edit_access(
    docinfo: DocInfo,
    curr_section: list[DocParagraph],
    editor_pars: list[DocParagraph],
) -> None:
    """
    Throw exception if the user does not have edit access to the area structure,
    meaning that they are trying to add, remove or change the id's
    of paragraphs in the area without having edit access to all
    paragraphs.
    If the user has edit access to all paragraphs
    in the area, we allow any structural changes in the area,
    because in the future they would be able to do those changes through
    UI as well.
    So user may delete or reorder pars if he has edit access to those.
    But he is not allowed to add new pars without normal edit access.
    :param docinfo: where to check edit rights if adding new pars
    :param curr_section: area pars in current document
    :param editor_pars:  pars from editor
    :return: None
    """
    curr_ids = {p.get_id() for p in curr_section}
    editor_ids = {p.get_id() for p in editor_pars}
    if editor_ids - curr_ids:
        verify_edit_access(
            docinfo,
            message="Sorry, you don't have permission to add paragraphs.",
        )


def modify_paragraph_common(doc_id: int, md: str, par_id: str, par_next_id: str | None):
    docinfo = get_doc_or_abort(doc_id)
    # verify_edit_access(docinfo)  # Checked later for area and single

    doc = docinfo.document_as_current_user

    edit_request = EditRequest.from_request(doc, text=md)
    area_start = edit_request.area_start
    area_end = edit_request.area_end
    editing_area = edit_request.editing_area
    try:
        editor_pars = edit_request.get_pars(
            skip_access_check=True, do_validation=DoValidation.RAISE_END_OF_BLOCK
        )
    except ValidationException as e:
        raise RouteException(str(e))
    if not editing_area and editor_pars:
        # The first block is the edited one, so that the merge compares it
        # with the same block and not as a new one, and its saved notes are
        # known.
        editor_pars[0].set_id(par_id)
    abort_if_new_merge_notes(editor_pars)
    # A block whose conflict notes were deleted is resolved.
    drop_resolved_conflict_classes(None, editor_pars)
    (version_raw, opened_raw, confirm_delete) = verify_json_params(
        "version", "opened_version", "confirm_delete", require=False
    )
    moved: list[str] = []
    moved_titles: list[str] = []
    if editing_area:
        assert area_start is not None and area_end is not None
        moved = moved_out_ids(
            doc, editor_pars, area_start, area_end, parse_editor_version(opened_raw)
        )
    merge_response = merge_block_editor_save(
        doc,
        editor_pars,
        par_id,
        area_start if editing_area else None,
        area_end if editing_area else None,
        parse_editor_version(version_raw),
        parse_editor_version(opened_raw),
        bool(confirm_delete),
        moved,
    )
    if isinstance(merge_response, MergedBlocks):
        editor_pars = merge_response.pars
    elif merge_response is not None:
        return merge_response

    # editor_pars = check_and_rename_pluginnamehere(editor_pars, doc)

    if editing_area:
        assert area_start is not None
        assert area_end is not None
        try:
            curr_section = doc.get_section(area_start, area_end)
            # User may not have normal edit access, but has
            # special edit access to every par in area.
            # In this case it is not possible to edit area through UI,
            # but one may do it by
            # direct post or if area is opened before edit access is removed.
            # So there might be access problems if one tries to add pars
            # or change pars id's.
            # It would be easier just to deny edit access to area in
            # this case, but we might allow edit area in UI in the future.

            # First check user has right for every original par in area
            for p in curr_section:
                verify_par_edit_access(p)
            # Then check all editor pars are included in set of current pars
            # if not, then user should have normal edit right
            # Blocks that others moved out of the area are saved where
            # they are.
            moved_pars = [p for p in editor_pars if p.get_id() in moved]
            moved_titles = [_block_title(_block_dict(p)) for p in moved_pars]
            editor_pars = [p for p in editor_pars if p.get_id() not in moved]
            verify_area_structure_edit_access(docinfo, curr_section, editor_pars)
            for p in moved_pars:
                verify_par_edit_access(doc.get_paragraph(p.get_id()))
            new_start, new_end, edit_result = doc.update_section(
                editor_pars, area_start, area_end, do_validation=DoValidation.NONE
            )
            for p in moved_pars:
                if p.is_different_from(doc.get_paragraph(p.get_id())):
                    edit_result.changed.append(
                        doc.modify_paragraph_obj(par_id=p.get_id(), p=p)
                    )
            pars = doc.get_section(new_start, new_end)
        except (ValidationException, TimDbException) as e:
            raise RouteException(str(e))
    else:
        # TODO: if par_id found in some other editing_area do not add
        if len(editor_pars) > 0:
            editor_pars[0].set_id(par_id)

        try:
            original_par = doc.get_paragraph(par_id)
        except TimDbException as e:
            raise NotExist(str(e))
        edit_result = DocumentEditResult()
        pars = []
        changes = abort_if_duplicate_ids(
            doc,
            editor_pars,
            auto_rename_ids=True,
            no_other_checks=False,
            allow_id=par_id,
        )
        edit_result.warnings = list_to_html(changes)
        pars_to_add = editor_pars[1:]
        if pars_to_add:
            verify_edit_access(
                docinfo,
                message="Sorry, you don't have permission to add new paragraphs.",
            )

        p = editor_pars[0]
        # The ID of the first paragraph needs to match the ID of the paragraph to modify
        # This is needed for any edit logic that requires the ID of the paragraph (e.g. heading numbering)
        p.set_id(par_id)

        tr_opt = edit_request.mark_translated
        if tr_opt is None:
            pass
        elif tr_opt:
            if p.is_translation():
                deref = mark_as_translated(p)
                if not deref:
                    raise RouteException("Paragraph is not a translation.")
        else:
            p.set_attr("rt", None)

        if p.is_translation():
            mark_translation_as_checked(p)

        verify_par_edit_access(original_par)

        if p.is_different_from(original_par):
            par = doc.modify_paragraph_obj(par_id=par_id, p=p)
            pars.append(par)
            edit_result.changed.append(par)
        else:
            # If the first paragraph was not modified at all, append the original one
            pars.append(original_par)
        for p in pars_to_add:
            par = doc.insert_paragraph_obj(p, insert_before_id=par_next_id)
            pars.append(par)
            edit_result.added.append(par)
        if not edit_result.empty:
            docinfo.update_last_modified()

    mark_pars_as_read_if_chosen(pars, doc)

    synchronize_translations(docinfo, edit_result)

    if not edit_result.empty:
        notify_doc_watchers(
            docinfo,
            md,
            NotificationType.ParModified,
            par=pars[0] if pars else None,
            old_version=edit_request.old_doc_version,
        )
    response = par_response(
        pars,
        docinfo,
        spellcheck=False,
        update_cache=current_app.config["IMMEDIATE_PRELOAD"],
        edit_request=edit_request,
        edit_result=edit_result,
    )
    if isinstance(merge_response, MergedBlocks) or moved_titles:
        response_json = response.get_json()
        if isinstance(merge_response, MergedBlocks):
            response_json["merged"] = True
            response_json.update(merge_response.review)
        if moved_titles:
            # The view shows only the area, so the user is told where the
            # blocks went.
            response_json["moved_saved"] = moved_titles
        response.set_data(json.dumps(response_json))
    return response


def merge_block_editor_save(
    doc: Document,
    editor_pars: list[DocParagraph],
    par_id: str,
    area_start: str | None,
    area_end: str | None,
    base_version: Version | None,
    opened_version: Version | None,
    confirm_delete: bool,
    moved: list[str] | None = None,
) -> MergedBlocks | Response | None:
    """Merge a block editor save with changes saved after the editor opened.

    :param doc: Document to save.
    :param editor_pars: Blocks of the editor text.
    :param par_id: Edited block, when no area is edited.
    :param area_start: First block of the edited area, or None.
    :param area_end: Last block of the edited area, or None.
    :param base_version: Version that the editor text is based on.
    :param opened_version: Version when the editor was opened.
    :param confirm_delete: Whether the user confirmed deleting blocks that
        others added to the area meanwhile.
    :param moved: Blocks of the editor text that others moved out of the
        area (see moved_out_ids).
    :return: None to save the editor blocks as such, merged blocks to save
        instead, or a response that returns the merge to the editor. The
        merged blocks and the response have the area as the editor loaded
        it and as others saved it, for showing whose each line is.
    """
    if base_version is None:
        return None
    if area_start is not None and area_end is not None:
        try:
            current = doc.get_section(area_start, area_end)
        except TimDbException:
            # The area was deleted; the save reports it as before.
            return None
        first_id, last_id = area_start, area_end
    else:
        if not doc.has_paragraph(par_id):
            return None
        current = [doc.get_paragraph(par_id)]
        first_id = last_id = par_id
    one_block = area_start is None or area_end is None
    merge = merge_editor_section(
        doc,
        editor_pars,
        current,
        first_id,
        last_id,
        base_version,
        opened_version,
        par_id if one_block else None,
        moved,
    )
    # The merged text in the form of a whole document, and the text for
    # the editor.
    merged_text = merge.text
    editor_text = merge.text
    review = {
        "base_text": merge.base_text or "",
        "theirs_text": merge.theirs_text or "",
    }
    if merge.text is not None and one_block:
        editor_text = one_block_editor_text(merge.text, par_id)
        review = {k: one_block_editor_text(v, par_id) for k, v in review.items()}
    version = list(doc.get_version())
    if merge.has_conflicts:
        # A person is present, so conflicts are resolved in the editor.
        return json_response(
            {
                "saved": False,
                "conflicts": True,
                "editor_text": editor_text,
                "moved_out": merge.moved_out,
                "version": version,
                **review,
            }
        )
    if merge.unseen_deleted and not confirm_delete:
        return json_response(
            {
                "saved": False,
                "confirm_delete": merge.unseen_deleted,
                "editor_text": editor_text,
                "moved_out": merge.moved_out,
                "version": version,
                **review,
            }
        )
    if merged_text is None:
        return None
    pars = get_pars_from_editor_text(
        doc, merged_text, break_on_elements=True, skip_access_check=True
    )
    if not same_contents(
        [_block_dict(p) for p in pars], [_block_dict(p) for p in editor_pars]
    ):
        # The user reviews the merge in the editor before it is saved.
        return json_response(
            {
                "saved": False,
                "merged": True,
                "editor_text": editor_text,
                "moved_out": merge.moved_out,
                "version": version,
                **review,
            }
        )
    return MergedBlocks(pars, review)


def mark_as_translated(p: DocParagraph):
    try:
        deref = p.get_referenced_pars(blind_settings=False)
    except TimDbException:
        deref = None
    if deref:
        p.set_attr("rt", deref[0].get_hash())
    return deref


def mark_translation_as_checked(p: DocParagraph) -> None:
    """
    Mark a paragraph as checked by removing its mt-attribute.

    :param p: The paragraph to mark as checked.
    :return: None.
    """
    p.set_attr("mt", None)


@edit_page.post("/preview/<int:doc_id>")
def preview_paragraphs(doc_id):
    """Route for previewing paragraphs.

    :param doc_id: The id of the document in which the preview will be rendered.
    :return: A JSON object containing the paragraphs in HTML form along with JS, CSS and Angular module dependencies.

    """
    (text,) = verify_json_params("text")
    (proofread,) = verify_json_params("proofread", require=False, default=False)
    (settings,) = verify_json_params("settings", require=False, default={})
    extra_doc_settings = (
        YamlBlock(settings) if settings and isinstance(settings, dict) else None
    )
    docinfo = get_doc_or_abort(doc_id)
    rjson = request.get_json()
    if not rjson.get("isComment"):
        doc = docinfo.document
        edit_request = EditRequest.from_request(doc, preview=True)
        try:
            blocks = edit_request.get_pars(do_validation=DoValidation.CHECK)
        except ValidationException as e:
            blocks = [DocParagraph.create(doc=doc, md="", html=get_error_html(e))]
            proofread = False
            edit_request = None
        edit_result = DocumentEditResult(just_preview=True)
        if doc.vr:
            edit_result.warnings = doc.vr.get_as_html()
        try:
            return par_response(
                blocks,
                docinfo,
                proofread,
                edit_request=edit_request,
                edit_result=edit_result,
                extra_doc_settings=extra_doc_settings,
                show_errors=True,
            )
        except Exception as e:
            err_blocks = [DocParagraph.create(doc=doc, md="", html=get_error_html(e))]
            return par_response(
                err_blocks,
                docinfo,
                edit_request=None,
                edit_result=DocumentEditResult(just_preview=True),
                extra_doc_settings=None,
                show_errors=True,
            )
    else:
        comment_html = md_to_html(text)
        if proofread:
            comment_html = process_spelling_errors(comment_html).new_html
        return json_response({"texts": comment_html, "js": [], "css": []})


def update_associated_uploads(pars: list[DocParagraph], doc: DocInfo):
    for p in pars:
        md = p.get_markdown()
        for r in upload_regexes:
            c = re.compile(r, re.DOTALL)
            for m in c.finditer(md):
                u_id = m.group("id").strip()
                name = m.group("name").strip()
                assert isinstance(name, str)
                up = UploadedFile.get_by_id_and_filename(int(u_id), name)
                if not up:
                    continue
                if not verify_manage_access(up, check_parents=True, require=False):
                    continue
                if up.block in doc.children:
                    continue
                doc.children.append(up.block)


def par_response(
    pars: list[DocParagraph],
    docu: DocInfo,
    spellcheck=False,
    update_cache=False,
    edit_request: EditRequest | None = None,
    edit_result: DocumentEditResult | None = None,
    filter_return: GlobalParId | None = None,
    partial_doc_pars: bool = False,
    extra_doc_settings: YamlBlock | None = None,
    for_view: ViewRoute | None = None,
    show_errors: bool = False,
):
    """Return a JSON response containing updated paragraphs and updated HTMLs.

    ..note:: Applies additional processing to the paragraphs (e.g. spellchecking, filtering).

    :param pars: Paragraphs to process.
    :param docu: Document to which the paragraphs belong.
    :param spellcheck: If True, spellcheck the paragraph texts and return HTML with spellcheck suggestions.
    :param update_cache: If True, updates the HTML cache for the paragraphs.
    :param edit_request: Full edit request.
    :param edit_result: Result of the document edit request.
    :param filter_return: Return only paragraphs with this document and paragraph id.
    :param partial_doc_pars: If True, assumes that pars list includes partial document (e.g. areas may be incomplete).
                             The option disables some checks that would be otherwise done for full paragraphs.
    :param extra_doc_settings: Extra settings to apply to the paragraph.
    :param for_view: The view route for which to generate the response. Affects what paragraphs to show.
    :param show_errors: If True, shows error messages instead of ignoring them.
    :return: JSON object containing HTMLs, JS and CSS dependencies of changed paragraphs.
    """
    user_ctx = user_context_with_logged_in(None)
    doc = docu.document
    new_doc_version = doc.get_version()
    temp_inserted = False
    temp_pars = []
    preview = False

    # When previewing, update modified paragraphs in the document BEFORE reading settings,
    # so edits to a settings block take effect immediately.
    if edit_request and edit_request.preview and not update_cache:
        preview = True
        temp_pars = edit_request.get_pars()
        if edit_request.par and len(temp_pars) == 1:
            temp_pars[0].id = edit_request.par
        doc.replace_temporary_pars(temp_pars, edit_request.context_par)
        temp_inserted = True

    broken_blocks: list[int] = []
    rec_error: Exception | None = None

    try:
        settings = doc.get_settings(show_errors=show_errors)
    except Exception as e:
        if preview:
            rec_error = e
        else:
            add_g_error(str(e))
        settings = doc.get_settings(show_errors=False)

    if extra_doc_settings:
        settings = DocSettings(
            doc, settings.get_yaml_block().merge_with(extra_doc_settings)
        )

    if edit_result and not edit_result.just_preview:
        preview = False
    else:
        preview = bool(edit_request and edit_request.preview)
    if edit_request:
        view_ctx = ViewContext(
            for_view or edit_request.viewname or ViewRoute.View,
            preview,
            hide_names_requested=is_hide_names(),
            partial=partial_doc_pars,
        )
    else:
        view_ctx = ViewContext(
            for_view or ViewRoute.View,
            preview,
            hide_names_requested=is_hide_names(),
            partial=partial_doc_pars,
        )

    # Check which blocks contain errors when editing multiple blocks so a compact summary
    # can be shown at the top of the preview area.
    if preview and edit_request and len(temp_pars) > 1:
        for idx, p in enumerate(temp_pars, start=1):
            if p.is_setting():
                if p.get_attr("settings") == "rec":
                    # noinspection PyBroadException
                    try:
                        ds = DocSettings.from_paragraph(p)
                        ds.check_recursive_settings()
                    except Exception:
                        broken_blocks.append(idx)
                else:
                    # noinspection PyBroadException
                    try:
                        DocSettings.from_paragraph(p)
                    except Exception:
                        broken_blocks.append(idx)
            elif p.is_plugin():
                # noinspection PyBroadException
                try:
                    Plugin.from_paragraph(p, view_ctx, user=user_ctx)
                except Exception:
                    broken_blocks.append(idx)

    if broken_blocks:
        links = [
            f'<a href="#preview-error-block-{b}" style="color: inherit; text-decoration: underline;">{b}</a>'
            for b in broken_blocks
        ]
        if len(links) == 1:
            summary_msg = f"Error in block {links[0]}"
        else:
            summary_msg = f"Errors in blocks: {', '.join(links)}"
        err_par = DocParagraph.create(
            doc=doc,
            md="",
            html=f'<div class="error previewErrorSummary" ng-non-bindable=""><strong>{summary_msg}</strong></div>',
        )
        pars = [err_par] + list(pars)

    elif rec_error and preview and len(temp_pars) == 0:
        err_par = DocParagraph.create(
            doc=doc,
            md="",
            html=get_error_html(str(rec_error)),
        )
        pars = [err_par] + list(pars)

    if update_cache:
        changed_pars = DocParagraph.preload_htmls(
            doc.get_paragraphs(include_preamble=True),
            settings,
            view_ctx,
            persist=update_cache,
        )
    else:
        changed_pars = []
        ctx = None
        if edit_request:
            ctx = edit_request.context_par

            # If the document was changed, there is no HTML cache for the new version, so we "cheat" by lying the
            # document version so that the preload_htmls call is still fast.
            if edit_result and not edit_result.just_preview:
                for p in pars:
                    assert p.doc is doc
                doc.version = edit_request.old_doc_version
            if not temp_inserted:
                doc.insert_temporary_pars(edit_request.get_pars(), ctx)

        DocParagraph.preload_htmls(
            pars, settings, view_ctx, context_par=ctx, persist=update_cache
        )
    trdiff = None
    # Do not check for duplicates for preview because the operation is heavy
    if not preview:
        duplicates = check_duplicates(pars, doc)
        if edit_request and logged_in():
            update_associated_uploads(pars, docu)
            if current_app.config["BOOKMARKS_ENABLED"]:
                bms = get_current_user_object().bookmarks
                bms.add_bookmark(
                    LAST_EDITED_GROUP,
                    docu.title,
                    docu.get_relative_url_for_view(
                        (edit_request.viewname or ViewRoute.View).value  # noqa
                    ),
                    move_to_top=True,
                    limit=current_app.config["LAST_EDITED_BOOKMARK_LIMIT"],
                ).save_bookmarks()
    else:
        duplicates = None
        ge = get_g_errors()
        if ge.startswith("Maybe duplicate"):
            # In preview this is needed because duplicates is removed in save
            clear_g_errors()
        if len(pars) == 1:
            p = pars[0]
            if p.is_translation():
                try:
                    deref = p.get_referenced_pars()[0].ref_chain
                except TimDbException:
                    pass
                else:
                    newest_exported = deref.get_exported_markdown()
                    old_exported = ""
                    rt = p.get_attr("rt")
                    if rt:
                        try:
                            old_par = DocParagraph.get(deref.doc, deref.get_id(), rt)
                        except TimDbException:
                            pass
                        else:
                            old_exported = old_par.get_exported_markdown()
                    trdiff = {"old": old_exported, "new": newest_exported}
    post_process_result = post_process_pars(
        doc, pars, user_ctx, view_ctx, filter_return=filter_return, settings=settings
    )

    changed_post_process_result = post_process_pars(
        doc, changed_pars, user_ctx, view_ctx
    )
    original_par = edit_request.original_par if edit_request else None

    if original_par and not has_edit_access(docu):
        original_par = None

    if spellcheck:
        proofed_text = proofread_pars(post_process_result.texts)
        for p, r in zip(post_process_result.texts, proofed_text):
            p.output = r.new_html

    final_texts = post_process_result.texts
    if preview and edit_request and len(temp_pars) > 1:
        block_num_by_id = {
            tp.id: idx for idx, tp in enumerate(temp_pars, start=1) if tp.id
        }
        block_num_by_md = {
            tp.get_markdown(): idx for idx, tp in enumerate(temp_pars, start=1)
        }
        for final_p in final_texts:
            b_num = block_num_by_id.get(final_p.id) or block_num_by_md.get(
                final_p.md or ""
            )
            if not b_num:
                continue
            for attr in ("output", "html"):
                val = getattr(final_p, attr, None)
                if not isinstance(val, str):
                    continue
                err_pos = val.find('class="error"')
                if err_pos == -1:
                    err_pos = val.find("class='error'")
                if err_pos != -1:
                    gt_pos = val.find(">", err_pos)
                    if gt_pos != -1:
                        anchor = f'<span id="preview-error-block-{b_num}" style="scroll-margin-top: 44px;"></span>'
                        setattr(
                            final_p,
                            attr,
                            val[: gt_pos + 1]
                            + f"{anchor}Block {b_num}: "
                            + val[gt_pos + 1 :],
                        )
                        break

    errors = get_g_errors()
    warnings = ""
    if edit_result and edit_result.warnings:
        warnings = edit_result.warnings
    if errors:
        warnings += "<br>" + errors
    if not warnings:
        warnings = ""

    r: Response = json_response(
        {
            "texts": render_template(
                "partials/paragraphs.jinja2",
                text=final_texts,
                rights=get_user_rights_for_item(
                    doc.get_docinfo(), user_ctx.logged_user
                ),
                preview=preview,
                hide_readmarks=should_hide_readmarks(user_ctx.logged_user, settings),
            ),
            "js": post_process_result.js_paths,
            "css": post_process_result.css_paths,
            "trdiff": trdiff,
            "changed_pars": {
                p.id: render_template(
                    "partials/paragraphs.jinja2",
                    text=[p],
                    rights=get_user_rights_for_item(
                        doc.get_docinfo(), user_ctx.logged_user
                    ),
                    hide_readmarks=should_hide_readmarks(
                        user_ctx.logged_user, settings
                    ),
                )
                for p in changed_post_process_result.texts
                if not is_area_start_or_end(p)
            },
            "version": new_doc_version,
            "duplicates": duplicates,
            "original_par": (
                {
                    "md": original_par.get_markdown(),
                    "attrs": original_par.get_attrs(),
                }
                if original_par
                else None
            ),
            "new_par_ids": edit_result.new_par_ids if edit_result else None,
            # The saved blocks in order, so that an editor that stays open
            # edits them next.
            "par_ids": (
                [p.get_id() for p in pars] if edit_request and not preview else None
            ),
            "warnings": warnings,
        }
    )

    db.session.commit()
    return r


def is_area_start_or_end(p: PreparedPar):
    return p.areainfo is not None or p.attrs.get("area") is not None


# Gets next available name for plugin
def get_next_available_task_id(attrs, old_pars, duplicates, par_id):
    task_id = attrs["taskId"]
    need_new_task_id = False
    # First try with original name
    i = 0
    while i < len(old_pars):
        if old_pars[i].get_attr("taskId") == task_id:
            old_par_id = old_pars[i].get_id()
            # Ignore pars that are to be renamed
            if old_par_id == par_id:
                i += 1
                continue
            else:
                for par in duplicates:
                    if old_par_id == par[2]:
                        # Flip this bool value for convenience
                        need_new_task_id = not need_new_task_id
                        break
                need_new_task_id = not need_new_task_id
                if need_new_task_id:
                    break
                else:
                    i += 1
                    continue
        else:
            i += 1

    # If there was no previous par with the same task id keep it
    if not need_new_task_id:
        return task_id

    # Otherwise, determine a new one
    else:
        # Split the name into text and trailing number
        task_id_body = ""
        task_id_number = None

        i = len(task_id) - 1
        while i >= 0:
            if task_id[i] in "0123456789":
                i -= 1
            else:
                text_part = task_id[: i + 1]
                task_id_body = text_part
                if i < len(task_id) - 1:
                    task_id_number = int(task_id[(i + 1) :])
                break
        if not task_id_body:
            task_id_body = task_id
        if task_id_number is not None:
            task_id = task_id_body + str(task_id_number)
        else:
            task_id_number = 1
        j = 0
        while j < len(old_pars):
            if old_pars[j].get_attr("taskId") == task_id:
                task_id_number += 1
                task_id = task_id_body + str(task_id_number)
                j = 0
            else:
                j += 1
        return task_id


def mark_pars_as_read_if_chosen(pars, doc):
    """Marks the specified paragraphs as read if tags.markread is true in request's JSON data.

    :type doc: Document
    :type pars: list[DocParagraph]
    :param pars: The paragraphs to be marked as read
    :param doc: The document to which the paragraphs belong.

    """
    mr = (request.get_json(silent=True) or {}).get("tags", {}).get("markread")
    if mr:
        for p in pars:
            mark_read(get_current_user_group(), doc, p)


@edit_page.post("/cancelChanges/")
def cancel_save_paragraphs():
    doc_id, original_par, new_pars, par_id = verify_json_params(
        "docId", "originalPar", "newPars", "parId"
    )
    docentry = get_doc_or_abort(doc_id)
    verify_edit_access(docentry)
    doc = docentry.document_as_current_user
    for new_par in new_pars:
        try:
            par = doc.get_paragraph(new_par)
        except TimDbException:
            continue
        else:
            verify_par_edit_access(par)
            doc.delete_paragraph(new_par)
    if original_par:
        orig = doc.get_paragraph(par_id)
        verify_par_edit_access(orig)
        doc.modify_paragraph(
            par_id=par_id,
            new_text=original_par.get("md"),
            new_attrs=original_par.get("attrs"),
        )

    return json_response({"status": "cancel"})


@edit_page.post("/newParagraphQ/")
def add_paragraph_q():
    question_data, doc_id, par_next_id, is_task = verify_json_params(
        "question", "docId", "par_next", "isTask"
    )
    (task_id,) = verify_json_params("taskId", require=False)
    md = question_convert_js_to_yaml(question_data, is_task, task_id)
    return add_paragraph_common(md, doc_id, par_next_id)


@edit_page.post("/newParagraph/")
def add_paragraph():
    """Route for adding a new paragraph to a document.

    :return: A JSON object containing the paragraphs in HTML form along with JS, CSS and Angular module dependencies.

    """
    md, doc_id = verify_json_params("text", "docId")
    (par_next_id,) = verify_json_params("par_next", require=False)
    return add_paragraph_common(md, doc_id, par_next_id)


def add_paragraph_common(md: str, doc_id: int, par_next_id: str | None):
    docinfo = get_doc_or_abort(doc_id)
    verify_edit_access(docinfo)
    doc = docinfo.document_as_current_user
    if par_next_id and not doc.has_paragraph(par_next_id):
        raise RouteException(doc.get_par_not_found_msg(par_next_id))
    edit_result = DocumentEditResult()
    edit_request = EditRequest.from_request(doc, md)
    try:
        editor_pars = edit_request.get_pars(
            do_validation=DoValidation.RAISE_END_OF_BLOCK
        )
    except ValidationException as e:
        raise RouteException(str(e))

    changes = abort_if_duplicate_ids(doc, editor_pars, auto_rename_ids=True)

    # TODO: next should not be needed, because it is done already in previous
    # editor_pars = check_and_rename_pluginnamehere(editor_pars, doc)

    pars = []

    for p in editor_pars:
        if p.is_setting():
            par = doc.insert_setting_paragraph_obj(p, insert_before_id=par_next_id)
        else:
            par = doc.insert_paragraph_obj(p, insert_before_id=par_next_id)
        pars.append(par)
        edit_result.added.append(par)
    if not edit_result.empty:
        docinfo.update_last_modified()
    mark_pars_as_read_if_chosen(pars, doc)

    synchronize_translations(docinfo, edit_result)
    if pars:
        notify_doc_watchers(
            docinfo,
            md,
            NotificationType.ParAdded,
            par=pars[0],
            old_version=edit_request.old_doc_version,
        )
    edit_result.warnings = list_to_html(changes)
    return par_response(
        pars,
        docinfo,
        spellcheck=False,
        update_cache=current_app.config["IMMEDIATE_PRELOAD"],
        edit_result=edit_result,
        edit_request=edit_request,
    )


@edit_page.post("/deleteParagraph/<int:doc_id>")
def delete_paragraph(doc_id):
    """Route for deleting a paragraph from a document.

    :param doc_id: The id of the document.
    :return: A JSON object containing the version of the new document.

    """
    docinfo = get_doc_or_abort(doc_id)
    verify_edit_access(docinfo)
    area_start, area_end = verify_json_params("area_start", "area_end", require=False)
    doc = docinfo.document_as_current_user
    version_before = doc.get_version()
    if area_end and area_start:
        for p in (area_start, area_end):
            if not doc.has_paragraph(p):
                raise RouteException(f"Paragraph {p} does not exist")
        md = doc.export_section(area_start, area_end)
        curr_section = doc.get_section(area_start, area_end)
        for p in curr_section:
            verify_par_edit_access(p)
        edit_result = doc.delete_section(area_start, area_end)
    else:
        (par_id,) = verify_json_params("par")
        if not doc.has_paragraph(par_id):
            raise RouteException(f"Paragraph {par_id} does not exist")
        par = doc.get_paragraph(par_id)
        verify_par_edit_access(par)
        md = par.get_markdown()
        doc.delete_paragraph(par_id)
        edit_result = DocumentEditResult(deleted=[par])

    if not edit_result.empty:
        docinfo.update_last_modified()
    synchronize_translations(docinfo, edit_result)
    notify_doc_watchers(
        docinfo, md, NotificationType.ParDeleted, old_version=version_before
    )
    return par_response(
        [],
        docinfo,
        spellcheck=False,
        update_cache=current_app.config["IMMEDIATE_PRELOAD"],
        edit_result=edit_result,
    )


@dataclass
class GetUpdatedParsModel:
    view: ViewRoute = field(default=ViewRoute.View, metadata={"by_value": True})


@edit_page.get("/getUpdatedPars/<int:doc_id>")
@use_model(GetUpdatedParsModel)
def get_updated_pars(m: GetUpdatedParsModel, doc_id: int):
    """Gets updated paragraphs that were changed e.g. as the result of adding headings or modifying macros.

    :param doc_id: The document id.
    :param m: Model for arguments

    """
    d = get_doc_or_abort(doc_id)
    verify_route_access(d, m.view)
    d.document.preload_option = PreloadOption.all
    return par_response(
        [],
        d,
        spellcheck=False,
        update_cache=True,
        partial_doc_pars=True,
        for_view=m.view,
    )


@edit_page.post("/name_area/<int:doc_id>/<area_name>")
def name_area(doc_id, area_name):
    area_start, area_end = verify_json_params("area_start", "area_end", require=True)
    (options,) = verify_json_params("options", require=True)

    docentry = get_doc_or_abort(doc_id)
    verify_edit_access(docentry)
    area_name = strip_not_allowed(area_name)
    if not area_name or " " in area_name or "´" in area_name:
        raise RouteException("Invalid area name")

    doc = docentry.document_as_current_user
    area_name, changes = check_and_rename_new_name("area", area_name, doc)

    area_attrs = {"area": area_name}
    area_title = ""
    after_title = ""
    if options.get("collapsible"):
        area_attrs["collapse"] = "true" if options.get("collapse") else "false"
        if "title" in options:
            hlevel = options.get("hlevel", 0)
            if hlevel:
                area_title = (
                    "".join(["#" for _ in range(0, hlevel)]) + " " + options["title"]
                )
            else:
                after_title = "\n" + options["title"]

    if options.get("timed"):
        if options.get("starttime"):
            area_attrs["starttime"] = str(options.get("starttime"))
        if options.get("endtime"):
            area_attrs["endtime"] = str(options.get("endtime"))
        if options.get("alttext"):
            area_attrs["alttext"] = str(options.get("alttext"))

    area_start = doc.insert_paragraph(
        area_title + after_title, insert_before_id=area_start, attrs=area_attrs
    )
    area_end = doc.insert_paragraph(
        "", insert_after_id=area_end, attrs={"area_end": area_name}
    )

    synchronize_translations(docentry, DocumentEditResult(added=[area_start, area_end]))

    return par_response(
        doc.get_named_section(area_name),
        docentry,
        update_cache=current_app.config["IMMEDIATE_PRELOAD"],
    )


@edit_page.post("/unwrap_area/<int:doc_id>/<area_name>")
def unwrap_area(doc_id, area_name):
    docentry = get_doc_or_abort(doc_id)
    verify_edit_access(docentry)
    if not area_name or " " in area_name or "´" in area_name:
        raise RouteException("Invalid area name")

    try:
        doc = docentry.document_as_current_user
        area_pars = doc.get_named_section(area_name)

        # Remove the starting and ending paragraphs of the area
        area_start = area_pars[0]
        area_end = area_pars[-1]
        verify_par_edit_access(area_start)
        verify_par_edit_access(area_end)
        doc.delete_paragraph(area_start.get_id())
        doc.delete_paragraph(area_end.get_id())

    except TimDbException as e:
        raise RouteException(str(e))

    return ok_response()


@edit_page.post("/markTranslated/<int:doc_id>")
def mark_translated_route(doc_id):
    d = get_doc_or_abort(doc_id)
    verify_edit_access(d)
    for p in d.document_as_current_user.get_paragraphs():
        if p.is_translation() and not p.is_setting():
            old_rt = p.get_attr("rt")
            mark_as_translated(p)
            if old_rt != p.get_attr("rt"):
                p.save()
    return ok_response()


@edit_page.post("/markChecked/<int:doc_id>")
def mark_all_checked_route(doc_id: int) -> Response:
    """
    Marks all the paragraphs in a translation document checked.

    :param doc_id: The id of the translation document to be handled.
    :return: OK response if successful
    """

    d = get_doc_or_abort(doc_id)
    verify_edit_access(d)
    for p in d.document_as_current_user.get_paragraphs():
        if p.is_translation() and not p.is_setting():
            old_rc = p.get_attr("mt")
            mark_translation_as_checked(p)
            if old_rc is not None:
                p.save()
    return ok_response()


@edit_page.post("/markChecked/<int:doc_id>/<par_id>")
def mark_checked_route(doc_id: int, par_id: str) -> Response:
    """
    Marks a paragraph checked.

    :param doc_id: The id of the document the paragraph belongs to.
    :param par_id: The id of the paragraph to be marked checked.
    :return: The modified paragraph.
    """
    d = get_doc_or_abort(doc_id)
    verify_edit_access(d)
    doc = d.document_as_current_user

    par = doc.get_paragraph(par_id=par_id)
    old_rc = par.get_attr("mt")
    mark_translation_as_checked(par)
    if old_rc is not None:
        par.save()
    return par_response(
        [par],
        d,
        update_cache=current_app.config["IMMEDIATE_PRELOAD"],
    )


@dataclass
class DrawIODataModel:
    data: str
    par_id: str
    doc_id: int


@edit_page.put("/jsframe/drawIOData")
@use_model(DrawIODataModel)
def set_drawio_base(args: DrawIODataModel):
    data, par_id, doc_id = args.data, args.par_id, args.doc_id
    doc = get_doc_or_abort(doc_id)
    verify_edit_access(doc)
    try:
        par = doc.document_as_current_user.get_paragraph(par_id)
    except TimDbException as e:
        raise NotExist(str(e))
    plug = Plugin.from_paragraph(par, default_view_ctx)
    if plug.type != "csPlugin" or plug.values.get("type", "") != "drawio":
        raise RouteException("Invalid target")
    plug.values["data"] = data
    save_plugin(plug, max_attr_width=float("inf"))
    return ok_response()


@dataclass
class ImportDocumentModel:
    doc_id: int


@dataclass
class ImportedImageFile:
    filename: str


@edit_page.post("/importDocFile")
@use_model(ImportDocumentModel)
def import_document_from_file(m: ImportDocumentModel) -> Response:
    verify_logged_in()
    d = DocEntry.find_by_id(m.doc_id)
    if d is None:
        raise RouteException(f"Document not found {m.doc_id}")
    verify_edit_access(d)

    file = request.files.get("file")
    if file is None:
        raise RouteException("Missing file")
    assert file.filename is not None

    filetype = file.filename.split(".")[-1]
    expected_mimetype = ALLOWED_DOC_IMPORT_EXT_MIMETYPES.get(filetype)

    if expected_mimetype is None or not is_script_safe_mimetype(file.mimetype):
        raise RouteException("Unsupported file.")

    # Basic sanity check
    if file.mimetype != expected_mimetype:
        raise RouteException("Invalid file: file type does not match mimetype.")

    # Save the file to disk temporarily, so we can give it to Pandoc
    tmp_dir = temp_folder_path.as_posix()
    fd, name = tempfile.mkstemp(suffix=f".{filetype}", dir=tmp_dir)
    file.save(name)

    # Convert file with Pandoc and return the content
    try:
        content = convert_file(name, format=filetype, to="md", sandbox=True)
    except RuntimeError as e:
        raise RouteException(f"Could not convert file. {e}")
    data = {"file": content}

    # If the document contains embedded image files, extract those,
    # upload them and add references to them to the end of the document content.
    # Currently only supported for .docx and .odt files
    if filetype in ["docx", "odt"]:
        img_pat = re.compile(
            r"(word/media/|Pictures/).+\.(png|jpg|jpeg|gif|bmp|tif|tiff|tga)"
        )
        uploaded_images = []
        with zipfile.ZipFile(name, "r") as zf:
            img_list = list(
                filter(lambda img_name: img_pat.match(img_name), zf.namelist())
            )
            if img_list:
                for img in img_list:
                    imagefile = ImportedImageFile(filename=img.split("/")[-1])

                    img_upload = save_file_and_grant_access(
                        d,
                        content=zf.read(img),
                        file=imagefile,
                        block_type=BlockType.from_str("image"),
                    )
                    db.session.commit()
                    uploaded_images.append(img_upload)

        if uploaded_images:
            data["file"] += f"\n----------------------------------------\n"
            data["file"] += f"Images contained in the document file:\n"

            for u in uploaded_images:
                data["file"] += f"\n![{u.filename}](/images/{u.id}/{u.filename})"

    # Delete the temporary file
    os.remove(name)

    return json_response(data)
