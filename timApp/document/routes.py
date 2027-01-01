from dataclasses import dataclass

from flask import Response, render_template, request, url_for
from sqlalchemy import select

from timApp.auth.accesshelper import (
    get_doc_or_abort,
    verify_edit_access,
    verify_manage_access,
    can_see_par_source,
    verify_copy_access,
)
from timApp.auth.sessioninfo import get_current_user_object
from timApp.document.docentry import DocEntry
from timApp.document.docparagraph import DocParagraph
from timApp.document.document import Document
from timApp.document.documentversion import DocumentVersion
from timApp.document.macroquery import expand_selected_blocks, explain_macros
from timApp.document.macrosource import find_macro_sources, is_builtin_macro
from timApp.document.translation.synchronize_translations import (
    synchronize_translations,
)
from timApp.document.version import Version
from timApp.document.version_page import get_version_page, parse_version
from timApp.notification.notification import NotificationType
from timApp.notification.notify import notify_doc_watchers
from timApp.timdb.exceptions import TimDbException
from timApp.timdb.sqa import db, run_sql
from timApp.user.usergroup import UserGroup
from timApp.util.flask.requesthelper import NotExist, RouteException
from timApp.util.flask.responsehelper import json_response, safe_redirect
from timApp.util.flask.typedblueprint import TypedBlueprint
from timApp.util.utils import fin_timezone

doc_bp = TypedBlueprint("document", __name__, url_prefix="")


# The parameter name format is the query parameter name, so it cannot be renamed.
# noinspection PyShadowingBuiltins
@doc_bp.get("/download/<path:doc_path>")
def download_document(doc_path: str, format: str = "md", with_tl: bool = False):
    """
    Downloads the source of a document.

    :param doc_path: Path or id of the document.
    :param format: "json" for the raw paragraph data, otherwise markdown.
    :param with_tl: Whether to include the original text in untranslated paragraphs.
    :return: The document source.
    :raises NotExist: If there is no such document.
    """
    d = DocEntry.find_by_url_path(doc_path)
    if d is None:
        raise NotExist("Document not found")
    verify_copy_access(d)
    return return_doc_content(d.document, format, with_tl)


def return_doc_content(d: Document, doc_format: str = "md", with_tl: bool = False):
    if doc_format == "json":
        return json_response(d.export_raw_data())
    else:
        return Response(d.export_markdown(with_tl=with_tl), mimetype="text/plain")


# noinspection PyShadowingBuiltins
@doc_bp.get("/download/<int:doc_id>/<int:major>/<int:minor>")
def download_document_version(doc_id: int, major: int, minor: int, format: str = "md"):
    d = get_doc_or_abort(doc_id)
    verify_edit_access(d)
    doc = DocumentVersion(doc_id, (major, minor))
    if not doc.exists():
        raise NotExist("This document version does not exist.")
    return return_doc_content(doc, format)


@doc_bp.get("/diff/<int:doc_id>/<int:major1>/<int:minor1>/<int:major2>/<int:minor2>")
def diff_document(doc_id: int, major1: int, minor1: int, major2: int, minor2: int):
    d = get_doc_or_abort(doc_id)
    verify_edit_access(d)
    doc1 = DocumentVersion(doc_id, (major1, minor1))
    doc2 = DocumentVersion(doc_id, (major2, minor2))
    if not doc1.exists():
        raise NotExist(f"The document version {(major1, minor1)} does not exist.")
    if not doc2.exists():
        raise NotExist(f"The document version {(major2, minor2)} does not exist.")
    return Response(DocumentVersion.get_diff(doc1, doc2), mimetype="text/html")


@doc_bp.get("/version/<int:doc_id>/<int:major>/<int:minor>")
def document_version_page(
    doc_id: int,
    major: int,
    minor: int,
    compare: str | None = None,
    whole: bool = False,
    seen: str | None = None,
    changed: bool = False,
) -> str:
    """
    Show a version of a document and its differences to another version.

    :param doc_id: The id of the document.
    :param major: The major number of the version.
    :param minor: The minor number of the version.
    :param compare: The version to compare with, such as "60.1". By default the
        current one.
    :param whole: Whether to show the whole text in the differences.
    :param seen: The version that the user has seen as the current one. The changes
        after it are told to the user.
    :param changed: Whether returning to the version failed because the document had
        changed.
    :return: The page.
    """
    return render_version_page(doc_id, (major, minor), compare, whole, seen, changed)


@doc_bp.get("/version/<int:doc_id>")
def pick_document_version(
    doc_id: int,
    version: str | None = None,
    compare: str | None = None,
    whole: bool = False,
    seen: str | None = None,
) -> str:
    """
    Show the version that was picked on the page of a version.

    :param doc_id: The id of the document.
    :param version: The version to show, such as "60.1". By default the current one.
    :param compare: The version to compare with. By default the current one.
    :param whole: Whether to show the whole text in the differences.
    :param seen: The version that the user has seen as the current one. The changes
        after it are told to the user.
    :return: The page.
    """
    return render_version_page(
        doc_id, parse_version(version) if version else None, compare, whole, seen
    )


@doc_bp.get("/version/<path:doc_path>")
def document_version_by_path(
    doc_path: str,
    version: str | None = None,
    compare: str | None = None,
    whole: bool = False,
    seen: str | None = None,
) -> str:
    """
    Show a version of a document that is given by its path, as in the view route.

    :param doc_path: The path of the document.
    :param version: The version to show, such as "60.1". By default the current one.
    :param compare: The version to compare with. By default the current one.
    :param whole: Whether to show the whole text in the differences.
    :param seen: The version that the user has seen as the current one. The changes
        after it are told to the user.
    :return: The page.
    :raises NotExist: If there is no such document.
    """
    d = DocEntry.find_by_url_path(doc_path)
    if not d:
        raise NotExist("Document not found")
    return render_version_page(
        d.id, parse_version(version) if version else None, compare, whole, seen
    )


def render_version_page(
    doc_id: int,
    version: Version | None,
    compare: str | None,
    whole: bool,
    seen: str | None,
    changed: bool = False,
) -> str:
    """
    Render the page of a version.

    :param doc_id: The id of the document.
    :param version: The version to show, or None for the current one.
    :param compare: The version to compare with, or None for the current one.
    :param whole: Whether to show the whole text in the differences.
    :param seen: The version that the user has seen as the current one. The changes
        after it are told to the user.
    :param changed: Whether returning to the version failed because the document had
        changed.
    :return: The page.
    """
    d = get_doc_or_abort(doc_id)
    verify_edit_access(d)
    page = get_version_page(
        d, version or d.document.get_version(), compare, whole, seen
    )
    listed = [v for save in page.listed for v in save]
    shown = [v.entry for v in (*listed, page.shown) if v] + page.effects.later_users
    shown += [v.entry for v in page.new_changes]
    shown += [page.undone_by] if page.undone_by else []
    groups = {
        g.id: g.name
        for g in run_sql(
            select(UserGroup).filter(UserGroup.id.in_({e.group_id for e in shown}))
        ).scalars()
    }
    return render_template(
        "document_version.jinja2",
        doc=d,
        page=page,
        whole=whole,
        changed=changed,
        can_restore=bool(verify_manage_access(d, require=False)),
        group_name=lambda e: groups.get(e.group_id, ""),
        time_text=lambda e: e.time.astimezone(fin_timezone).strftime(
            "%d.%m.%Y %H:%M:%S"
        ),
    )


@doc_bp.post("/version/<int:doc_id>/<int:major>/<int:minor>/restore")
def restore_document_version(doc_id: int, major: int, minor: int) -> Response:
    """
    Return a document to an earlier version.

    The field "current" of the form is the version that the user saw as the current
    one. If the document has changed since, nothing is done and the user sees the
    differences again.

    :param doc_id: The id of the document.
    :param major: The major number of the version to return to.
    :param minor: The minor number of the version to return to.
    :return: A redirect to the document, or to the page of the version.
    """
    d = get_doc_or_abort(doc_id)
    verify_manage_access(d)
    doc = d.document_as_current_user
    old_version = doc.get_version()
    if parse_version(request.form.get("current", "")) != old_version:
        return safe_redirect(
            url_for(
                "document.document_version_page",
                doc_id=doc_id,
                major=major,
                minor=minor,
                changed=True,
                seen=request.form.get("current"),
            )
        )
    try:
        result = doc.restore_version((major, minor))
    except TimDbException as e:
        raise RouteException(str(e))
    if doc.get_version() != old_version:
        d.update_last_modified()
        db.session.commit()
        synchronize_translations(d, result)
        notify_doc_watchers(
            d, "", NotificationType.DocModified, old_version=old_version
        )
        db.session.commit()
    return safe_redirect(url_for("view_page.view_document", doc_path=d.path))


@dataclass
class GetBlockModel:
    doc_id: int
    par_id: str
    area_start: str | None = None
    area_end: str | None = None
    par_hash: str | None = None
    use_exported: bool = True


@doc_bp.get("/getBlock/<int:doc_id>/<par_id>")
def get_block(
    doc_id: int,
    par_id: str,
    area_end: str | None = None,
    area_start: str | None = None,
):
    return get_block_2(
        GetBlockModel(
            area_start=area_start,
            area_end=area_end,
            doc_id=doc_id,
            par_id=par_id,
        )
    )


@doc_bp.get("/getBlock", model=GetBlockModel)
def get_block_schema(args: GetBlockModel):
    return get_block_2(args)


@doc_bp.get("/macroSource/<int:doc_id>")
def get_macro_source(doc_id: int, name: str) -> Response:
    """
    Tells which settings blocks define a macro that a document can use.

    :param doc_id: The document that uses the macro.
    :param name: The name of the macro; a value inside it as macro.key.
    :return: The definitions, those in effect first, and whether TIM itself
        defines the macro.
    """
    d = get_doc_or_abort(doc_id)
    # The names of macros are not shown to those who can only view.
    verify_edit_access(d)
    return json_response(
        {
            "name": name,
            "builtin": is_builtin_macro(name),
            "sources": find_macro_sources(d, name, get_current_user_object()),
        }
    )


@doc_bp.post("/macroSource/<int:doc_id>")
def explain_selected_macros(
    doc_id: int,
    before: str,
    selected: str,
    after: str,
    area: bool = False,
    par: str | None = None,
    urlmacros: dict[str, str] | None = None,
    view: str = "view",
) -> Response:
    """
    Tells the value of a text selected in the editor and where its macros are defined.

    :param doc_id: The document that is being edited.
    :param before: The text of the editor before the selection.
    :param selected: The selected text; if empty, the macro at the cursor is used.
    :param after: The text of the editor after the selection.
    :param area: Whether an area is being edited, instead of one block.
    :param par: The id of the block being edited, if it is saved already.
    :param urlmacros: The parameters of the URL of the document.
    :param view: The name of the view of the page, such as teacher.
    :return: The value and the macros of the text.
    """
    d = get_doc_or_abort(doc_id)
    verify_edit_access(d)
    return json_response(
        explain_macros(
            d,
            before,
            selected,
            after,
            area,
            par,
            urlmacros or {},
            view,
            get_current_user_object(),
        )
    )


@doc_bp.post("/expandedSource/<int:doc_id>")
def expanded_source(
    doc_id: int,
    before: str,
    selected: str,
    after: str,
    area: bool = False,
    par: str | None = None,
    urlmacros: dict[str, str] | None = None,
    view: str = "view",
) -> Response:
    """
    Shows the blocks selected in the editor as they are after expanding the macros.

    :param doc_id: The document that is being edited.
    :param before: The text of the editor before the selection.
    :param selected: The selected text; if empty, the block at the cursor is used.
    :param after: The text of the editor after the selection.
    :param area: Whether an area is being edited, instead of one block.
    :param par: The id of the block being edited, if it is saved already.
    :param urlmacros: The parameters of the URL of the document.
    :param view: The name of the view of the page, such as teacher.
    :return: The blocks.
    """
    d = get_doc_or_abort(doc_id)
    verify_edit_access(d)
    return json_response(
        expand_selected_blocks(
            d, before, selected, after, area, par, urlmacros or {}, view
        )
    )


def get_block_2(args: GetBlockModel):
    d = get_doc_or_abort(args.doc_id)
    # The editor sends the version back when saving, so that changes saved
    # meanwhile by others can be merged instead of overwritten.
    version = list(d.document.get_version())
    area_start = args.area_start
    area_end = args.area_end
    if area_start and area_end:
        verify_copy_access(d)
        try:
            section = d.document.export_section(area_start, area_end)
        except TimDbException as e:
            raise NotExist("Area not found. It may have been deleted.") from e
        return json_response({"text": section, "version": version})
    else:
        try:
            p = d.document.get_paragraph(args.par_id)
            if not can_see_par_source(get_current_user_object(), p):
                from timApp.document.editing.par_edit_access import (
                    verify_par_edit_access,
                )

                verify_par_edit_access(p)
            if args.par_hash:
                par = DocParagraph.get(
                    d.document, args.par_id, args.par_hash or p.get_hash()
                )
            else:
                par = p
        except TimDbException as e:
            raise NotExist("Paragraph not found. It may have been deleted.") from e
        if args.use_exported:
            return json_response(
                {"text": par.get_exported_markdown(), "version": version}
            )
        else:
            return json_response({"text": par.get_markdown(), "version": version})
