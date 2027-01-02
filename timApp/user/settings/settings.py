"""Routes for settings view."""
from dataclasses import field
from typing import Any, Sequence

from flask import render_template, flash, Response, session
from flask import request
from flask_babel import refresh
from jinja2 import TemplateNotFound
from sqlalchemy import select, Row

from timApp.admin.user_cli import do_soft_delete
from timApp.answer.answer_models import AnswerUpload
from timApp.answer.routes import hide_points, hide_points_modifier
from timApp.auth.accesshelper import (
    verify_logged_in,
    verify_admin,
    verify_view_access,
    get_doc_or_abort,
)
from timApp.auth.api_key import (
    MAX_KEY_NAME_LENGTH,
    MAX_PIN_LENGTH,
    PersonalApiKey,
    create_api_key,
    export_api_key,
    import_api_key,
    SCOPES,
    ZIP_PUSH_SCOPE,
    min_pin_length,
    parse_exported_api_key,
)
from timApp.auth.get_user_rights_for_item import get_user_rights_for_item
from timApp.auth.sessioninfo import get_current_user_object, clear_session
from timApp.document.docentry import DocEntry
from timApp.document.viewcontext import default_view_ctx, ViewRoute
from timApp.folder.folder import Folder
from timApp.item.block import Block, BlockType
from timApp.notification.notify import get_current_user_notifications
from timApp.tim_app import app
from timApp.timdb.sqa import db, run_sql
from timApp.user.consentchange import ConsentChange
from timApp.user.preferences import Preferences
from timApp.user.settings.style_utils import (
    is_style_doc,
    StyleForUserContext,
    get_style_for_user,
)
from timApp.user.user import User, Consent, get_owned_objects_query
from timApp.util.flask.requesthelper import (
    get_option,
    RouteException,
    NotExist,
    view_ctx_with_urlmacros,
)
from timApp.util.flask.responsehelper import json_response, ok_response
from timApp.util.flask.typedblueprint import TypedBlueprint

settings_page = TypedBlueprint("settings_page", __name__, url_prefix="/settings")


@settings_page.before_request
def verify_login() -> None:
    verify_logged_in()


@settings_page.get("")
def show() -> str:
    try:
        limit = 50
        return render_template(
            "settings.jinja2",
            notification_limit=limit,
            notifications=get_current_user_notifications(limit=limit),
            contacts=get_current_user_object().contacts,
        )
    except TemplateNotFound:
        raise NotExist()


@settings_page.get("/get")
def get_settings() -> Response:
    return json_response(get_current_user_object().get_prefs())


@settings_page.get("/personalApiKeys")
def list_personal_api_keys() -> Response:
    """List the current user's key metadata and validation limits, without secrets."""
    user = get_current_user_object()
    keys = db.session.scalars(
        select(PersonalApiKey).filter_by(user_id=user.id).order_by(PersonalApiKey.id)
    ).all()
    return json_response(
        {
            "keys": [
                {
                    "id": k.id,
                    "name": k.name,
                    "prefix": k.prefix,
                    "created": k.created.isoformat(),
                    "scope": k.scope,
                    "target": k.target,
                    "origin": k.origin,
                    "enabled": k.enabled,
                }
                for k in keys
            ],
            "scopes": [
                {
                    "name": s.name,
                    "title": str(s.title),
                    "targetLabel": str(s.target_label),
                    "targetHelp": str(s.target_help),
                }
                for s in SCOPES.values()
            ],
            "minPinLength": min_pin_length(),
            "maxPinLength": MAX_PIN_LENGTH,
            "maxNameLength": MAX_KEY_NAME_LENGTH,
        }
    )


@settings_page.post("/personalApiKeys")
def add_personal_api_key(
    name: str, pin: str, target: str = "", scope: str = ZIP_PUSH_SCOPE
) -> Response:
    """Create a personal key and return its secret once in a non-cacheable response.

    :param name: Display name for the key.
    :param pin: PIN used with the key.
    :param target: What the key may be used for in its scope, such as the
        folder of a ZIP transfer key; the scope checks it.
    :param scope: Name of the use of the key (see SCOPES).
    :return: Key metadata and the full key.
    :raises RouteException: If the name, PIN, scope or target is invalid.
    """
    name = validate_personal_api_key_name(name)
    key_scope = SCOPES.get(scope)
    if key_scope is None:
        raise RouteException("Invalid API key scope")
    try:
        target = key_scope.parse_target(target)
        key_scope.check_target(get_current_user_object(), target)
    except ValueError as e:
        raise RouteException(str(e)) from e
    min_length = min_pin_length()
    if not min_length <= len(pin) <= MAX_PIN_LENGTH:
        raise RouteException(
            f"PIN must be between {min_length} and {MAX_PIN_LENGTH} characters"
        )
    key, secret = create_api_key(
        get_current_user_object(), name, pin, target, key_scope.name
    )
    db.session.commit()
    response = json_response(
        {
            "id": key.id,
            "name": key.name,
            "prefix": key.prefix,
            "created": key.created.isoformat(),
            "scope": key.scope,
            "target": key.target,
            "origin": key.origin,
            "enabled": key.enabled,
            "key": secret,
        }
    )
    response.headers["Cache-Control"] = "no-store"
    return response


def validate_personal_api_key_name(name: str) -> str:
    """Strip and validate a personal API key's display name.

    :param name: Proposed display name.
    :return: The stripped name.
    :raises RouteException: If the name is empty or too long.
    """
    name = name.strip()
    if not name or len(name) > MAX_KEY_NAME_LENGTH:
        raise RouteException("Invalid API key name")
    return name


@settings_page.put("/personalApiKeys/<int:key_id>")
def edit_personal_api_key(
    key_id: int, name: str, target: str | None = None
) -> Response:
    """Rename a key owned by the current user and change its target.

    The target is checked as when the key is made. It changes only on this
    TIM; copies of the key on other TIMs keep theirs.

    :param key_id: Key ID.
    :param name: New display name.
    :param target: New target, such as the folders of a ZIP transfer key;
        None keeps the target.
    :return: The validated name and target.
    :raises NotExist: If the user does not own the key or it does not exist.
    :raises RouteException: If the name, scope or target is invalid.
    """
    name = validate_personal_api_key_name(name)
    user = get_current_user_object()
    key = db.session.scalar(
        select(PersonalApiKey).filter_by(id=key_id, user_id=user.id)
    )
    if key is None:
        raise NotExist()
    if target is not None and key.origin is not None:
        if target != key.target:
            raise RouteException(
                f"This key is borrowed from {key.origin}; change its folders there."
            )
    elif target is not None:
        key_scope = SCOPES.get(key.scope)
        if key_scope is None:
            raise RouteException("Invalid API key scope")
        try:
            target = key_scope.parse_target(target)
            key_scope.check_target(user, target)
        except ValueError as e:
            raise RouteException(str(e)) from e
        key.target = target
    key.name = name
    db.session.commit()
    return json_response({"name": key.name, "target": key.target})


@settings_page.put("/personalApiKeys/<int:key_id>/enabled")
def enable_personal_api_key(key_id: int, enabled: bool) -> Response:
    """Enable or disable a key owned by the current user.

    A disabled key keeps its secret and PIN, so it works as before when it
    is enabled again. The TIMs that borrow the key follow this within
    ORIGIN_CHECK_INTERVAL; other copies of the key are not affected.

    :param key_id: Key ID.
    :param enabled: Whether the key may be used.
    :return: The new state.
    :raises NotExist: If the user does not own the key or it does not exist.
    """
    key = db.session.scalar(
        select(PersonalApiKey).filter_by(
            id=key_id, user_id=get_current_user_object().id
        )
    )
    if key is None:
        raise NotExist()
    key.enabled = enabled
    db.session.commit()
    return json_response({"enabled": key.enabled})


@settings_page.get("/personalApiKeys/<int:key_id>/export")
def export_personal_api_key(key_id: int) -> Response:
    """Return the text that adds the same key to another TIM.

    :param key_id: Key ID.
    :return: JSON with the text, in a non-cacheable response.
    :raises NotExist: If the user does not own the key or it does not exist.
    """
    key = db.session.scalar(
        select(PersonalApiKey).filter_by(
            id=key_id, user_id=get_current_user_object().id
        )
    )
    if key is None:
        raise NotExist()
    response = json_response(
        {"text": export_api_key(key, get_current_user_object().name)}
    )
    response.headers["Cache-Control"] = "no-store"
    return response


@settings_page.post("/personalApiKeys/import")
def import_personal_api_key(text: str, name: str = "") -> Response:
    """Add a key copied from another TIM for the current user.

    The key works here with the same secret and PIN as on the other TIM.

    :param text: Text from export_personal_api_key.
    :param name: Display name, or empty to use the copied name.
    :return: Key metadata.
    :raises RouteException: If the text or name is invalid or the key exists.
    """
    try:
        data = parse_exported_api_key(text)
        name = validate_personal_api_key_name(name or data["name"])
        key = import_api_key(get_current_user_object(), name, data)
    except ValueError as e:
        raise RouteException(str(e)) from e
    db.session.commit()
    return json_response(
        {
            "id": key.id,
            "name": key.name,
            "prefix": key.prefix,
            "created": key.created.isoformat(),
            "scope": key.scope,
            "target": key.target,
            "origin": key.origin,
            "enabled": key.enabled,
        }
    )


@settings_page.delete("/personalApiKeys/<int:key_id>")
def delete_personal_api_key(key_id: int) -> Response:
    """Delete a key owned by the current user.

    :param key_id: Key ID.
    :return: Success response.
    :raises NotExist: If the user does not own the key or it does not exist.
    """
    key = db.session.scalar(
        select(PersonalApiKey).filter_by(
            id=key_id, user_id=get_current_user_object().id
        )
    )
    if key is None:
        raise NotExist()
    db.session.delete(key)
    db.session.commit()
    return ok_response()


@settings_page.get("/quickThemes")
def get_quick_themes() -> Response:
    verify_logged_in()
    user = get_current_user_object()
    prefs = user.get_prefs()
    ordering = {d: i for i, d in enumerate(prefs.quick_select_style_doc_ids)}

    current_quick_select = set(session.get("quick_select_styles", []))

    style_doc_names: Sequence[Row[tuple[int, str]]] = run_sql(
        select(DocEntry.id, Block.description)
        .join(Block)
        .filter(DocEntry.id.in_(prefs.quick_select_style_doc_ids))
        .distinct(DocEntry.id)
    ).all()

    return json_response(
        sorted(
            [
                {
                    "id": doc_id,
                    "title": title,
                    "enabled": doc_id in current_quick_select,
                }
                for doc_id, title in style_doc_names
            ],
            key=lambda d: ordering[d["id"]],
        )
    )


@settings_page.post("/quickThemes")
def set_quick_themes(
    themes: list[int], doc_id: int | None = None, view_route: str | None = None
) -> Response:
    verify_logged_in()
    user = get_current_user_object()
    prefs = user.get_prefs()

    selectable_quick_select = set(prefs.quick_select_style_doc_ids)
    themes = [t for t in themes if t in selectable_quick_select]
    session["quick_select_styles"] = themes

    style_context = None
    if doc_id:
        doc_info = get_doc_or_abort(doc_id)
        view_ctx = (
            default_view_ctx
            if not view_route or view_route not in ViewRoute.__members__.keys()
            else view_ctx_with_urlmacros(ViewRoute(view_route))
        )
        user_rights = get_user_rights_for_item(doc_info, user)
        style_context = StyleForUserContext(
            doc_info=doc_info, view_ctx=view_ctx, user_rights=user_rights
        )

    return json_response({"style_path": get_style_for_user(prefs, style_context)})


def verify_new_styles(curr_styles: list[int], new_styles: list[int]) -> None:
    new_style_doc_ids = set(new_styles) - set(curr_styles)
    if not new_style_doc_ids:
        return

    new_style_docs: Sequence[DocEntry] = (
        run_sql(
            select(DocEntry)
            .filter(DocEntry.id.in_(new_style_doc_ids))
            .distinct(DocEntry.id)
        )
        .scalars()
        .all()
    )

    if len(new_style_docs) != len(new_style_doc_ids):
        raise NotExist("Some style docs could not be found")

    for doc in new_style_docs:
        if not is_style_doc(doc):
            raise RouteException(f"Document {doc.path} is not a style document")
        verify_view_access(doc)


@settings_page.post("/save")
def save_settings() -> Response:
    user = get_current_user_object()

    # Don't overwrite bookmarks. If the user has multiple tabs open, the latest bookmarks might get overwritten.
    attrs_to_preserve = {"bookmarks"}

    j = request.get_json(silent=True)
    if not j or not isinstance(j, dict):
        return json_response(user.get_prefs().to_json(with_style=True))

    try:
        curr_prefs = user.get_prefs()
        for attr in attrs_to_preserve:
            val = getattr(curr_prefs, attr)
            j[attr] = val
        new_prefs = Preferences.from_json(j)
        verify_new_styles(curr_prefs.style_doc_ids, new_prefs.style_doc_ids)
        verify_new_styles(
            curr_prefs.quick_select_style_doc_ids, new_prefs.quick_select_style_doc_ids
        )
        user.set_prefs(new_prefs)
    except TypeError as e:
        raise RouteException(f"Invalid settings: {e}")
    db.session.commit()
    r = json_response(user.get_prefs().to_json(with_style=True))
    if new_prefs.language:
        r.set_cookie(
            "lang",
            new_prefs.language,
            samesite=app.config["SESSION_COOKIE_SAMESITE"],
            secure=app.config["SESSION_COOKIE_SECURE"],
        )
    return r


@settings_page.put("/save/lang")
def save_language_route(lang: str) -> Response:
    u = get_current_user_object()
    prefs = u.get_prefs()
    prefs.language = lang
    u.set_prefs(prefs)
    db.session.commit()
    r = ok_response()
    r.set_cookie(
        "lang",
        lang,
        samesite=app.config["SESSION_COOKIE_SAMESITE"],
        secure=app.config["SESSION_COOKIE_SECURE"],
    )

    refresh()

    return r


@settings_page.post("/save/parmenupos/<int:pos>")
def save_parmenu_position_route(pos: int) -> Response:
    u = get_current_user_object()
    prefs = u.get_prefs()
    prefs.parmenu_position = pos
    u.set_prefs(prefs)
    db.session.commit()
    r = ok_response()
    return r


@settings_page.get("/get/<name>")
def get_setting(name: str) -> Response:
    prefs = get_current_user_object().get_prefs()
    return json_response({name: getattr(prefs, name, None)})


def get_user_info(u: User, include_doc_content: bool = False) -> dict[str, Any]:
    """Returns all data associated with a user."""
    block_query = get_owned_objects_query(u)
    docs = (
        run_sql(select(DocEntry).filter(DocEntry.id.in_(block_query))).scalars().all()
    )
    folders = run_sql(select(Folder).filter(Folder.id.in_(block_query))).scalars().all()
    images = (
        run_sql(
            select(Block).filter(
                Block.id.in_(block_query) & (Block.type_id == BlockType.Image.value)
            )
        )
        .scalars()
        .all()
    )
    files = (
        run_sql(
            select(Block).filter(
                Block.id.in_(block_query) & (Block.type_id == BlockType.File.value)
            )
        )
        .scalars()
        .all()
    )
    answers = u.answers.all()
    answer_uploads = (
        run_sql(
            select(AnswerUpload).filter(
                AnswerUpload.answer_id.in_([a.id for a in answers])
            )
        )
        .scalars()
        .all()
    )
    answers_no_points = list(map(hide_points, answers))
    answers_no_points = list(map(hide_points_modifier, answers_no_points))
    for d in docs:
        d.serialize_content = include_doc_content
    annotations = u.annotations.all()
    for ann in annotations:
        for c in ann.comments:
            if c.commenter.id != u.id:
                c.commenter.is_anonymized = True

    return {
        "annotations": annotations,
        "answers": answers_no_points,
        "answer_uploads": answer_uploads,
        "groups": u.groups,
        "lectureanswers": u.lectureanswers.all(),
        "notes": u.get_personal_group().notes.all(),
        "owned_documents": docs,
        "owned_folders": folders,
        "owned_lectures": u.owned_lectures.all(),
        "readparagraphs": u.get_personal_group().readparagraphs.all(),
        "uploaded_images": images,
        "uploaded_files": files,
        "user": {
            **u.to_json(contacts=True),
            "given_name": u.given_name,
            "last_name": u.last_name,
            "prefs": u.prefs,
            "origin": u.origin,
            "consent": u.consent,
            "created": u.created,
            "modified": u.modified,
        },
        "velps": u.velps.all(),
    }


def get_info_for(u: User) -> Response:
    include_doc_content = get_option(request, "content", False)
    return json_response(get_user_info(u, include_doc_content))


@settings_page.get("/info")
def get_info_current() -> Response:
    return get_info_for(get_current_user_object())


@settings_page.get("/info/<username>")
def get_info_any(username: str) -> Response:
    verify_admin()
    u = User.get_by_name(username)
    if not u:
        raise NotExist("User not found")
    return get_info_for(u)


@settings_page.post("/updateConsent")
def update_consent(consent: Consent = field(metadata={"by_value": True})) -> Response:
    u = get_current_user_object()
    if u.consent != consent:
        u.consent = consent
        u.consents.append(ConsentChange(consent=consent))
        db.session.commit()
    return ok_response()


@settings_page.post("/account/delete")
def delete_account() -> Response:
    verify_logged_in()
    u = get_current_user_object()
    if not u.is_email_user:
        raise RouteException(
            "Only users registered via email can delete their account manually."
        )
    do_soft_delete(u)
    db.session.commit()
    clear_session()
    flash("Your account has been deleted.")
    return ok_response()
