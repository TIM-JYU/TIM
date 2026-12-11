"""Explicit ZIP transfer endpoints."""

from io import BytesIO

from flask import Blueprint, Response, current_app, g, request, send_file

from timApp.auth.accesshelper import (
    AccessDenied,
    get_folder_or_abort,
    verify_logged_in,
    verify_manage_access,
    verify_view_access,
)
from timApp.auth.api_key import ZIP_PUSH_SCOPE, verify_api_key
from timApp.folder.folder import Folder
from timApp.item.zip_export import build_folder_zip
from timApp.item.zip_import import import_zip, import_zip_stream
from timApp.item.zip_push_network import pull_zip, send_zip_push
from timApp.tim_app import csrf
from timApp.timdb.sqa import db
from timApp.user.user import User
from timApp.util.flask.requesthelper import NotExist, RouteException
from timApp.util.flask.responsehelper import json_response

zip_push = Blueprint("zip_push", __name__)


def required_text(value: object, field: str, max_length: int) -> str:
    """Validate a required nonempty text field with a maximum length.

    :param value: Untrusted field value.
    :param field: Field name used in the error message.
    :param max_length: Maximum accepted character count.
    :return: The validated string.
    :raises RouteException: If the value is invalid.
    """
    if not isinstance(value, str) or not value or len(value) > max_length:
        raise RouteException(f"Invalid {field}.")
    return value


def folder_path(value: object) -> str:
    """Validate a nonempty TIM folder path without empty, dot or parent segments.

    :param value: Untrusted path.
    :return: The validated path.
    :raises RouteException: If the path is invalid.
    """
    path = required_text(value, "folder", 1024)
    if any(part in ("", ".", "..") for part in path.split("/")):
        raise RouteException("Invalid folder path.")
    return path


# noinspection DuplicatedCode
@zip_push.post("/manage/zip-push/<int:folder_id>")
def send_folder(folder_id: int) -> Response:
    """Export a managed local folder and push it to a remote TIM.

    :param folder_id: Local source folder ID.
    :return: Remote ZIP import result.
    :raises AccessDenied: If the user lacks required access.
    :raises RouteException: If the request or transfer fails.
    """
    verify_logged_in()
    data = request.get_json(silent=True)
    if not isinstance(data, dict):
        raise RouteException("Invalid push request.")
    url = required_text(data.get("url"), "address", 2048)
    folder = folder_path(data.get("folder"))
    username = required_text(data.get("username"), "username", 256)
    key = required_text(data.get("key"), "key", 80)
    pin = required_text(data.get("pin"), "PIN", 128)
    source = get_folder_or_abort(folder_id)
    verify_manage_access(source)
    archive = build_folder_zip(source).getvalue()
    result = send_zip_push(
        url,
        username,
        key,
        pin,
        folder,
        archive,
        current_app.config["ZIP_PUSH_ALLOW_HTTP"],
        current_app.config["ZIP_PUSH_ALLOWED_NETWORKS"],
    )
    return json_response(result)


# noinspection DuplicatedCode
@zip_push.post("/manage/zip-push/<int:folder_id>/pull")
def pull_folder(folder_id: int) -> Response:
    """Pull a remote folder ZIP and import it as the current local user.

    :param folder_id: Existing local destination folder ID.
    :return: Local ZIP import result.
    :raises AccessDenied: If the user lacks required access.
    :raises RouteException: If the request, transfer or import fails.
    """
    verify_logged_in()
    data = request.get_json(silent=True)
    if not isinstance(data, dict):
        raise RouteException("Invalid pull request.")
    url = required_text(data.get("url"), "address", 2048)
    folder = folder_path(data.get("folder"))
    username = required_text(data.get("username"), "username", 256)
    key = required_text(data.get("key"), "key", 80)
    pin = required_text(data.get("pin"), "PIN", 128)
    destination = get_folder_or_abort(folder_id)
    verify_view_access(destination)
    archive = pull_zip(
        url,
        username,
        key,
        pin,
        folder,
        current_app.config["ZIP_PUSH_ALLOW_HTTP"],
        current_app.config["ZIP_PUSH_ALLOWED_NETWORKS"],
        current_app.config["MAX_CONTENT_LENGTH"] or 50 * 1024 * 1024,
    )
    return import_zip_stream(destination.id, BytesIO(archive))


def authenticate_transfer() -> None:
    """Authenticate form credentials and set the request-local API user.

    :raises AccessDenied: If authentication fails or the attempt is rate-limited.
    :raises RouteException: If a credential field is invalid.
    """
    username = required_text(request.form.get("username"), "username", 256)
    key = required_text(request.form.get("key"), "key", 80)
    pin = required_text(request.form.get("pin"), "PIN", 128)
    user_id = verify_api_key(username, key, pin, ZIP_PUSH_SCOPE)
    if user_id is None:
        raise AccessDenied("Invalid API credentials or attempt rate exceeded.")
    user = db.session.get(User, user_id)
    if user is None:
        raise AccessDenied("Invalid API credentials or attempt rate exceeded.")
    g.api_user = user


def get_remote_folder() -> Folder:
    """Find the existing folder specified in the authenticated request form.

    :return: The requested folder.
    :raises NotExist: If the folder does not exist.
    :raises RouteException: If the folder path is invalid.
    """
    path = folder_path(request.form.get("folder"))
    folder = Folder.find_by_path(path)
    if folder is None:
        raise NotExist("Remote folder not found.")
    return folder


@zip_push.post("/api/zip-transfer/push")
@csrf.exempt
def receive_folder() -> Response:
    """Authenticate the API request and import its ZIP using the key owner's rights.

    :return: ZIP import result.
    :raises AccessDenied: If authentication or authorization fails.
    :raises RouteException: If the request or archive is invalid.
    """
    authenticate_transfer()
    folder = get_remote_folder()
    return import_zip(folder.id)


@zip_push.post("/api/zip-transfer/pull")
@csrf.exempt
def export_folder() -> Response:
    """Authenticate and export a remote folder if the key owner can manage it.

    :return: ZIP archive response.
    :raises AccessDenied: If authentication or authorization fails.
    :raises RouteException: If the request or export is invalid.
    """
    authenticate_transfer()
    folder = get_remote_folder()
    verify_manage_access(folder)
    return send_file(
        build_folder_zip(folder),
        mimetype="application/zip",
        as_attachment=True,
        download_name="transfer.zip",
    )
