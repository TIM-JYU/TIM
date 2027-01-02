"""Explicit ZIP transfer endpoints."""

import base64
import hashlib
import json
import os
import tempfile
import zipfile
from dataclasses import dataclass
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Mapping

from flask import Blueprint, Response, current_app, g, request, send_file

from sqlalchemy import distinct, func, select

from timApp.auth.accesshelper import (
    AccessDenied,
    get_folder_or_abort,
    verify_logged_in,
    verify_manage_access,
    verify_view_access,
)
from timApp.auth.api_key import (
    ApiKeyDisabled,
    ORIGIN_STATUS_ROUTE,
    ZIP_PUSH,
    ZIP_PUSH_SCOPE,
    folder_targets,
    key_status,
    verify_api_key,
)
from timApp.auth.sessioninfo import get_current_user_object
from timApp.document.docentry import DocEntry
from timApp.document.translation.translation import Translation
from timApp.folder.folder import Folder
from timApp.item.zip_attachments import (
    Attachment,
    safe_relative_path,
    attach_files,
    files_added_since,
    files_manifest_json,
    FileInfo,
    UploadIndex,
    find_known_upload,
    folder_files,
    is_shown_to_all,
    read_files_manifest,
    translation_zip_path,
    with_translations,
)
from timApp.item.zip_file_places import beside_document, in_local_files, owner_path
from timApp.item.zip_export import (
    ImporterLimits,
    OnlyItems,
    PushTarget,
    SeparateFile,
    build_folder_zip,
    item_pattern,
    read_only_items,
    send_zip,
    transfer_storage,
    transfer_temp_file,
)
from timApp.item.zip_ids import (
    KeptFile,
    NO_MACHINE_ID,
    files_here,
    is_own_id,
    kept_files,
    renamed_copies,
    this_machine,
)
from timApp.item.zip_import import (
    MAX_ENTRIES,
    MAX_UNCOMPRESSED_SIZE,
    NOT_DELETED,
    FetchLeftOut,
    display_location,
    folder_display_name,
    import_zip,
    import_zip_result,
    ImportOptions,
    parse_base_time,
)
from timApp.item.zip_push_network import RemoteTim
from timApp.item.zip_sync_state import ZipSyncState, find_sync_state, save_sync_state
from timApp.tim_app import csrf
from timApp.timdb.sqa import db
from timApp.item.block import BlockType
from timApp.upload.uploadedfile import UploadedFile, get_storage_path
from timApp.user.user import User
from timApp.util.file_utils import compute_file_sha1
from timApp.util.flask.requesthelper import NotExist, RouteException
from timApp.util.flask.responsehelper import json_response, to_json_str
from timApp.util.utils import get_current_time
from timApp.util.logger import StepTimer
from timApp.item.zip_progress import (
    read_progress,
    report_progress,
    start_progress,
    valid_progress_id,
)

try:
    from flask_babel import gettext as _
except ImportError:  # pragma: no cover
    from gettext import gettext as _

zip_push = Blueprint("zip_push", __name__)

# After this many failures in a row the other files are not tried, as the
# remote TIM probably does not answer.
MAX_FILE_FAILURES = 3
# Limits of a remote TIM that does not tell them: the defaults of TIM.
DEFAULT_REQUEST_SIZE = 50 * 1024 * 1024
# Room for the other form fields in the request of a push.
FORM_FIELDS_SIZE = 16 * 1024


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


def only_field() -> OnlyItems | None:
    """Read the form field only: the items that a pull is limited to.

    :return: The items, or None without the field.
    :raises RouteException: If the field is invalid.
    """
    try:
        return read_only_items(json.loads(request.form.get("only") or "null"))
    except (json.JSONDecodeError, ValueError) as e:
        raise RouteException(f"Invalid field only: {e}") from e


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


@dataclass
class TransferRequest:
    """A validated push, pull or sync request from the manage page."""

    url: str
    folder: str
    username: str
    key: str
    pin: str
    force: bool
    # Whether to transfer also files larger than ZIP_TRANSFER_MAX_FILE_SIZE.
    large_files: bool = False
    # Whether to delete also when a transfer would move a large part of a
    # folder to the trash (see deletion_brake).
    allow_deletions: bool = False
    # Whether the receiving machine gives its documents the ids of the sending
    # one at the same paths (see zip_adopt): here in a pull, there in a push.
    adopt: bool = False
    # What a sync does if the folders were synced before but all the documents of
    # one side are gone (see empty_side): "restore" takes them from the other
    # side as in a first sync, "delete" deletes them there too, None asks.
    when_empty: str | None = None


def read_transfer_request(name: str) -> TransferRequest:
    """Read and validate the JSON body of a manage page transfer request.

    :param name: Request name used in the error message, such as "push".
    :return: The validated request.
    :raises RouteException: If the request or a field is invalid.
    """
    data = request.get_json(silent=True)
    if not isinstance(data, dict):
        raise RouteException(f"Invalid {name} request.")
    force = data.get("force", False)
    if not isinstance(force, bool):
        raise RouteException("Invalid force option.")
    large_files = data.get("large_files", False)
    if not isinstance(large_files, bool):
        raise RouteException("Invalid large_files option.")
    allow_deletions = data.get("allow_deletions", False)
    if not isinstance(allow_deletions, bool):
        raise RouteException("Invalid allow_deletions option.")
    adopt = data.get("adopt", False)
    if not isinstance(adopt, bool):
        raise RouteException("Invalid adopt option.")
    if adopt and name == "sync":
        raise RouteException(
            _(
                "The option Match the same paths by id works in a pull and in a push, "
                "not in a sync, which transfers both ways. Pull or push first, then "
                "sync."
            )
        )
    when_empty = data.get("when_empty")
    if when_empty not in (None, "restore", "delete"):
        raise RouteException("Invalid when_empty option.")
    return TransferRequest(
        when_empty=when_empty,
        url=required_text(data.get("url"), "address", 2048),
        folder=folder_path(data.get("folder")),
        username=required_text(data.get("username"), "username", 256),
        key=required_text(data.get("key"), "key", 80),
        pin=required_text(data.get("pin"), "PIN", 128),
        force=force,
        large_files=large_files,
        allow_deletions=allow_deletions,
        adopt=adopt,
    )


def last_sync(folder: Folder, req: TransferRequest, force: bool) -> ZipSyncState | None:
    """Find the last sync, whose version is the Base of a transfer.

    :param folder: Local folder.
    :param req: Validated transfer request.
    :param force: Whether the destination becomes like the source.
    :return: The state, or None if there is no Base: in a forced transfer, in a
        first sync, or if a sync must act as the first.
    """
    if force or req.when_empty == "restore":
        return None
    return find_sync_state(folder.id, req.url, req.folder)


def count_documents(folder: Folder) -> int:
    """Count the documents of a folder and its subfolders.

    :param folder: The folder.
    :return: The number of the documents, without translations.
    """
    return (
        db.session.scalar(
            select(func.count(distinct(DocEntry.id))).filter(
                DocEntry.name.startswith(folder.path + "/", autoescape=True)
            )
        )
        or 0
    )


def empty_side(
    folder: Folder, req: TransferRequest, remote: RemoteTim
) -> dict[str, Any] | None:
    """Tell whether a sync cannot know what the user means with an empty folder.

    A sync deletes what the other side deleted since the last sync. If one side
    has no documents left, it looks the same as a new folder, but it would
    empty the other side too. So the user is asked first.

    :param folder: Local folder.
    :param req: Validated transfer request.
    :param remote: The remote TIM of the request.
    :return: The empty side ("here" or "remote") as empty_side, the number of
        documents on the other side as documents, and the time of the last
        sync as synced_at; or None if there is nothing to ask.
    """
    state = find_sync_state(folder.id, req.url, req.folder)
    if state is None or req.when_empty is not None:
        return None
    here = count_documents(folder)
    there = remote.ask_files("[]").documents
    if there is None or bool(here) == bool(there):
        return None
    return {
        "empty_side": "remote" if here else "here",
        "documents": here or there,
        "synced_at": state.local_synced_at,
    }


def remote_tim(req: TransferRequest) -> RemoteTim:
    """Return the remote TIM of a transfer request, to be used in with.

    :param req: Validated transfer request.
    :return: The remote TIM, not yet connected.
    """
    return RemoteTim(
        req.url,
        req.username,
        req.key,
        req.pin,
        req.folder,
        current_app.config["ZIP_PUSH_ALLOW_HTTP"],
        current_app.config["ZIP_PUSH_ALLOWED_NETWORKS"],
        current_app.config["ZIP_PUSH_READ_TIMEOUT"],
    )


def _parse_time(value: object) -> datetime | None:
    """Parse an ISO 8601 time from an import result, or return None."""
    if not isinstance(value, str):
        return None
    try:
        parsed = datetime.fromisoformat(value)
    except ValueError:
        return None
    return parsed.replace(tzinfo=timezone.utc) if parsed.tzinfo is None else parsed


def skipped_items(result: dict[str, Any]) -> set[str]:
    """Return the documents and folders that an import skipped.

    :param result: Import result; its skipped files have kind "file", and
        the documents kept on purpose kind "kept" or, by the deletion brake,
        "braked".
    :return: Paths of the skipped documents and folders, but not of those
        kept on purpose.
    """
    skipped = result.get("skipped")
    return {
        item["path"]
        for item in (skipped if isinstance(skipped, list) else [])
        if isinstance(item, dict)
        and item.get("kind") not in ("file", "kept", "braked")
        and isinstance(item.get("path"), str)
    }


def not_imported_items(result: dict[str, Any]) -> set[str]:
    """Return the documents and folders whose content an import skipped.

    These are those of skipped_items, but not those that it only refused
    to delete, which the other side may still import.

    :param result: Import result.
    :return: Paths of the items.
    """
    refused = {
        item.get("path")
        for item in result.get("skipped") or []
        if isinstance(item, dict) and item.get("kind") == NOT_DELETED
    }
    return skipped_items(result) - refused


def _record_sync(
    folder: Folder,
    req: TransferRequest,
    result: dict[str, Any],
    local_time: datetime | None,
    remote_time: datetime | None,
    more_skipped: set[str] | None = None,
) -> None:
    """Save when the folders were the same, if the transfer made them so.

    The documents and folders that were skipped, such as documents with
    errors in their structure, were not the same; they are saved with the
    state, and the next sync merges them again instead of taking them as
    unchanged. So one broken document does not leave the whole folder
    without a Base. Skipped files do not matter: the merge is of documents
    only, and files are compared by content each time. The result gets
    sync_state_saved telling whether the state was saved.

    :param folder: Local folder.
    :param req: Validated transfer request.
    :param result: Import result to which sync_state_saved is added.
    :param local_time: The time on the local clock, or None if unknown.
    :param remote_time: The time on the remote clock, or None if unknown.
    :param more_skipped: Items that an earlier step of the transfer skipped,
        as the push of a sync.

    The documents that the import lists as edited_meanwhile are saved as
    skipped too: someone saved them during the import, so they may differ
    from the other side although they were saved before the time.
    """
    saved = local_time is not None and remote_time is not None
    # Saved by someone else during the import, so not the same then.
    meanwhile = result.get("edited_meanwhile")
    edited = {
        path
        for path in (meanwhile if isinstance(meanwhile, list) else [])
        if isinstance(path, str)
    }
    if local_time is not None and remote_time is not None:
        save_sync_state(
            folder.id,
            req.url,
            req.folder,
            local_time,
            remote_time,
            skipped_items(result) | edited | (more_skipped or set()),
        )
    result["sync_state_saved"] = saved


def only_new_documents(result: dict[str, Any]) -> bool:
    """Tell whether an import only created documents.

    An empty folder can still get a document that the TIM has already, from
    the trash or from another folder. It is merged, so it may differ from the
    other side.

    :param result: Import result.
    :return: True if no document was there before the import.
    """
    return not any(
        result.get(name)
        for name in ("updated_documents", "unchanged_documents", "partial", "marked")
    )


def push_to_remote(
    source: Folder,
    req: TransferRequest,
    remote: RemoteTim,
    force: bool,
    record_first: bool = False,
) -> tuple[dict, datetime]:
    """Export a local folder and push it to the remote TIM of the request.

    Without force, the remote TIM merges against its version from the last
    time the folders were the same, and the ZIP marks the documents not
    changed here since then. After a force push the folders are the same
    again, so that time is saved. It is saved also after the first push to a
    folder without documents, so that a later sync can merge. If the folder
    had documents, a sync would take those missing here as deleted here.

    The files that the remote TIM has already are not sent. Those that do
    not fit in the ZIP are sent one by one after it; a file over the limit of
    one file is sent only if the request has large_files.

    :param source: Local source folder; the caller checks manage access.
    :param req: Validated transfer request.
    :param remote: The remote TIM of the request.
    :param force: Whether the remote imports the archive in force mode.
    :param record_first: Whether the time of a first push to a folder without
        documents is saved; a sync saves the time itself after its pull.
    :return: Validated remote import result and the local export time.
    :raises RouteException: If the transfer fails.
    """
    # Force ignores the last sync: the destination becomes like the source.
    state = last_sync(source, req, force)
    first = (
        record_first
        and not force
        and find_sync_state(source.id, req.url, req.folder) is None
        and remote.ask_files("[]").documents == 0
    )
    exported_at = get_current_time()
    upload_limit: int | None = None

    def ask(files: dict[str, FileInfo]) -> ImporterLimits:
        """Ask the remote TIM which files it has; see PushTarget.

        :param files: The files of the export by path.
        :return: The known files and the limits of the remote TIM.
        """
        nonlocal upload_limit
        answer = remote.ask_files(files_manifest_json(files))
        upload_limit = answer.max_upload_size
        return ImporterLimits(
            answer.known,
            (answer.max_request_size or DEFAULT_REQUEST_SIZE) - FORM_FIELDS_SIZE,
            answer.max_unpacked_size or MAX_UNCOMPRESSED_SIZE,
            answer.max_file_size,
        )

    target = PushTarget(ask, req.large_files)
    timer = StepTimer(f"Push from {source.path} to {req.url}")
    with build_folder_zip(
        source,
        base_time=state.local_synced_at if state else None,
        target=target,
        merge_again=state.skipped_paths if state else None,
    ) as archive:
        timer.step("built the ZIP")
        report_progress(_("Sending the ZIP to the other TIM, which imports it"))
        result = remote.push(
            archive,
            force=force,
            allow_deletions=req.allow_deletions,
            base_time=state.remote_synced_at if state else None,
            source_name=folder_display_name(source.path),
            adopt=req.adopt,
        )
    timer.step("sent the ZIP; the remote TIM imported it")
    if target.separate:
        report_progress(_("Sending the large files"))
        send_separate_files(remote, target.separate, upload_limit, result)
        timer.step(f"sent {len(target.separate)} files alone")
    if force or (first and only_new_documents(result)):
        _record_sync(
            source, req, result, exported_at, _parse_time(result.get("imported_at"))
        )
    timer.done()
    return result, exported_at


def error_text(e: Exception) -> str:
    """Return the message of an error for the result of a transfer.

    :param e: The error.
    :return: The message, without the HTTP status of a RouteException.
    """
    described = e.description if isinstance(e, RouteException) else None
    return described or str(e)


def send_separate_files(
    remote: RemoteTim,
    files: list[SeparateFile],
    limit: int | None,
    result: dict[str, Any],
) -> None:
    """Send the files that did not go in the ZIP of a push, one by one.

    A file that fails is told in skipped, and the others are still sent.

    :param remote: The remote TIM of the push.
    :param files: The files to send.
    :param limit: The largest file that the remote takes, or None.
    :param result: Import result of the push, to which the files are added as
        if they had been in the ZIP.
    """
    attached: list[dict[str, str]] = []
    unchanged: list[dict[str, str]] = []
    skipped: list[dict[str, str]] = []
    failures = 0
    error = ""
    for file in files:
        if limit is not None and file.size > limit:
            reason = _("The file is larger than the limit of the remote TIM.")
            skipped.append({"path": file.path, "reason": reason})
            continue
        if failures < MAX_FILE_FAILURES:
            try:
                with file.upload.filesystem_path.open("rb") as content:
                    answer = remote.upload_file(
                        file.path,
                        file.sha1,
                        file.size,
                        content,
                        file.documents,
                        file.upload.id if this_machine() != NO_MACHINE_ID else None,
                    )
                attached.extend(answer["attached"])
                unchanged.extend(answer["unchanged"])
                skipped.extend(answer["skipped"])
                failures = 0
                continue
            except (RouteException, OSError) as e:
                failures += 1
                error = error_text(e)
        reason = _("Could not send the file to the remote TIM: %(error)s") % {
            "error": error
        }
        skipped.append({"path": file.path, "reason": reason})
    arrived = {
        (beside_document(item["path"]), item["document"])
        for item in [*attached, *unchanged]
    }
    missing = result.get("missing_files")
    if isinstance(missing, list):
        # The import did not know that the files were coming.
        result["missing_files"] = [
            item
            for item in missing
            if not isinstance(item, dict)
            or (item.get("path"), item.get("target")) not in arrived
        ]
    counts = result.get("file_counts")
    if isinstance(counts, dict):
        counts["all"] += len({item["path"] for item in [*attached, *unchanged]})
        counts["attached"] += len({item["path"] for item in attached})
    for name, items in (
        ("attached_files", attached),
        ("unchanged_files", unchanged),
        ("skipped", [{**item, "kind": "file"} for item in skipped]),
    ):
        old = result.get(name)
        result[name] = [*(old if isinstance(old, list) else []), *items]


def left_out_fetcher(remote: RemoteTim, directory: Path, large: bool) -> FetchLeftOut:
    """Return a function that fetches the files that a pull left out.

    :param remote: The remote TIM of the pull.
    :param directory: Directory for the files, on the disk of the uploads;
        the import moves the files from there.
    :param large: Whether to fetch also the files that were left out because
        of their own size; the others only did not fit in the ZIP.
    :return: The function, for import_zip_result.
    """
    limit = current_app.config.get("ZIP_TRANSFER_MAX_UPLOAD_SIZE")

    def fetch(
        items: list[dict[str, Any]],
    ) -> tuple[list[Attachment], list[dict[str, str]]]:
        """Fetch the files one by one; see FetchLeftOut.

        :param items: Validated entries of left_out_files.
        :return: The fetched files, and {path, reason} of those that failed.
        """
        fetched: list[Attachment] = []
        failed: list[dict[str, str]] = []
        failures = 0
        error = ""
        for number, item in enumerate(items):
            if item["limit"] == "file" and not large:
                continue
            path, size = item["path"], item["size"]
            target = directory / str(number)
            if limit is not None and size > limit:
                reason = _("The file is larger than the limit of this TIM.")
                failed.append({"path": path, "reason": reason})
                continue
            if failures < MAX_FILE_FAILURES:
                try:
                    with target.open("wb") as sink:
                        remote.fetch_file(item["id"], sink, size)
                    sha1 = compute_file_sha1(target)
                    fetched.append(
                        Attachment(path, b"", known_sha1=sha1, source=target)
                    )
                    failures = 0
                    continue
                except (RouteException, OSError) as e:
                    target.unlink(missing_ok=True)
                    failures += 1
                    error = error_text(e)
            reason = _("Could not fetch the file from the source TIM: %(error)s") % {
                "error": error
            }
            failed.append({"path": path, "reason": reason})
        return fetched, failed

    return fetch


def pull_from_remote(
    destination: Folder,
    req: TransferRequest,
    remote: RemoteTim,
    force: bool,
    record: bool,
    local_base_time: datetime | None = None,
    more_skipped: set[str] | None = None,
    leave_alone: set[str] | None = None,
    record_first: bool = False,
) -> dict[str, Any]:
    """Pull the remote folder of the request and import it into a local folder.

    Without force, the import merges against the local version from the last
    time the folders were the same, and the remote ZIP marks the documents
    not changed there since then.

    :param destination: Local destination folder; the caller checks access.
    :param req: Validated transfer request.
    :param remote: The remote TIM of the request.
    :param force: Make the local folder exactly like the remote one.
    :param record: Save the time when the folders were the same after the
        import; true after force and after a sync.
    :param local_base_time: Local Base time to use instead of the last sync.
        In a sync it is the time of the push, because the remote result
        already contains the local content of that time.
    :param more_skipped: Items that the push of a sync skipped, saved with
        the state as those that the pull skipped, so that the next sync
        merges them again.
    :param leave_alone: Items whose content the push of a sync did not
        import. The pull leaves them alone, as the remote TIM does not have
        them as they are here: importing them would revert their local
        changes, and their absence would delete them.
    :param record_first: Save the time also after a first pull to a folder
        without documents, as push_to_remote does.
    :return: Local import result.
    :raises RouteException: If the transfer or import fails.
    """
    state = last_sync(destination, req, force)
    base_time = (local_base_time or state.local_synced_at) if state else None
    first = (
        record_first
        and find_sync_state(destination.id, req.url, req.folder) is None
        and count_documents(destination) == 0
    )
    user = get_current_user_object()
    files = folder_files(
        destination.path,
        [
            doc
            for doc in with_translations(
                destination.get_all_documents(include_subdirs=True)
            )
            if user.has_view_access(doc)
        ],
    )
    timer = StepTimer(f"Pull from {req.url} into {destination.path}")
    with (
        transfer_temp_file() as archive,
        tempfile.TemporaryDirectory(
            prefix=".transfer-", dir=transfer_storage()
        ) as directory,
    ):
        report_progress(_("The other TIM builds its ZIP and sends it"))
        remote.pull(
            archive,
            current_app.config["MAX_CONTENT_LENGTH"] or 50 * 1024 * 1024,
            MAX_UNCOMPRESSED_SIZE,
            files_manifest_json(files),
            base_time=state.remote_synced_at if state else None,
        )
        size = archive.seek(0, 2)
        timer.step(f"received {size / (1024 * 1024):.1f} MB")
        archive.seek(0)
        options = ImportOptions(
            force=force,
            base_time=base_time,
            source_name=display_location(req.url, req.folder),
            fetch_left_out=left_out_fetcher(remote, Path(directory), req.large_files),
            merge_again=state.skipped_paths if state else set(),
            allow_deletions=req.allow_deletions,
            leave_alone=leave_alone or set(),
            # In a sync, saves after the push are not on the remote TIM.
            edits_since=local_base_time,
            adopt=req.adopt,
        )
        result = import_zip_result(destination.id, archive, options)
    if record or (first and only_new_documents(result)):
        _record_sync(
            destination,
            req,
            result,
            _parse_time(result.get("imported_at")),
            _parse_time(result.get("exported_at")),
            more_skipped,
        )
    timer.done()
    return result


def start_request_progress() -> None:
    """Write the progress of this transfer, if the client gave a progress id.

    The id is "progress" of the JSON body or of the form.
    """
    data = request.get_json(silent=True)
    value = data.get("progress") if isinstance(data, dict) else None
    start_progress(
        get_current_user_object().id,
        valid_progress_id(value or request.form.get("progress")),
    )


@zip_push.get("/manage/zip-progress/<progress_id>")
def transfer_progress(progress_id: str) -> Response:
    """Tell what a transfer of the current user is doing.

    :param progress_id: The id that the client gave the transfer.
    :return: JSON with text and at (seconds since the epoch), or {} if the
        transfer has not told anything yet.
    :raises RouteException: If the id is invalid.
    """
    verify_logged_in()
    valid = valid_progress_id(progress_id)
    if valid is None:
        raise RouteException("Invalid progress id.")
    return json_response(read_progress(get_current_user_object().id, valid) or {})


@zip_push.post("/api/zip-transfer/progress")
@csrf.exempt
def api_transfer_progress() -> Response:
    """Tell what a transfer of the key owner is doing, for tim_sync.

    The form has the credentials and the progress id as progress.

    :return: As transfer_progress.
    :raises AccessDenied: If authentication fails.
    :raises RouteException: If the id is invalid.
    """
    authenticate_transfer()
    valid = valid_progress_id(request.form.get("progress"))
    if valid is None:
        raise RouteException("Invalid progress id.")
    return json_response(read_progress(get_current_user_object().id, valid) or {})


@zip_push.post("/manage/zip-push/<int:folder_id>")
def send_folder(folder_id: int) -> Response:
    """Export a managed local folder and push it to a remote TIM.

    With force, the remote folder is made exactly like the local one.

    :param folder_id: Local source folder ID.
    :return: Remote ZIP import result.
    :raises AccessDenied: If the user lacks required access.
    :raises RouteException: If the request or transfer fails.
    """
    verify_logged_in()
    req = read_transfer_request("push")
    start_request_progress()
    source = get_folder_or_abort(folder_id)
    verify_manage_access(source)
    with remote_tim(req) as remote:
        result, _exported_at = push_to_remote(
            source, req, remote, req.force, record_first=True
        )
    return json_response(result)


@zip_push.post("/manage/zip-push/<int:folder_id>/pull")
def pull_folder(folder_id: int) -> Response:
    """Pull a remote folder ZIP and import it as the current local user.

    With force, the local folder is made exactly like the remote one.

    :param folder_id: Existing local destination folder ID.
    :return: Local ZIP import result.
    :raises AccessDenied: If the user lacks required access.
    :raises RouteException: If the request, transfer or import fails.
    """
    verify_logged_in()
    req = read_transfer_request("pull")
    start_request_progress()
    destination = get_folder_or_abort(folder_id)
    verify_view_access(destination)
    # The state tells every user of the folder what is the same on both
    # sides, so only a manager saves it.
    manager = bool(get_current_user_object().has_manage_access(destination))
    with remote_tim(req) as remote:
        return json_response(
            pull_from_remote(
                destination,
                req,
                remote,
                req.force,
                req.force and manager,
                record_first=manager,
            )
        )


@zip_push.post("/manage/zip-push/<int:folder_id>/sync")
def sync_folder(folder_id: int) -> Response:
    """Push a local folder to a remote TIM and then pull the merged result back.

    Like tim_sync, force is not allowed here: use push or pull with force.

    :param folder_id: Local folder ID.
    :return: JSON with the remote import result as push and the local import
        result as pull; or what empty_side tells, if the user must choose
        first. Then nothing was changed.
    :raises AccessDenied: If the user lacks required access.
    :raises RouteException: If the request or a transfer fails.
    """
    verify_logged_in()
    req = read_transfer_request("sync")
    start_request_progress()
    if req.force:
        raise RouteException("Force is not allowed in sync; use push or pull.")
    folder = get_folder_or_abort(folder_id)
    verify_manage_access(folder)
    if req.when_empty == "delete":
        req.allow_deletions = True
    with remote_tim(req) as remote:
        question = empty_side(folder, req, remote)
        if question is not None:
            return json_response(question)
        pushed, pushed_at = push_to_remote(folder, req, remote, False)
        pulled = pull_from_remote(
            folder,
            req,
            remote,
            False,
            True,
            pushed_at,
            skipped_items(pushed),
            not_imported_items(pushed),
        )
    return json_response({"push": pushed, "pull": pulled})


@zip_push.get("/manage/zip-push/<int:folder_id>/state")
def sync_state(folder_id: int) -> Response:
    """Tell when a folder was last synced with a remote folder.

    The address has the remote TIM as url and its folder as folder.

    :param folder_id: Local folder ID.
    :return: JSON with the time as synced_at, or null if never.
    :raises AccessDenied: If the user cannot manage the folder.
    """
    verify_logged_in()
    folder = get_folder_or_abort(folder_id)
    verify_manage_access(folder)
    state = find_sync_state(
        folder.id, request.args.get("url", ""), request.args.get("folder", "")
    )
    return json_response({"synced_at": state.local_synced_at if state else None})


def authenticate_transfer(credentials: Mapping[str, Any] | None = None) -> None:
    """Authenticate form credentials and set the request-local API user.

    :param credentials: username, key and pin; by default the request form.
    :raises AccessDenied: If authentication fails, the key is disabled or the
        attempt is rate-limited.
    :raises RouteException: If a credential field is invalid.
    """
    values = request.form if credentials is None else credentials
    username = required_text(values.get("username"), "username", 256)
    key = required_text(values.get("key"), "key", 80)
    pin = required_text(values.get("pin"), "PIN", 128)
    try:
        verified = verify_api_key(username, key, pin, ZIP_PUSH_SCOPE)
    except ApiKeyDisabled as e:
        # The settings of the caller are right, so tim_sync must not take
        # this as one of its WRONG_SETTINGS_ERRORS.
        raise AccessDenied(
            _(
                "This API key is disabled. Its owner can enable it again in the "
                "TIM settings."
            )
        ) from e
    if verified is None:
        raise AccessDenied("Invalid API credentials or attempt rate exceeded.")
    user_id, target = verified
    user = db.session.get(User, user_id)
    if user is None:
        raise AccessDenied("Invalid API credentials or attempt rate exceeded.")
    g.api_user = user
    g.api_key_target = target


def get_remote_folder(value: str | None = None) -> Folder:
    """Find the existing folder specified in the authenticated request form.

    The folder must be the target folder of the API key or under it.

    :param value: The path of the folder; by default from the request form.
    :return: The requested folder.
    :raises AccessDenied: If the key does not work in the folder.
    :raises NotExist: If the folder does not exist.
    :raises RouteException: If the folder path is invalid.
    """
    path = folder_path(request.form.get("folder") if value is None else value)
    target = g.get("api_key_target") or ""
    if not target:
        raise AccessDenied(
            "This API key has no folder, because it was made before keys had "
            "one. Make a new key for the folder in TIM settings."
        )
    if not ZIP_PUSH.allows(target, path):
        raise AccessDenied(
            "This API key works only in the folder "
            f"{', '.join(folder_targets(target))} and its subfolders."
        )
    folder = Folder.find_by_path(path)
    if folder is None:
        raise NotExist("Remote folder not found.")
    return folder


@zip_push.post(ORIGIN_STATUS_ROUTE)
@csrf.exempt
def personal_key_status() -> Response:
    """Tell a TIM that borrows a key made here whether it is valid and its target.

    The asker must know the owner, prefix and hash of the key, which are in
    the text that copies the key. The key itself is checked by the asker;
    this tells only the target, so that a key is deleted or changed here.

    :return: JSON {"target": target}, with null for no such key.
    """
    data = request.get_json(silent=True)
    if not isinstance(data, dict) or not all(
        isinstance(data.get(k), str) and len(data[k]) <= 256
        for k in ("owner", "prefix", "hash", "scope")
    ):
        raise RouteException("Invalid key status request.")
    return json_response(
        {
            "target": key_status(
                data["owner"], data["prefix"], data["hash"], data["scope"]
            )
        }
    )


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
    start_request_progress()
    return import_zip(folder.id, offers_copy=False)


@zip_push.post("/api/zip-transfer/files")
@csrf.exempt
def known_files() -> Response:
    """Tell which files of a push TIM has already, so they need not be sent.

    The form has the files as JSON, a list of {path, sha1, size, id}, paths
    relative to the folder.

    :return: JSON with the paths of the files that TIM has as known, the size
        limits of TIM for a push, and the number of the documents of the folder.
    :raises AccessDenied: If authentication fails.
    :raises RouteException: If the list is invalid.
    """
    authenticate_transfer()
    folder = get_remote_folder()
    verify_view_access(folder)
    try:
        files = read_files_manifest(json.loads(request.form.get("files") or "[]"))
    except (json.JSONDecodeError, ValueError) as e:
        raise RouteException(f"Invalid file list: {e}") from e
    if len(files) > MAX_ENTRIES:
        raise RouteException("Too many files.")
    user = get_current_user_object()
    # The documents and uploads are read once, not for each file.
    index = UploadIndex(folder.path)
    return json_response(
        {
            "known": [
                path
                for path, info in sorted(files.items())
                if find_known_upload(folder.path, path, info, user, index) is not None
            ],
            # The client leaves larger files out of the push.
            "max_file_size": current_app.config.get("ZIP_TRANSFER_MAX_FILE_SIZE"),
            "max_upload_size": current_app.config.get("ZIP_TRANSFER_MAX_UPLOAD_SIZE"),
            # The whole request of a push, and the content of its ZIP.
            "max_request_size": current_app.config["MAX_CONTENT_LENGTH"],
            "max_unpacked_size": MAX_UNCOMPRESSED_SIZE,
            "documents": count_documents(folder),
        }
    )


# The push result in the ZIP that a sync returns.
SYNC_RESULT_NAME = ".tim-push-result.json"


@zip_push.post("/api/zip-transfer/sync")
@csrf.exempt
def sync_with_local_folder() -> Response:
    """Push a local folder and return the pulled result, in one request.

    The same as a push with sync_deletions followed by a pull, but with one
    authentication, and the pull sees exactly what the push left. The form
    has the ZIP as file and the local files as files (see known_files).
    With fast=true (tim_sync --fast), the ZIP has only documents and
    folders, and the pulled ZIP gets no files, so that the files are not
    compared and the macros of unchanged documents are not expanded. The
    result then lists as new_files_in_tim the files attached in TIM after
    files_since, the files_exported_at of the last pull with the files.
    With only, the pulled ZIP is limited to those items, see read_only_items.
    With list_known, it has a manifest of the files that are left out because
    the local folder has them.

    :return: The folder ZIP, with the push result as SYNC_RESULT_NAME.
    :raises AccessDenied: If authentication or authorization fails.
    :raises RouteException: If the request or archive is invalid.
    """
    authenticate_transfer()
    folder = get_remote_folder()
    # Checked before the push, so that a sync is not left half done.
    verify_view_access(folder)
    verify_manage_access(
        folder,
        message=_(
            "You can read this folder, but synchronizing needs manage access to "
            "it. Get its content with tim_sync --pull."
        ),
    )
    start_request_progress()
    file = request.files.get("file")
    if not file or not file.filename:
        raise RouteException("ZIP file missing.")
    fast = request.form.get("fast") == "true"
    try:
        local = read_files_manifest(json.loads(request.form.get("files") or "[]"))
    except (json.JSONDecodeError, ValueError) as e:
        raise RouteException(f"Invalid file list: {e}") from e
    only = only_field()
    allow_deletions = request.form.get("allow_deletions") == "true"
    options = ImportOptions(sync_deletions=True, allow_deletions=allow_deletions)
    result = import_zip_result(folder.id, file.stream, options)
    exclude = request.form.get("exclude") or None
    since = parse_base_time(request.form.get("files_since")) if fast else None
    if since is not None:
        result["new_files_in_tim"] = files_added_since(
            folder.path,
            since,
            item_pattern(folder.path, exclude, only),
            get_current_user_object(),
        )
    archive = build_folder_zip(
        folder,
        exclude,
        local_files=local,
        with_files=not fast,
        list_known=request.form.get("list_known") == "true",
        only=only,
    )
    with zipfile.ZipFile(archive, "a", zipfile.ZIP_DEFLATED) as zf:
        zf.writestr(SYNC_RESULT_NAME, to_json_str(result))
    return send_zip(archive, "transfer.zip")


@zip_push.post("/api/zip-transfer/script")
@csrf.exempt
def sync_script() -> Response:
    """Return the version of tim_sync.py and, if newer than the caller's, the script.

    No credentials are needed: the script is the same for everyone, and the
    check is made before tim_sync asks for them.

    :return: JSON with the version, and the script text or None.
    """
    from timApp.item import tim_sync

    try:
        caller = int(request.form.get("version", ""))
    except ValueError:
        caller = 0
    script_file = tim_sync.__file__
    newer = tim_sync.SCRIPT_VERSION > caller
    return json_response(
        {
            "version": tim_sync.SCRIPT_VERSION,
            "script": (
                Path(script_file).read_text(encoding="utf-8")
                if newer and script_file is not None
                else None
            ),
        }
    )


@zip_push.post("/api/zip-transfer/file")
@csrf.exempt
def export_file() -> Response:
    """Send one file that a pull left out for its size, streamed from disk.

    The form has the id of the upload, from left_out_files of the pulled
    metadata. The file must belong to a document that has a path in the
    folder and that the user can view, or be one that everyone may see, as
    those that a pull sends of documents outside the folder. The user must
    see the folder, as for a pull. A translation has the paths of its source.

    :return: The file.
    :raises AccessDenied: If authentication fails or the file is not one of
        the folder.
    :raises NotExist: If there is no such file.
    :raises RouteException: If the id is invalid.
    """
    authenticate_transfer()
    folder = get_remote_folder()
    verify_view_access(folder)
    try:
        upload = UploadedFile.find_by_id(int(request.form.get("id") or ""))
    except ValueError as e:
        raise RouteException("Invalid file id.") from e
    if upload is None or not upload.filesystem_path.is_file():
        raise NotExist("No such file.")
    user = get_current_user_object()
    prefix = folder.path + "/"
    if not any(
        doc is not None
        and any(alias.path.startswith(prefix) for alias in doc.aliases)
        and user.has_view_access(doc) is not None
        for doc in (DocEntry.find_by_id(p.id) for p in upload.block.parents)
    ) and not is_shown_to_all(upload):
        raise AccessDenied("The file is not in this folder.")
    return send_file(
        upload.filesystem_path,
        mimetype="application/octet-stream",
        as_attachment=True,
        download_name=upload.filename,
        conditional=False,
    )


UPLOAD_AUTH_SCHEME = "TimTransfer "


@zip_push.post("/api/zip-transfer/upload")
@csrf.exempt
def receive_file() -> Response:
    """Receive one file that a push leaves out for its size, streamed to disk.

    The body is the file itself, not a form, so that it need not fit in the
    request size limit of TIM nor in memory. The credentials are in the
    Authorization header as base64 of JSON {username, key, pin}; the query
    has folder, path (relative to the folder) and sha1. The file is attached
    as in a push: to the documents of the folder that refer to it, or to
    the files document of its folder; a file in local.files, to the document
    that its path tells. The query may have id, the id of the file in the ZIP
    metadata, if the TIM that gave it has a machine id; documents, a JSON list
    of the documents that the file belongs to there; and not_to, a JSON list of document paths (relative to the folder) that get no file: their
    own file of the name was left out of a pull (file_conflicts).

    :return: attached, unchanged and skipped as in a push result.
    :raises AccessDenied: If authentication fails.
    :raises RouteException: If the request is invalid or the file is too
        large or not what the query says.
    """
    header = request.headers.get("Authorization", "")
    if not header.startswith(UPLOAD_AUTH_SCHEME):
        raise AccessDenied("Invalid API credentials or attempt rate exceeded.")
    try:
        credentials = json.loads(base64.b64decode(header[len(UPLOAD_AUTH_SCHEME) :]))
    except ValueError as e:
        raise RouteException("Invalid credentials header.") from e
    if not isinstance(credentials, dict):
        raise RouteException("Invalid credentials header.")
    authenticate_transfer(credentials)
    folder = get_remote_folder(request.args.get("folder"))
    verify_view_access(folder)
    path = request.args.get("path") or ""
    sha1 = (request.args.get("sha1") or "").lower()
    if (
        not safe_relative_path(path)
        or len(path) > 1024
        or (in_local_files(path) and owner_path(path) is None)
    ):
        raise RouteException("Invalid file path.")
    old_id = request.args.get("id", type=int)
    if len(sha1) != 40 or any(c not in "0123456789abcdef" for c in sha1):
        raise RouteException("Invalid SHA-1.")
    not_to = documents_argument("not_to")
    shared = documents_argument("documents")
    size = request.content_length
    if size is None:
        raise RouteException("The size of the file is missing.")
    limit = current_app.config.get("ZIP_TRANSFER_MAX_UPLOAD_SIZE")
    if limit is not None and size > limit:
        raise RouteException(
            f"The file is larger than the limit of TIM ({limit // (1024 * 1024)} MB)."
        )
    # The same disk as the uploads, so that the file is moved, not copied.
    storage = get_storage_path(BlockType.File)
    storage.mkdir(parents=True, exist_ok=True)
    fd, name = tempfile.mkstemp(prefix=".transfer-", dir=storage)
    # mkstemp makes the file 0600; other uploads are readable like this.
    os.chmod(name, 0o644)
    received = Path(name)
    try:
        digest = hashlib.sha1()
        left = size
        # The raw stream: request.stream would refuse more than
        # MAX_CONTENT_LENGTH.
        stream = request.environ["wsgi.input"]
        with os.fdopen(fd, "wb") as out:
            while left > 0:
                chunk = stream.read(min(left, 1024 * 1024))
                if not chunk:
                    break
                digest.update(chunk)
                out.write(chunk)
                left -= len(chunk)
        if left != 0:
            raise RouteException("The file was not received whole.")
        if digest.hexdigest() != sha1:
            raise RouteException("The file differs from its SHA-1.")
        user = get_current_user_object()
        prefix = folder.path + "/"
        documents: set[str] = set()
        for doc in with_translations(folder.get_all_documents(include_subdirs=True)):
            doc_path = doc.path[len(prefix) :]
            if isinstance(doc, Translation):
                doc_path = translation_zip_path(
                    doc_path.rpartition("/")[0], doc.lang_id
                )
            documents.add(doc_path)
        index = UploadIndex(folder.path)
        old = UploadedFile.find_by_id(old_id) if old_id is not None else None
        if old is None or not any(index.in_folder(p.id) for p in old.block.parents):
            # Not a file of this folder, maybe of another TIM.
            old = None
        kept: dict[str, KeptFile] = {}
        if old_id is not None:
            kept = kept_files([{"path": path, "id": old_id, "documents": shared}])
        if old is not None:
            kept = files_here(kept, {path: sha1})
        elif this_machine() == NO_MACHINE_ID or (
            old_id is not None and is_own_id(old_id)
        ):
            kept = renamed_copies(kept)
        result = attach_files(
            folder.path,
            [Attachment(path, b"", known_sha1=sha1, source=received)],
            documents,
            documents,
            set(),
            user,
            user.get_personal_group(),
            {(path, document) for document in not_to},
            kept=kept,
            replaced_ids={path: old.id} if old is not None else None,
            shared={path: shared},
        )
        db.session.commit()
    finally:
        received.unlink(missing_ok=True)
    return json_response(
        {
            "attached": result.attached,
            "unchanged": result.unchanged,
            "skipped": result.skipped,
        }
    )


def documents_argument(name: str) -> list[str]:
    """Read an optional JSON list of document paths from the query.

    :param name: Name of the argument.
    :return: The paths; empty if there is no such argument.
    :raises RouteException: If the list is invalid.
    """
    try:
        paths = json.loads(request.args.get(name) or "[]")
    except ValueError as e:
        raise RouteException(f"Invalid {name}.") from e
    if not isinstance(paths, list) or not all(isinstance(p, str) for p in paths):
        raise RouteException(f"Invalid {name}.")
    return paths


def size_field(name: str) -> int | None:
    """Read an optional size in bytes from the request form.

    :param name: Name of the field.
    :return: The size, or None if there is no such field.
    :raises RouteException: If the size is invalid.
    """
    value = request.form.get(name)
    if not value:
        return None
    if not value.isascii() or not value.isdigit() or len(value) > 15:
        raise RouteException(f"Invalid {name}.")
    return int(value)


@zip_push.post("/api/zip-transfer/pull")
@csrf.exempt
def export_folder() -> Response:
    """Authenticate and export a remote folder if the key owner can see it.

    Only the documents that the key owner may copy are exported.

    The form may have the files of the importing side as files (see
    known_files), list_known to get a manifest of those that are left out
    because of it, and max_size and max_unpacked_size, which the ZIP is not
    filled over; see build_folder_zip. The field only limits the items, see
    read_only_items.

    :return: ZIP archive response.
    :raises AccessDenied: If authentication or authorization fails.
    :raises RouteException: If the request or export is invalid.
    """
    authenticate_transfer()
    folder = get_remote_folder()
    verify_view_access(folder)
    start_request_progress()
    try:
        local = read_files_manifest(json.loads(request.form.get("files") or "[]"))
    except (json.JSONDecodeError, ValueError) as e:
        raise RouteException(f"Invalid file list: {e}") from e
    archive = build_folder_zip(
        folder,
        request.form.get("exclude") or None,
        base_time=parse_base_time(request.form.get("base_time")),
        local_files=local,
        max_size=size_field("max_size"),
        max_unpacked_size=size_field("max_unpacked_size"),
        list_known=request.form.get("list_known") == "true",
        only=only_field(),
    )
    return send_zip(archive, "transfer.zip")
