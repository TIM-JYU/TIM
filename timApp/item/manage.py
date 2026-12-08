"""Routes for manage view."""

import json
import re
import struct
import zipfile
from collections.abc import Sequence
from dataclasses import dataclass, field
from datetime import datetime, timedelta, timezone
from enum import Enum
from pathlib import Path
from re import Pattern
from io import BytesIO
from urllib.parse import urlparse, parse_qsl, urlencode

from flask import current_app, redirect
from flask import render_template, Response, send_file
from flask import request
from isodate import Duration
from sqlalchemy import select

from timApp.auth.accesshelper import (
    verify_manage_access,
    verify_ownership,
    verify_view_access,
    has_ownership,
    verify_edit_access,
    get_doc_or_abort,
    get_item_or_abort,
    get_folder_or_abort,
    AccessDenied,
    get_single_view_access,
    has_edit_access,
    verify_admin,
)
from timApp.auth.accesstype import AccessType
from timApp.auth.auth_models import AccessTypeModel, BlockAccess
from timApp.auth.sessioninfo import get_current_user_group_object
from timApp.auth.sessioninfo import get_current_user_object
from timApp.document.create_item import copy_document_and_enum_translations
from timApp.document.docentry import DocEntry
from timApp.document.docinfo import find_free_name, DocInfo
from timApp.document.exceptions import ValidationException
from timApp.folder.createopts import FolderCreationOptions
from timApp.folder.folder import Folder, path_includes
from timApp.item.block import BlockType, Block, copy_default_rights
from timApp.item.copy_rights import copy_rights
from timApp.item.deleting import soft_delete_document, get_trash_folder
from timApp.item.item import Item, ItemBase
from timApp.item.validation import (
    validate_item,
    validate_item_and_create_intermediate_folders,
    has_special_chars,
)
from timApp.item.zip_import import ZIP_METADATA_NAME, import_zip
from timApp.plugin.jsrunner.util import (
    save_fields,
    FieldSaveRequest,
    FieldSaveUserEntry,
)
from timApp.timdb.sqa import db, run_sql
from timApp.user.user import User, ItemOrBlock
from timApp.user.usergroup import UserGroup
from timApp.user.users import (
    remove_default_access,
    get_default_rights_holders,
    get_rights_holders,
    remove_access,
)
from timApp.user.userutils import (
    grant_access,
    grant_default_access,
    is_some_default_right_document,
    ReplaceAccessAction,
    expire_access,
)
from timApp.util.flask.requesthelper import (
    get_option,
    RouteException,
    NotExist,
)
from timApp.util.flask.responsehelper import (
    json_response,
    ok_response,
    get_grid_modules,
    safe_redirect,
)
from timApp.util.flask.typedblueprint import TypedBlueprint
from timApp.util.logger import log_info
from timApp.util.utils import (
    remove_path_special_chars,
    split_location,
    join_location,
    get_current_time,
    cached_property,
    seq_to_str,
    local_timezone,
)
from timApp.velp.velp import delete_velp_group, DEFAULT_PERSONAL_VELP_GROUP_NAME
from timApp.velp.velp_models import VelpGroup
from timApp.velp.velpgroups import (
    get_groups_from_document_table,
)

manage_page = TypedBlueprint(
    "manage_page", __name__, url_prefix=""
)  # TODO: Better URL prefix.


@manage_page.get("/manage/<path:path>")
def manage(path: str) -> Response | str:
    if has_special_chars(path):
        qs = request.query_string.decode("utf-8")
        return redirect(
            remove_path_special_chars(request.path) + (f"?{qs}" if qs else "")
        )
    item = DocEntry.find_by_path(path, fallback_to_id=True)
    if item is None:
        item = Folder.find_by_path(path, fallback_to_id=True)
        if item is None:
            raise NotExist()

    verify_view_access(item)

    if isinstance(item, Folder):
        translations = None
    else:
        if has_edit_access(item):
            item.serialize_content = True
            item.changelog_length = get_option(request, "history", 100)
        item.serialization_route = "manage"
        translations = item.translations

    # For the result going to browser, see DocInfo toJson()
    # noinspection unresolved-references
    return render_template(
        "manage.jinja2",
        route="manage",
        translations=translations,
        item=item,
        js=["angular-ui-grid"],
        jsMods=get_grid_modules(),
        orgs=UserGroup.get_organizations(),
        access_types=run_sql(select(AccessTypeModel)).scalars().all(),
    )


@manage_page.get("/changelog/<int:doc_id>/complete")
def get_complete_changelog(doc_id: int) -> Response:
    doc = get_doc_or_abort(doc_id)
    verify_manage_access(doc)
    return json_response({"versions": doc.get_changelog_with_names(complete=True)})


@manage_page.get("/changelog/<int:doc_id>/<int:length>")
def get_changelog(doc_id: int, length: int) -> Response:
    doc = get_doc_or_abort(doc_id)
    verify_manage_access(doc)
    return json_response({"versions": doc.get_changelog_with_names(length)})


class TimeType(Enum):
    always = 0
    range = 1
    duration = 2


@dataclass
class TimeOpt:
    type: TimeType
    duration: Duration | None = None
    to: datetime | None = None
    ffrom: datetime | None = field(metadata={"data_key": "from"}, default=None)
    durationTo: datetime | None = None
    durationFrom: datetime | None = None

    @cached_property
    def effective_opt(self):
        acc_to = None
        dur_from = None
        dur_to = None
        duration = None
        accessible_from = get_current_time()
        if self.type == TimeType.range:
            accessible_from = self.ffrom
            acc_to = self.to
        if self.type == TimeType.duration:
            accessible_from = None
            dur_from = self.durationFrom
            acc_to = self.to
            dur_to = self.durationTo
            duration = self.duration_timedelta
        return TimeOpt(
            type=self.type,
            duration=duration,
            to=acc_to,
            ffrom=accessible_from,
            durationFrom=dur_from,
            durationTo=dur_to,
        )

    @property
    def duration_timedelta(self):
        if not self.duration:
            return None
        if isinstance(self.duration, timedelta):
            return self.duration
        try:
            return self.duration.totimedelta(start=datetime.min)
        except (OverflowError, ValueError):
            raise RouteException("Duration is too long.")


class EditOption(Enum):
    Add = "add"
    Remove = "remove"


@dataclass
class PermissionEditModelBase:
    type: AccessType = field(metadata={"by_value": True})
    time: TimeOpt
    groups: list[str]
    confirm: bool | None

    def __post_init__(self):
        if self.confirm and self.time.type == TimeType.range and self.time.ffrom:
            raise RouteException("Cannot require confirm with start time set")

    @cached_property
    def group_objects(self):
        return (
            run_sql(select(UserGroup).filter(UserGroup.name.in_(self.groups)))
            .scalars()
            .all()
        )

    @property
    def nonexistent_groups(self):
        return sorted(list(set(self.groups) - {g.name for g in self.group_objects}))


@dataclass
class PermissionEditModel(PermissionEditModelBase):
    edit_velp_group_perms: bool = True
    edit_translation_perms: bool = True


@dataclass
class PermissionSingleEditModel(PermissionEditModelBase):
    id: int
    edit_velp_group_perms: bool = True
    edit_translation_perms: bool = True


class DefaultItemType(Enum):
    document = 0
    folder = 1


@dataclass
class DefaultPermissionModelBase:
    item_type: DefaultItemType


@dataclass
class DefaultPermissionModel(PermissionSingleEditModel, DefaultPermissionModelBase):
    pass


@dataclass
class PermissionRemoveModelBase:
    id: int
    type: AccessType = field(metadata={"by_value": True})
    group: int


@dataclass
class PermissionRemoveModel(PermissionRemoveModelBase):
    edit_velp_group_perms: bool = True
    edit_translation_perms: bool = True


@dataclass
class DefaultPermissionRemoveModelBase:
    item_type: DefaultItemType


@dataclass
class DefaultPermissionRemoveModel(
    PermissionRemoveModel, DefaultPermissionRemoveModelBase
):
    pass


@dataclass
class PermissionMassEditModelBase:
    ids: list[int]
    action: EditOption = field(metadata={"by_value": True})


@dataclass
class PermissionMassEditModel(PermissionEditModel, PermissionMassEditModelBase):
    pass


def parse_hours_minutes(value: str | int | float) -> tuple[int, int]:
    s = str(value).strip()

    if not s:
        raise ValueError("Empty duration")

    # Muoto H:MM, esim. 2:40
    if ":" in s:
        parts = s.split(":")
        if len(parts) != 2:
            raise ValueError(f"Allowed only format h:mm : {value!r}")

        h_str, m_str = parts
        hours = int(h_str)
        minutes = int(m_str)

        if hours < 0 or minutes < 0 or minutes >= 60:
            raise ValueError(f"Invalid duration format: {value!r}")

        return hours, minutes

    # Muoto desimaalitunteina, esim. 2 tai 2.66
    s = s.replace(",", ".")
    try:
        hours_float = float(s)
    except ValueError:
        raise ValueError(f"Invalid duration format: {value!r}")

    if hours_float < 0:
        raise ValueError(f"Invalid duration format: {value!r}")

    total_minutes = round(hours_float * 60)
    hours, minutes = divmod(total_minutes, 60)
    return hours, minutes


@manage_page.get("/permissions/add/<int:doc_id>/<username>")
def add_permission_basic(
    doc_id: int, username: str, vtype: str, duration: str
) -> Response:
    if vtype != "view":
        raise RouteException("Only 'view' is allowed to prevent misuse")

    i = get_item_or_abort(doc_id)

    settings = i.document.get_settings()
    if not settings.allow_url_permission_edits():
        raise AccessDenied(
            "The document permissions cannot be edited via URLs. Add `allow_url_permission_edits: true` to document settings to allow this."
        )

    verify_permission_edit_access(i, AccessType.view)
    try:
        h, m = parse_hours_minutes(duration)
    except ValueError as e:
        return json_response({"message": str(e)})

    p_model = PermissionEditModel(
        type=AccessType.view,
        groups=[username],
        time=TimeOpt(
            type=TimeType.duration,
            duration=Duration(hours=h, minutes=m),
        ),
        confirm=False,
    )

    accs = add_perm(
        p_model,
        i,
        replace_active_duration=False,
    )
    res_message = ""
    if accs:
        a = accs[0]
        is_new = any(access in db.session.new for access in accs)
        modified = any(db.session.is_modified(access) for access in accs)

        if is_new:
            log_right(f"added {a.info_str} for {username} in {i.path}")
            res_message = "Added right"
        elif modified:
            log_right(f"updated to {a.info_str} for {username} in {i.path}")
            res_message = "Updated existing right"
        else:
            log_right(
                f"skipped {a.info_str} for {username} in {i.path} because an active right already exists"
            )
            res_message = "Skipped, because an active right already exists. Expire the active right first."
        db.session.commit()
    return json_response({"message": res_message})


@manage_page.put("/permissions/add", model=PermissionSingleEditModel)
def add_permission(m: PermissionSingleEditModel):
    i = get_item_or_abort(m.id)
    is_owner = verify_permission_edit_access(i, m.type)
    accs = add_perm(m, i)
    if accs:
        check_ownership_loss(is_owner, i)

        found_groups = {x.usergroup.name for x in accs}
        not_found_groups = set(m.groups) - found_groups
        log_right(
            f"added {accs[0].info_str} for {seq_to_str([x.usergroup.name for x in accs])} in {seq_to_str(list(str(x.block.id) for x in accs))}"
        )
        if not_found_groups:
            log_right(
                f"skipped {seq_to_str(list(not_found_groups))} in {i.path} because usergroup not found"
            )

        db.session.commit()
    return permission_response(m)


def permission_response(m: PermissionEditModelBase):
    return json_response({"not_exist": m.nonexistent_groups})


def log_right(s: str):
    u = get_current_user_object()
    log_info(f"RIGHTS: {u.name} {s}")


def log_task_block(s: str):
    u = get_current_user_object()
    log_info(f"TASKBLOCK: {u.name} {s}")


def get_group_and_doc(doc_id: int, username: str) -> tuple[UserGroup, DocInfo]:
    i = get_item_or_abort(doc_id)
    verify_permission_edit_access(i, AccessType.view)
    g = UserGroup.get_by_name(username)
    if not g:
        raise RouteException("User not found")
    return g, i


def raise_or_redirect(message: str, redir: str | None = None) -> Response:
    if not redir:
        raise RouteException(message)
    url = urlparse(redir)
    query = dict(parse_qsl(url.query))
    query["error"] = message
    return safe_redirect(url._replace(query=urlencode(query)).geturl())


def is_velp_group_in_document(vg: VelpGroup, d: DocInfo) -> bool:
    """Check that the velp group is in the correct path in relation to the parent document"""
    res = False
    vg_path = get_doc_or_abort(vg.id).path
    doc_name = d.short_name
    doc_folder = d.path_without_lang.rsplit("/", maxsplit=1)[0]
    if vg_path == f"{doc_folder}/velp-groups/{doc_name}/{vg.name}":
        res = True
    return res


@manage_page.get("/permissions/expire/<int:doc_id>/<username>")
def expire_permission_url(doc_id: int, username: str, redir: str | None = None):
    g, i = get_group_and_doc(doc_id, username)
    ba, was_expired = expire_access(g, i, AccessType.view)
    if not ba:
        return raise_or_redirect("Right not found.", redir)
    if was_expired:
        return raise_or_redirect("Right is already expired.", redir)
    # also expire permissions for document's velp groups and translations
    expire_doc_velp_groups_perms(i.id, g)
    expire_doc_translation_perms(i.id, g)

    db.session.commit()
    return ok_response() if not redir else safe_redirect(redir)


def expire_doc_velp_groups_perms(doc_id: int, ug: UserGroup) -> None:
    """Expire view permissions for a document's VelpGroups for a specific UserGroup

    :param doc_id: ID for the document
    :param ug: UserGroup whose permissions will be expired
    """
    vgs = get_groups_from_document_table(doc_id, None)
    doc = get_doc_or_abort(doc_id)
    accs: list[BlockAccess] = []
    for vg in vgs:
        # Only expire permissions from velp groups attached to the document
        if is_velp_group_in_document(vg, doc):
            # TODO Should this apply to ALL permissions, instead of just 'view'?
            acc: BlockAccess | None = (
                run_sql(
                    select(BlockAccess)
                    .filter_by(
                        type=AccessType.view.value,
                        block_id=vg.id,
                        usergroup_id=ug.id,
                    )
                    .limit(1)
                )
                .scalars()
                .first()
            )
            if acc:
                accs.append(acc)
    for a in accs:
        a.accessible_to = get_current_time()
        if a.duration:
            a.duration, a.duration_from, a.duration_to = None, None, None


def expire_doc_translation_perms(doc_id: int, ug: UserGroup) -> None:
    """Expire view permissions for a document's translations for a specific UserGroup

    :param doc_id: ID for the document
    :param ug: UserGroup whose permissions will be expired
    """
    doc = get_doc_or_abort(doc_id)
    accs: list[BlockAccess] = []
    for tr in doc.translations:
        if tr.id == doc.id:
            continue
        # TODO Should this apply to ALL permissions, instead of just 'view'?
        acc: BlockAccess | None = (
            run_sql(
                select(BlockAccess).filter_by(
                    type=AccessType.view.value,
                    block_id=tr.id,
                    usergroup_id=ug.id,
                )
            )
            .scalars()
            .first()
        )
        if acc:
            accs.append(acc)
    for a in accs:
        a.accessible_to = get_current_time()
        if a.duration:
            a.duration, a.duration_from, a.duration_to = None, None, None


@manage_page.get("/permissions/confirm/<int:doc_id>/<username>")
def confirm_permission_url(doc_id: int, username: str, redir: str | None = None):
    g, i = get_group_and_doc(doc_id, username)
    m = PermissionRemoveModel(id=doc_id, type=AccessType.view, group=g.id)
    return do_confirm_permission(m, i, redir)


@manage_page.put("/permissions/confirm", model=PermissionRemoveModel)
def confirm_permission(m: PermissionRemoveModel) -> Response:
    i = get_item_or_abort(m.id)
    verify_permission_edit_access(i, m.type)
    return do_confirm_permission(m, i)


def do_confirm_permission(
    m: PermissionRemoveModel,
    i: DocInfo,
    redir: str | None = None,
    confirm_translations: bool = True,
):
    ba: BlockAccess | None = (
        run_sql(
            select(BlockAccess).filter_by(
                type=m.type.value,
                block_id=m.id,
                usergroup_id=m.group,
            )
        )
        .scalars()
        .first()
    )
    if not ba:
        return raise_or_redirect("Right not found.", redir)
    if not ba.require_confirm:
        return raise_or_redirect(
            f"{m.type.name} right for {ba.usergroup.name} does not require confirmation or it was already confirmed.",
            redir,
        )
    ba.do_confirm()
    ug: UserGroup = db.session.get(UserGroup, m.group)
    log_right(f"confirmed {ba.info_str} for {ug.name} in {i.path}")

    if confirm_translations and i.is_original_translation:
        for tr in i.translations:
            if tr.is_original_translation:
                continue
            try:
                do_confirm_permission(
                    PermissionRemoveModel(tr.block.id, m.type, m.group),
                    tr,
                    redir,
                    confirm_translations=True,
                )
            except RouteException:
                # TODO Do proper exception management here, user should have a list/dialog shown that specifies
                #  which permissions were not set (see /static/scripts/tim/item/rightsEditor.ts)
                pass

    db.session.commit()

    return ok_response() if not redir else safe_redirect(redir)


@manage_page.put("/permissions/edit", model=PermissionMassEditModel)
def edit_permissions(m: PermissionMassEditModel) -> Response:
    groups = m.group_objects
    nonexistent = set(m.groups) - {g.name for g in groups}
    if nonexistent:
        raise RouteException(f"Non-existent groups: {nonexistent}")
    items: Sequence[ItemOrBlock] = (
        run_sql(
            select(Block)
            .filter(
                Block.id.in_(m.ids)
                & Block.type_id.in_([BlockType.Document.value, BlockType.Folder.value])
            )
            .order_by(Block.id)
        )
        .scalars()
        .all()
    )

    modified_permissions = []
    owned_items_before = set()
    for i in items:
        checked_owner = verify_permission_edit_access(i, m.type)
        if checked_owner:
            owned_items_before.add(i)
        if m.action == EditOption.Add:
            accs = add_perm(m, i)
            if accs:
                modified_permissions.extend(accs)
        else:
            for g in groups:
                removed = remove_perm(
                    g, i, m.type, m.edit_translation_perms, m.edit_velp_group_perms
                )
                modified_permissions.extend(removed)

    if m.type == AccessType.owner:
        owned_items_after = set()
        u = get_current_user_object()
        for i in items:
            if u.has_ownership(i):
                owned_items_after.add(i)
        if owned_items_before != owned_items_after:
            raise AccessDenied("You cannot remove ownership from yourself.")

    if modified_permissions:
        action = "added" if m.action == EditOption.Add else "removed"
        for p in modified_permissions:
            log_right(
                f"{action} {p.info_str} for {seq_to_str(m.groups)} in {seq_to_str(list(str(x) for x in m.ids))}"
            )
        db.session.commit()

    return permission_response(m)


def add_perm(
    p: PermissionEditModel | PermissionSingleEditModel,
    item: ItemBase | Block,
    replace_active_duration: (
        bool | ReplaceAccessAction
    ) = ReplaceAccessAction.AlwaysReplace,
) -> list[BlockAccess]:
    if get_current_user_object().get_personal_folder().id == item.id:
        if p.type == AccessType.owner:
            raise AccessDenied("You cannot add owners to your personal folder.")
    opt = p.time.effective_opt
    accs = []

    doc = item.docentries[0] if isinstance(item, Block) and item.docentries else item
    docs: list[ItemOrBlock] = []
    if isinstance(doc, DocInfo) and p.edit_translation_perms:
        docs.extend(doc.translations)
    else:
        docs.append(doc)

    if p.edit_velp_group_perms and isinstance(doc, DocInfo):
        vgs = get_groups_from_document_table(doc.id, None)
        for vg in vgs:
            # Don't add permissions to users' personal velp groups,
            # only add perms to document velp groups in the path:
            # [doc_folder]/velp-groups/[doc-name]/[velp_group]
            if (
                not vg.name == DEFAULT_PERSONAL_VELP_GROUP_NAME
                and is_velp_group_in_document(vg, doc)
            ):
                docs.append(vg.block)

    for d in docs:
        for group in p.group_objects:
            a = grant_access(
                group,
                d,
                p.type,
                accessible_from=opt.ffrom,
                accessible_to=opt.to,
                duration_from=opt.durationFrom,
                duration_to=opt.durationTo,
                duration=opt.duration,
                require_confirm=p.confirm,
                replace_active_duration=replace_active_duration,
            )
            accs.append(a)
    return accs


@manage_page.put("/permissions/remove", model=PermissionRemoveModel)
def remove_permission(m: PermissionRemoveModel) -> Response:
    i = get_item_or_abort(m.id)
    had_ownership = verify_permission_edit_access(i, m.type)
    ug: UserGroup = db.session.get(UserGroup, m.group)
    if not ug:
        raise RouteException("User group not found")
    a = remove_perm(
        ug, i.block, m.type, m.edit_translation_perms, m.edit_velp_group_perms
    )
    check_ownership_loss(had_ownership, i)

    if a:
        log_right(
            f"removed {a[0].info_str} for {ug.name} in {seq_to_str(list(str(x.block_id) for x in a))}"
        )

    db.session.commit()
    return ok_response()


@dataclass
class PermissionClearModelBase:
    paths: list[str]
    type: AccessType = field(metadata={"by_value": True})


@dataclass
class PermissionClearModel(PermissionClearModelBase):
    edit_velp_group_perms: bool = True
    edit_translation_perms: bool = True


@manage_page.put("/permissions/clear", model=PermissionClearModel)
def clear_permissions(m: PermissionClearModel) -> Response:
    for p in m.paths:
        i = DocEntry.find_by_path(p, try_translation=True)
        if not i:
            i = Folder.find_by_path(p)
        if not i:
            raise RouteException(f"Item not found: {p}")
        verify_ownership(i)
        clear_doc_permissions(i, m.type)

        # Clear permissions from document's velp groups and translations
        if m.edit_velp_group_perms and isinstance(i, DocInfo):
            vgs = get_groups_from_document_table(i.id, None)
            for vg in vgs:
                # Only clear perms from velp groups attached to the document
                if is_velp_group_in_document(vg, i):
                    clear_doc_permissions(vg, m.type)

        if m.edit_translation_perms and isinstance(i, DocInfo):
            for tr in i.translations:
                clear_doc_permissions(tr, m.type)

    db.session.commit()
    return ok_response()


def clear_doc_permissions(doc: DocInfo | Folder | VelpGroup, a: AccessType) -> None:
    block = doc.block
    if block is None:
        raise RouteException(f"Cannot clear permissions for item without a block.")
    block.accesses = {
        (ugid, permtype): v
        for (ugid, permtype), v in block.accesses.items()
        if permtype != a.value
    }


# noinspection PyShadowingBuiltins
@manage_page.post("/permissions/selfExpire")
def self_expire_permission(id: int, set_field: str | None = None) -> Response:
    i = get_item_or_abort(id)
    if verify_admin(require=False):
        raise RouteException("Admins cannot expire their own permissions.")

    acc = verify_view_access(i, require=False)
    if not acc:
        return ok_response()
    acc = get_single_view_access(i)

    if set_field:
        cur_user = get_current_user_object()
        save_fields(
            FieldSaveRequest(
                savedata=[
                    FieldSaveUserEntry(
                        user=cur_user.id,
                        fields={set_field: "1"},
                    ),
                ]
            ),
            curr_user=cur_user,
            allow_non_teacher=True,
            current_doc=i,
        )

    acc.accessible_to = get_current_time()

    # Expire perms for document's velp groups and translations
    if isinstance(i, DocInfo | DocEntry):
        expire_doc_velp_groups_perms(i.id, acc.usergroup)
        expire_doc_translation_perms(i.id, acc.usergroup)

    db.session.commit()
    log_right(f"self-expired view access in {i.path}")
    return ok_response()


def remove_perm(
    group: UserGroup,
    b: ItemOrBlock,
    t: AccessType,
    process_translations: bool = True,
    process_velp_groups: bool = True,
) -> list[BlockAccess]:
    """
    Remove permissions from items.
    :param group: UserGroup whose permissions will be revoked.
    :param b: Item to remove permissions from.
    :param t: Type of permission to remove.
    :param process_translations: Whether a document's Translations should also have the corresponding
                              permissions removed.
    :param process_velp_groups: Whether a document's VelpGroups should also have the corresponding
                              permissions removed.
    :return: List of removed permissions.
    """

    item = b.docentries[0] if isinstance(b, Block) and b.docentries else b
    items: list[ItemOrBlock] = []
    if isinstance(item, DocInfo) and process_translations:
        items.extend(item.translations)
    else:
        items.append(item)

    if process_velp_groups and isinstance(item, DocInfo):
        vgs = get_groups_from_document_table(item.id, None)
        for vg in vgs:
            # Remove perms only from velp groups attached to the document
            if is_velp_group_in_document(vg, item):
                items.append(vg.block)

    removed_perms = []
    for d in items:
        perm = remove_access(group, d, t)
        # remove_access returns None if the permissions wasn't found in the item's BlockAccess list,
        # we do not want to carry it further
        if perm:
            removed_perms.append(perm)
    return removed_perms


def check_ownership_loss(had_ownership, item):
    db.session.flush()
    db.session.refresh(item)
    if had_ownership and not has_ownership(item):
        raise AccessDenied("You cannot remove ownership from yourself.")


@manage_page.get("/alias/<int:doc_id>")
def get_doc_names(doc_id: int) -> Response:
    d = get_doc_or_abort(doc_id)
    verify_manage_access(d)
    return json_response(d.aliases)


@manage_page.put("/alias/<int:doc_id>/<path:new_alias>")
def add_alias(doc_id: int, new_alias: str, public: bool = True) -> Response:
    d = get_doc_or_abort(doc_id)
    verify_manage_access(d)

    new_alias = new_alias.strip("/")

    validate_item_and_create_intermediate_folders(
        new_alias, BlockType.Document, get_current_user_group_object()
    )
    d.add_alias(new_alias, public)
    db.session.commit()
    return ok_response()


@manage_page.post("/alias/<path:alias>")
def change_alias(alias: str, new_name: str, public: bool = True) -> Response:
    alias = alias.strip("/")
    new_alias = new_name.strip("/")

    doc = DocEntry.find_by_path(alias, try_translation=False)
    if doc is None:
        raise NotExist("The document does not exist!")

    verify_manage_access(doc)

    if alias != new_alias:
        dst_f = Folder.find_first_existing(new_alias)
        if dst_f is None:
            raise NotExist("The destination folder does not exist.")
        if not get_current_user_object().can_write_to_folder(dst_f):
            raise AccessDenied(
                "You don't have permission to write to the destination folder."
            )
        validate_item_and_create_intermediate_folders(
            new_alias, BlockType.Document, get_current_user_group_object()
        )

    if not isinstance(doc, DocEntry):
        raise NotExist("The document alias does not exist.")
    doc.name = new_alias
    doc.public = public
    if all(not a.public for a in doc.aliases):
        raise RouteException(
            "This is the only visible name for this document, so you cannot make it invisible."
        )
    db.session.commit()
    return ok_response()


@manage_page.delete("/alias/<path:alias>")
def remove_alias(alias: str) -> Response:
    alias = alias.strip("/")

    doc = DocEntry.find_by_path(alias, try_translation=False)
    if doc is None:
        raise NotExist("The document does not exist!")

    verify_manage_access(doc)

    if len(doc.aliases) <= 1:
        raise AccessDenied("You can't delete the only name the document has.")

    f = Folder.find_first_existing(alias)
    if f is None:
        raise NotExist("The destination folder does not exist.")
    if not get_current_user_object().can_write_to_folder(f):
        raise AccessDenied("You don't have permission to write to that folder.")

    db.session.delete(doc)
    db.session.commit()
    return ok_response()


@manage_page.put("/rename/<int:item_id>")
def rename_folder(item_id: int) -> Response:
    new_name = request.get_json()["new_name"].strip("/")

    d = DocEntry.find_by_id(item_id)
    if d:
        raise AccessDenied("Rename route is no longer supported for documents.")

    f = get_folder_or_abort(item_id)
    verify_manage_access(f)

    parent, _ = split_location(new_name)
    parent_f = Folder.find_by_path(parent)

    if parent_f is None:
        # Maybe do a recursive create with permission checks here later?
        raise AccessDenied("The location does not exist.")

    if parent_f.id == item_id:
        raise AccessDenied("A folder cannot contain itself.")

    validate_item(new_name, BlockType.Folder)

    f.rename_path(new_name)
    db.session.commit()
    return json_response({"new_name": new_name})


@manage_page.get("/permissions/get/<int:item_id>")
def get_permissions(item_id: int) -> Response:
    i = get_item_or_abort(item_id)
    verify_manage_access(i)
    grouprights = get_rights_holders(item_id)
    return json_response(
        {
            "grouprights": grouprights,
            "accesstypes": run_sql(select(AccessTypeModel)).scalars().all(),
            "orgs": UserGroup.get_organizations(),
        },
        date_conversion=True,
    )


@manage_page.get("/defaultPermissions/<object_type>/get/<int:folder_id>")
def get_default_document_permissions(folder_id: int, object_type: str) -> Response:
    f = get_folder_or_abort(folder_id)
    verify_manage_access(f)
    grouprights = get_default_rights_holders(f, BlockType.from_str(object_type))
    return json_response({"grouprights": grouprights}, date_conversion=True)


@manage_page.put("/defaultPermissions/add", model=DefaultPermissionModel)
def add_default_doc_permission(m: DefaultPermissionModel) -> Response:
    i = get_folder_or_abort(m.id)
    verify_permission_edit_access(i, m.type)
    opt = m.time.effective_opt
    grant_default_access(
        m.group_objects,
        i,
        m.type,
        BlockType.from_str(m.item_type.name),
        accessible_from=opt.ffrom,
        accessible_to=opt.to,
        duration_from=opt.durationFrom,
        duration_to=opt.durationTo,
        duration=opt.duration,
    )

    db.session.commit()
    return permission_response(m)


@manage_page.put("/defaultPermissions/remove", model=DefaultPermissionRemoveModel)
def remove_default_doc_permission(m: DefaultPermissionRemoveModel) -> Response:
    f = get_folder_or_abort(m.id)
    verify_permission_edit_access(f, m.type)
    ug = db.session.get(UserGroup, m.group)
    if not ug:
        raise NotExist("Usergroup not found")
    remove_default_access(ug, f, m.type, BlockType.from_str(m.item_type.name))
    db.session.commit()
    return ok_response()


def verify_permission_edit_access(i: ItemOrBlock, perm_type: AccessType) -> bool:
    """Verifies that the user has right to edit a permission.

    :param i: The item to check for permission.
    :param perm_type: The permission type.
    :return: True if owner permission was checked, false if just manage access.

    """
    if perm_type == AccessType.owner:
        verify_ownership(i)
        return True
    else:
        verify_manage_access(i)
        return False


@manage_page.delete("/documents/<int:doc_id>")
def del_document(doc_id: int) -> Response:
    d = get_doc_or_abort(doc_id)
    verify_ownership(d)
    soft_delete_document(d)

    # remove attached velp groups
    vgs: list[VelpGroup] = get_groups_from_document_table(d.id, None)
    for vg in vgs:
        # remove all permissions from velp groups attached to the document
        if is_velp_group_in_document(vg, d):
            vg.block.accesses.clear()
            # delete velp group and db references
            delete_velp_group(vg.id)

    db.session.commit()
    return ok_response()


@manage_page.delete("/folders/<int:folder_id>")
def delete_folder(folder_id: int) -> Response:
    f = get_folder_or_abort(folder_id)
    verify_ownership(f)
    if f.location == "users":
        raise AccessDenied("Personal folders cannot be deleted.")
    trash = get_trash_folder()
    if f.location == trash.path:
        raise RouteException("Folder is already deleted.")
    trash_path = find_free_name(trash, f)
    f.rename_path(trash_path)
    db.session.commit()
    return ok_response()


@manage_page.put("/changeTitle/<int:item_id>")
def change_title(item_id: int, new_title: str) -> Response:
    item = get_item_or_abort(item_id)
    verify_edit_access(item)
    item.title = new_title
    db.session.commit()
    return ok_response()


def get_copy_folder_params(folder_id: int, dest: str, exclude: str | None):
    f = get_folder_or_abort(folder_id)
    verify_view_access(f, message=f"Missing view access to folder {f.path}")
    compiled = get_pattern(exclude)
    if path_includes(dest, f.path):
        raise AccessDenied("Cannot copy folder inside of itself.")
    return f, dest, compiled


@dataclass
class CopyOptions:
    copy_active_rights: bool = True
    copy_expired_rights: bool = False
    stop_on_errors: bool = True
    apply_default_rights: bool = False


@manage_page.post("/copy/<int:folder_id>")
def copy_folder_endpoint(
    folder_id: int,
    destination: str,
    exclude: str | None,
    copy_options: CopyOptions = field(default_factory=CopyOptions),
) -> Response:
    nf, errors = do_copy_folder(folder_id, destination, exclude, copy_options)
    return json_response({"new_folder": nf, "errors": [str(e) for e in errors]})


def do_copy_folder(
    folder_id: int,
    destination: str,
    exclude: str | None,
    copy_options: CopyOptions = CopyOptions(),
):
    f, dest, compiled = get_copy_folder_params(folder_id, destination, exclude)
    o = get_current_user_group_object()
    nf = Folder.find_by_path(dest)
    if not nf:
        validate_item_and_create_intermediate_folders(
            dest,
            BlockType.Folder,
            o,
            apply_default_rights=copy_options.apply_default_rights,
        )
        nf = Folder.create(
            dest,
            o,
            creation_opts=FolderCreationOptions(
                apply_default_rights=copy_options.apply_default_rights
            ),
        )
    u = get_current_user_object()
    errors = copy_folder(f, nf, u, compiled, copy_options)
    if errors and copy_options.stop_on_errors:
        db.session.rollback()
    else:
        db.session.commit()
    return nf, errors


def get_pattern(exclude: str | None) -> Pattern[str]:
    if not exclude:
        exclude = "a^"
    try:
        return re.compile(exclude)
    except:
        raise RouteException(f"Wrong pattern format: {exclude}")


@manage_page.post("/copy/<int:folder_id>/preview")
def copy_folder_preview(
    folder_id: int, destination: str, exclude: str | None
) -> Response:
    f, dest, compiled = get_copy_folder_params(folder_id, destination, exclude)
    preview_list = []
    u = get_current_user_object()
    for i in collect_visible_copyable_items(f, compiled, u):
        preview_list.append(
            {
                "to": join_location(dest, i.get_relative_path(f.path)),
                "from": i.path,
            }
        )
    return json_response(
        {
            "preview": preview_list,
            "dest_exists": Folder.find_by_path(dest) is not None,
        }
    )


@manage_page.post("/zip/<int:folder_id>/preview")
def zip_folder_preview(
    folder_id: int, destination: str = "", exclude: str | None = None
) -> Response:
    """Build preview rows for ZIP export using destination and exclude filters.

    :param folder_id: Source folder id.
    :param destination: Optional destination path for copy-style preview.
    :param exclude: Exclude regex pattern.
    :return: JSON response with preview rows.
    """
    f = get_folder_or_abort(folder_id)
    verify_manage_access(f, message=f"Missing manage access to folder {f.path}")
    compiled = get_pattern(exclude)

    preview_list = []
    u = get_current_user_object()
    for i in collect_visible_copyable_items(f, compiled, u):
        rel = i.get_relative_path(f.path)
        if destination and destination != f.path:
            to_path = join_location(destination, rel)
        else:
            to_path = f"zip: {rel}"
        preview_list.append({"from": i.path, "to": to_path})

    return json_response({"preview": preview_list, "dest_exists": False})


@manage_page.post("/zip/<int:folder_id>")
def zip_folder(
    folder_id: int, exclude: str | None = None, include_script: bool = False
) -> Response:
    """Create a ZIP archive from a folder using exclude filtering.

    The versioned metadata file describes the exported root as path "" and
    other items by their relative paths. Rights are null when unavailable.
    Durations are stored as integer microseconds; dates use ISO 8601.

    :param folder_id: Source folder id.
    :param exclude: Exclude regex pattern.
    :param include_script: Whether to include the local sync script in the archive.
    :return: ZIP file response as attachment.
    """
    f = get_folder_or_abort(folder_id)
    verify_manage_access(f, message=f"Missing manage access to folder {f.path}")
    memory_file = build_folder_zip(f, exclude, include_script=include_script)
    return send_file(
        memory_file,
        mimetype="application/zip",
        as_attachment=True,
        download_name=f"{f.short_name}.zip",
    )


def build_folder_zip(
    f: Folder, exclude: str | None = None, include_script: bool = False
) -> BytesIO:
    """Build a folder ZIP with item metadata and permitted content.

    The caller must check manage access to the root folder. Nested items are
    filtered by the current user's copy and view permissions.

    :param f: Source folder.
    :param exclude: Optional regular expression for excluded paths.
    :param include_script: Whether to include the local sync script in the archive.
    :return: Seekable ZIP stream positioned at the beginning.
    :raises RouteException: If the exclusion pattern or an archive path is invalid.
    """
    compiled = get_pattern(exclude)

    memory_file = BytesIO()
    with zipfile.ZipFile(memory_file, "w", zipfile.ZIP_DEFLATED) as zf:
        user = get_current_user_object()
        metadata_items = [zip_item_rights(f, "", user)]
        add_folder_to_zip(zf, f, compiled, user, metadata_items)
        host = (current_app.config.get("TIM_HOST") or "").rstrip("/")
        metadata = {
            "version": 1,
            "source": {
                "url": host,
                "folder": f.path,
                "user": user.name,
            },
            "items": metadata_items,
        }
        zf.writestr(
            ZIP_METADATA_NAME, json.dumps(metadata, ensure_ascii=False, indent=2)
        )
        if include_script:
            script_path = Path(__file__).resolve().with_name("tim_sync.py")
            zf.writestr("tim_sync.py", script_path.read_text(encoding="utf-8"))

    memory_file.seek(0)
    return memory_file


def get_doc_content_text(doc: DocInfo) -> str:
    """Return document content in the same format as manage editor fulltext.

    :param doc: Document entry to export.
    :return: Markdown content with paragraph metadata/ids.
    """
    return doc.document.export_markdown()


def zip_item_info(item: Item, path: str) -> zipfile.ZipInfo:
    """Create a ZIP entry with the item's modification time.

    :param item: Document or folder to export.
    :param path: Entry path inside the ZIP archive.
    :return: ZIP entry metadata.
    """
    block = item.block
    modified = block.modified or block.created
    if modified.tzinfo is None:
        modified = modified.replace(tzinfo=timezone.utc)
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
    info.compress_type = zipfile.ZIP_DEFLATED
    if path.endswith("/"):
        info.external_attr = (0o40775 << 16) | 0x10
    timestamp = int(modified.timestamp())
    if 0 <= timestamp <= 0xFFFFFFFF:
        info.extra = struct.pack("<HHBI", 0x5455, 5, 1, timestamp)
    return info


def zip_item_rights(item: Item, path: str, user: User) -> dict:
    """Return exported rights for an item, or null if the user cannot manage it."""
    rights = None
    if user.has_manage_access(item):
        rights = []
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
    return {
        "path": path,
        "type": "folder" if isinstance(item, Folder) else "document",
        "title": item.title,
        "rights": rights,
    }


def add_folder_to_zip(
    zf: zipfile.ZipFile,
    folder: Folder,
    exclude_re: Pattern[str],
    user: User,
    metadata_items: list[dict],
    base_path: str = "",
) -> None:
    """Add folder contents recursively to ZIP while preserving folder structure.

    :param zf: Open ZIP file handle.
    :param folder: Folder to export.
    :param exclude_re: Compiled regex for excluded item paths.
    :param user: User performing the export (for access checks).
    :param metadata_items: Metadata entries for exported items.
    :param base_path: Parent path inside ZIP for current recursion level.
    :return: None
    """
    import posixpath

    if base_path:
        zf.writestr(zip_item_info(folder, f"{base_path}/"), b"")
        metadata_items.append(zip_item_rights(folder, base_path, user))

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
        content_text = get_doc_content_text(doc)
        zf.writestr(zip_item_info(doc, zip_path), content_text.encode("utf-8"))
        metadata_items.append(zip_item_rights(doc, zip_path, user))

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
        add_folder_to_zip(zf, subfolder, exclude_re, user, metadata_items, sub_path)


@manage_page.post("/unzip/<int:folder_id>")
def unzip_folder(folder_id: int) -> Response:
    """Import a ZIP archive into a TIM folder."""
    return import_zip(folder_id)


def collect_visible_copyable_items(
    folder: Folder, exclude_re: Pattern[str], user: User
) -> list[Item]:
    items: list[Item] = []

    for d in folder.get_all_documents(include_subdirs=False):
        if exclude_re.search(d.path):
            continue
        if not user.has_copy_access(d):
            continue
        items.append(d)

    for f in folder.get_all_folders():
        if exclude_re.search(f.path):
            continue
        if not user.has_view_access(f):
            continue
        items.append(f)
        items.extend(collect_visible_copyable_items(f, exclude_re, user))

    return items


def copy_folder(
    from_folder: Folder,
    to_folder: Folder,
    user_who_copies: User,
    exclude_re: Pattern,
    options: CopyOptions,
) -> list[ValidationException]:
    errors = []
    process_queue: list[tuple[Folder, Folder]] = [(from_folder, to_folder)]
    user_who_copies_group = user_who_copies.get_personal_group()
    default_right_documents = []
    folder_opts = FolderCreationOptions(
        get_templates_rights_from_parent=False,
        apply_default_rights=options.apply_default_rights,
    )

    def do_copy_doc(doc: DocInfo, folder_to: Folder) -> bool | None:
        if exclude_re.search(doc.path):
            return False
        if not user_who_copies.has_copy_access(doc):
            # raise AccessDenied(f"Missing copy access to document {doc.path}")
            return False
        nd_path = join_location(folder_to.path, doc.short_name)
        if DocEntry.find_by_path(nd_path):
            raise AccessDenied(f"Document already exists at path {nd_path}")
        nd = DocEntry.create(
            nd_path,
            title=doc.title,
            folder_opts=folder_opts,
        )
        copy_rights(
            doc,
            nd,
            new_owner=user_who_copies,
            copy_active=options.copy_active_rights,
            copy_expired=options.copy_expired_rights,
        )
        if options.apply_default_rights:
            copy_default_rights(
                nd, BlockType.Document, owners_to_skip=[user_who_copies_group]
            )
        nd.document.modifier_group_id = user_who_copies_group.id
        try:
            for tr, new_tr in copy_document_and_enum_translations(
                doc, nd, copy_uploads=True
            ):
                copy_rights(
                    tr,
                    new_tr,
                    new_owner=user_who_copies,
                    copy_active=options.copy_active_rights,
                    copy_expired=options.copy_expired_rights,
                )
                if options.apply_default_rights:
                    copy_default_rights(
                        new_tr,
                        BlockType.Document,
                        owners_to_skip=[user_who_copies_group],
                    )
        except ValidationException as e:
            errors.append(e)
            if options.stop_on_errors:
                return None
        return True

    while process_queue:
        f_from, f_to = process_queue.pop()
        db.session.flush()
        if not user_who_copies.can_write_to_folder(f_to):
            raise AccessDenied(f"Missing edit access to folder {f_to.path}")
        if not user_who_copies.has_view_access(f_from):
            # This used to be “copy,” but is now “view,” because users can
            # manually copy a document from a view-only folder if the document
            # itself allows copying.
            raise AccessDenied(f"Missing view access to folder {f_from.path}")

        for d in f_from.get_all_documents(include_subdirs=False):
            if is_some_default_right_document(d):
                default_right_documents.append((d, f_to))
                continue

            match do_copy_doc(d, f_to):
                case False:
                    continue
                case None:
                    return errors

        for f in f_from.get_all_folders():
            if exclude_re.search(f.path):
                continue
            if not user_who_copies.has_view_access(f):
                continue
            nf_path = join_location(f_to.path, f.short_name)
            nf = Folder.find_by_path(nf_path)
            if nf:
                pass
            else:
                nf = Folder.create(
                    nf_path,
                    title=f.title,
                    creation_opts=folder_opts,
                )
                copy_rights(
                    f,
                    nf,
                    new_owner=user_who_copies,
                    copy_active=options.copy_active_rights,
                    copy_expired=options.copy_expired_rights,
                )
                if options.apply_default_rights:
                    copy_default_rights(
                        nf,
                        BlockType.Folder,
                        owners_to_skip=[user_who_copies_group],
                    )
            process_queue.append((f, nf))

    # Copy default permissions last to ensure they are not re-applied during copying, which
    # can cause DB persistence errors
    for d, f_to in default_right_documents:
        db.session.flush()
        match do_copy_doc(d, f_to):
            case False:
                continue
            case None:
                return errors

    return errors
