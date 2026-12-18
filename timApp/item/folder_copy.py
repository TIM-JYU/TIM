"""Copy folders and their contents."""

from dataclasses import dataclass
from re import Pattern

from timApp.auth.accesshelper import (
    AccessDenied,
    get_folder_or_abort,
    verify_view_access,
)
from timApp.auth.sessioninfo import (
    get_current_user_group_object,
    get_current_user_object,
)
from timApp.document.create_item import copy_document_and_enum_translations
from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.document.exceptions import ValidationException
from timApp.folder.createopts import FolderCreationOptions
from timApp.folder.folder import Folder, path_includes
from timApp.item.block import BlockType, copy_default_rights
from timApp.item.copy_rights import copy_rights
from timApp.item.item import Item
from timApp.item.validation import validate_item_and_create_intermediate_folders
from timApp.item.zip_export import get_pattern
from timApp.timdb.sqa import db
from timApp.user.user import User
from timApp.user.userutils import is_some_default_right_document
from timApp.util.utils import join_location


def get_copy_folder_params(
    folder_id: int, dest: str, exclude: str | None
) -> tuple[Folder, str, Pattern[str]]:
    """Validate folder copy parameters and compile the exclusion pattern.

    :param folder_id: Source folder identifier.
    :param dest: Destination folder path.
    :param exclude: Optional regular expression for excluded paths.
    :return: Tuple of source folder, destination path, and compiled regex.
    :raises AccessDenied: If view access is missing or destination is inside source.
    :raises RouteException: If the folder is missing or exclusion pattern is invalid.
    """
    f = get_folder_or_abort(folder_id)
    verify_view_access(f, message=f"Missing view access to folder {f.path}")
    compiled = get_pattern(exclude)
    if path_includes(dest, f.path):
        raise AccessDenied("Cannot copy folder inside of itself.")
    return f, dest, compiled


@dataclass
class CopyOptions:
    """Options controlling folder copying behavior and rights transfer."""

    copy_active_rights: bool = True
    copy_expired_rights: bool = False
    stop_on_errors: bool = True
    apply_default_rights: bool = False


def do_copy_folder(
    folder_id: int,
    destination: str,
    exclude: str | None,
    copy_options: CopyOptions = CopyOptions(),
) -> tuple[Folder, list[ValidationException]]:
    """Copy a folder tree to a target path and commit or roll back changes.

    :param folder_id: Source folder identifier.
    :param destination: Destination folder path.
    :param exclude: Optional regular expression for excluded paths.
    :param copy_options: Options controlling rights and error handling.
    :return: Tuple of target folder and collected copy errors.
    """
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

    for d, f_to in default_right_documents:
        db.session.flush()
        match do_copy_doc(d, f_to):
            case False:
                continue
            case None:
                return errors

    return errors
