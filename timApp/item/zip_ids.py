"""Global ids in a ZIP import: which ids the imported items keep.

With machine ids, the ids of documents and folders are global, so an import
from another machine gives them the ids that they have there. Then id
references in the text, such as rd="..." and /view/<id>, work in both TIMs.

A document is identified by its id: one at the same path with another id,
or one whose id is elsewhere here, is a collision, and the import stops
before it changes anything. The same id at another path inside the imported
folder is a move. A document in the trash is not a collision: if the import
would create it, it is restored with its answers, rights and history, and gets
the text of the ZIP. A folder is identified by its path, as TIM finds folders
by path: an existing folder is used whatever its id, and a new one gets the
id of the ZIP if it is free. A file keeps its id too and belongs to the same
documents as in the other TIM, so that references to it by id work.

An item that gets another id than it has in the ZIP, as in a copy, has its
id references in the imported documents changed to the new id, so that the
documents of a copy refer to each other and not to the originals.

The ids of a ZIP are only claims: anyone can write any id in its metadata. An
id helps to find an item, but never gives a right to it: a document is moved
only if the user could move it in the manage page. No new item gets an id of
the range of this machine from a ZIP, as only this machine gives those: the
next items created here would need them.

An item that keeps its id is the same item, so it keeps its creation time
too. A copy is new: it is created at the import.
"""

from dataclasses import dataclass, field, replace
from datetime import datetime
from typing import Any, Callable, Iterable, Mapping

from flask import current_app
from sqlalchemy import select

from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.folder.folder import Folder
from timApp.item.block import Block, BlockType
from timApp.item.deleting import TRASH_FOLDER_PATH
from timApp.item.zip_adopt import Adoption
from timApp.timdb.machine_id import (
    MAX_GLOBAL_ID,
    NO_MACHINE_ID,
    NUMBERS_PER_MACHINE,
    id_range,
    is_official,
    is_private,
)
from timApp.timdb.sqa import db, run_sql
from timApp.upload.uploadedfile import UploadedFile
from timApp.user.user import User
from timApp.util.flask.requesthelper import RouteException
from timApp.util.utils import get_current_time

try:
    from flask_babel import gettext as _
except ImportError:  # pragma: no cover
    from gettext import gettext as _

MAX_LISTED_COLLISIONS = 10
"""At most this many collisions are listed, so that the advice after them shows."""


@dataclass
class KeptIds:
    """The ids that the imported documents and folders get."""

    documents: dict[str, int] = field(default_factory=dict)
    """Ids of the new documents, by path in the ZIP."""

    folders: dict[str, int] = field(default_factory=dict)
    """Ids of the new folders, by path in the ZIP."""

    moves: dict[str, DocEntry] = field(default_factory=dict)
    """Documents of the imported folder that move to another path, by their
    new path in the ZIP."""

    adoptions: list[Adoption] = field(default_factory=list)
    """Documents and translations here that get the id of the same path in the ZIP."""

    translations: dict[str, int] = field(default_factory=dict)
    """Ids of the new translations, by path in the ZIP."""

    trashed: dict[str, DocEntry] = field(default_factory=dict)
    """Documents in the trash, by path in the ZIP. They are restored only if the
    import creates them: one that the ZIP side has not changed stays deleted."""


def machine_of(source: dict[str, Any]) -> int:
    """Give the machine whose ids the metadata of a ZIP has.

    :param source: The source of the ZIP metadata, as read_zip gives it.
    :return: The machine id, or NO_MACHINE_ID.
    """
    machine = source.get("machine_id")
    return machine if type(machine) is int and machine >= 0 else NO_MACHINE_ID


def this_machine() -> int:
    """Give the machine id of this TIM.

    :return: The machine id, or NO_MACHINE_ID.
    """
    return machine_of({"machine_id": current_app.config.get("TIM_MACHINE_ID")})


def check_ids_have_machine(
    source: dict[str, Any], items: Iterable[Mapping[str, Any]]
) -> None:
    """Refuse a ZIP whose ids may mean other items here.

    Without the machine id of the TIM that gave them, the ids of the metadata
    may be ids of other items here. Metadata without ids, as in a new folder of
    tim_sync, is fine.

    :param source: The source of the ZIP metadata, as read_zip gives it.
    :param items: The items of the metadata.
    :raises RouteException: If the ZIP is refused.
    """
    if machine_of(source) == NO_MACHINE_ID and any(
        "doc_id" in item or "folder_id" in item for item in items
    ):
        raise RouteException(
            _(
                "The ZIP is from a TIM without a machine id, so its ids may mean "
                "other documents here. Make the ZIP again in a TIM that has a machine "
                "id. In a folder of tim_sync, run first: python tim_sync.py --pull"
            )
        )


def keeps_ids(source: dict[str, Any], as_copy: bool = False) -> bool:
    """Tell whether an import keeps the ids of the ZIP.

    The ids are kept when both TIMs have a machine id and they differ. A ZIP
    of this machine, such as a copy of a folder, gets new ids, as before, and
    so does an import as a copy.

    :param source: The source of the ZIP metadata, as read_zip gives it.
    :param as_copy: The user asked for a copy with new ids.
    :return: True if the ids are kept.
    """
    own, other = this_machine(), machine_of(source)
    return not as_copy and NO_MACHINE_ID not in (own, other) and own != other


def check_private_ids(
    source: dict[str, Any], items: Iterable[Mapping[str, Any]], as_copy: bool
) -> None:
    """Refuse to keep the ids of a machine whose machine id anyone may use.

    Many machines may have the same one, so another item may get the same id.
    Private machines take the ids of each other at their own risk. The ids are
    checked too, because the ZIP itself tells which machine it is from.

    :param source: The source of the ZIP metadata, as read_zip gives it.
    :param items: The items of the metadata.
    :param as_copy: The user asked for a copy with new ids.
    :raises RouteException: If the ZIP is refused.
    """
    if not keeps_ids(source, as_copy) or is_private(this_machine()):
        return
    ids = [valid_id(i.get(key)) for i in items for key in ("doc_id", "folder_id")]
    ids += [valid_id(file.get("id")) for file in source.get("attachments", [])]
    if is_private(machine_of(source)) or any(
        is_private(item_id // NUMBERS_PER_MACHINE) for item_id in ids if item_id
    ):
        raise RouteException(
            _(
                "The ZIP has ids of a TIM whose machine id is 90000 or more. Anyone may "
                "use those machine ids, so the ids cannot be kept here. Import the ZIP "
                "with the option Import as a copy, or ask for a machine id of its own "
                "for that TIM."
            )
        )


def given_id(meta: dict[str, Any] | None, key: str) -> int | None:
    """Return an id that some machine can give from ZIP metadata.

    :param meta: The metadata of an item, or None.
    :param key: The key of the id, such as doc_id.
    :return: The id, or None if the metadata has none.
    """
    return valid_id((meta or {}).get(key))


def valid_id(value: Any) -> int | None:
    """Return a value of a ZIP or request if some machine can give it as an id.

    :param value: The value.
    :return: The id, or None.
    """
    return value if type(value) is int and 0 < value <= MAX_GLOBAL_ID else None


def is_own_id(item_id: int) -> bool:
    """Tell whether an id is in the range of this machine.

    :param item_id: A positive id.
    :return: True if only this machine gives the id.
    """
    own = this_machine()
    if own == NO_MACHINE_ID:
        return False
    ids = id_range(own)
    return ids.first <= item_id <= ids.last


def is_free_for_new(item_id: int) -> bool:
    """Tell whether a new item may get an id of a ZIP.

    :param item_id: The id in the ZIP.
    :return: True if nothing has the id here and this machine will not give it.
    """
    return not is_own_id(item_id) and db.session.get(Block, item_id) is None


def visible_path(doc_id: int, user: User) -> str | None:
    """Give the path of a document if the user may know it.

    :param doc_id: The id of the document.
    :param user: The importing user.
    :return: The path, or None if there is no document or the user cannot view it.
    """
    doc = DocEntry.find_by_id(doc_id)
    return doc.path if doc is not None and user.has_view_access(doc) else None


def find_in_trash(doc_id: int) -> DocEntry | None:
    """Find a document that was moved to the trash.

    :param doc_id: The id of the document.
    :return: The document, or None if it is not in the trash or has a path
        elsewhere too.
    """
    entries = DocEntry.find_all_by_id(doc_id)
    trash = TRASH_FOLDER_PATH + "/"
    if not entries or not all(e.name.startswith(trash) for e in entries):
        return None
    return entries[0]


def plan_restores(
    doc_paths: list[str],
    metadata: dict[str, dict[str, Any]],
    find_document: Callable[[str], DocInfo | None],
    item_path: Callable[[str], str],
) -> KeptIds:
    """Find the documents of a ZIP that comes back to its folder in the trash.

    :param doc_paths: Paths of the documents in the ZIP, without translations.
    :param metadata: The metadata of the ZIP by path.
    :param find_document: Finds a document by its TIM path.
    :param item_path: Gives the TIM path of a ZIP path.
    :return: A plan with only the documents in the trash.
    """
    kept = KeptIds()
    seen: set[int] = set()
    for path in doc_paths:
        doc_id = given_id(metadata.get(path), "doc_id")
        if doc_id is None or doc_id in seen:
            continue
        seen.add(doc_id)
        if find_document(item_path(path)) is None:
            trashed = find_in_trash(doc_id)
            if trashed is not None:
                kept.trashed[path] = trashed
    return kept


def may_move(doc: DocInfo, target: str, user: User) -> bool:
    """Tell whether the user may move a document, as in the manage page.

    :param doc: The document.
    :param target: The new TIM path of the document.
    :param user: The importing user.
    :return: True if the user can manage the document and write to the folder
        that gets it, or to the nearest one above it that exists.
    """
    folder = Folder.find_first_existing(target)
    return (
        user.has_manage_access(doc) is not None
        and folder is not None
        and bool(user.can_write_to_folder(folder))
    )


def given_time(meta: dict[str, Any] | None, key: str = "created") -> datetime | None:
    """Return a time with a time zone from ZIP metadata.

    :param meta: The metadata of an item, or None.
    :param key: The key of the time.
    :return: The time, but not later than now, or None if the metadata has no
        valid time.
    """
    value = (meta or {}).get(key)
    if not isinstance(value, str):
        return None
    try:
        parsed = datetime.fromisoformat(value)
    except ValueError:
        return None
    return min(parsed, get_current_time()) if parsed.tzinfo is not None else None


def listed(items: list[str], separator: str) -> str:
    """Join the first items of a list and tell how many were left out.

    :param items: The items.
    :param separator: Text between the items.
    :return: At most MAX_LISTED_COLLISIONS items and "…and N more".
    """
    shown = items[:MAX_LISTED_COLLISIONS]
    text = separator.join(shown)
    rest = len(items) - len(shown)
    if rest:
        text += separator + _("…and %(count)s more.") % {"count": rest}
    return text


def collision_message(
    separate: list[str],
    others: list[str],
    offers_copy: bool,
    not_adopted: list[str] | None = None,
) -> str:
    """Tell in plain words why a ZIP import stopped and what to do.

    :param separate: Paths that have another document here: documents made
        separately in each TIM.
    :param others: Descriptions of the other collisions: an id of the ZIP that
        is here at another place or is not a document.
    :param offers_copy: Whether the import has the option Import as a copy.
    :param not_adopted: Descriptions of the documents that cannot get the ids
        of the ZIP, although the import was asked to adopt them.
    :return: The message, in paragraphs separated by empty lines.
    """
    parts = [_("Nothing was imported.")]
    if separate:
        if is_official(current_app.config.get("TIM_MACHINE_ID", -1)):
            advice = _(
                "If each pair is meant to be one document, pull the folder from this "
                "machine on the other machine with the option Match the same paths by "
                "id, or push it from here with the same option. The documents there "
                "keep their answers and get the ids of this machine, and transfers "
                "work both ways after that."
            )
        else:
            advice = _(
                "If each pair is meant to be one document, pull the folder from the "
                "other machine or push it from there with the option Match the same "
                "paths by id, or import its ZIP with the option Use the ids of the "
                "ZIP. The documents here keep their answers and get the ids of the "
                "other machine."
            )
        parts.append(
            _(
                "%(count)s documents are on both machines at the same path, but "
                "they are not the same documents: each machine made its own, for "
                "example when the folder was imported as a copy."
            )
            % {"count": len(separate)}
            + "\n"
            + _("Documents: %(paths)s") % {"paths": listed(separate, ", ")}
        )
        parts.append(
            _(
                "If they are different documents, transfer to another folder, or "
                "rename the documents on one of the machines."
            )
        )
        parts.append(advice)
    if not_adopted:
        parts.append(
            _("%(count)s documents here cannot get the ids of the other machine:")
            % {"count": len(not_adopted)}
            + "\n"
            + listed(not_adopted, "\n")
        )
    if others:
        parts.append(
            _(
                "%(count)s documents of the ZIP are already in this TIM at another place:"
            )
            % {"count": len(others)}
            + "\n"
            + listed(others, "\n")
            + "\n"
            + (
                _("To import the ZIP as a copy with new ids, choose Import as a copy.")
                if offers_copy
                else _(
                    "To make a copy with new ids, download the ZIP and import it in "
                    "the folder with the option Import as a copy."
                )
            )
        )
    return "\n\n".join(parts)


def plan_kept_ids(
    root_path: str,
    doc_paths: list[str],
    dir_paths: list[str],
    metadata: dict[str, dict[str, Any]],
    find_document: Callable[[str], DocInfo | None],
    item_path: Callable[[str], str],
    user: User,
    offers_copy: bool = False,
    may_adopt: Callable[[DocInfo], bool] | None = None,
    translations: list[tuple[str, str]] | None = None,
    is_translation: Callable[[DocInfo, str], bool] | None = None,
) -> KeptIds:
    """Decide the ids of the imported documents and folders before importing.

    :param root_path: TIM path of the imported folder.
    :param doc_paths: Paths of the documents in the ZIP, without translations.
    :param dir_paths: Paths of the folders in the ZIP.
    :param metadata: The metadata of the ZIP by path.
    :param find_document: Finds a document by its TIM path.
    :param item_path: Gives the TIM path of a ZIP path.
    :param user: The importing user. A document is moved only if the user may
        move it, and the path of another document is told only if the user may
        view it.
    :param offers_copy: Whether the import was asked in a way that has the
        option Import as a copy (the ZIP upload form). Otherwise the advice
        tells how to get there.
    :param may_adopt: If given, a document here at the path of a ZIP document
        with another id gets the id of the ZIP, if the id is free here and this
        tells that the user may change the document (see zip_adopt).
    :param translations: Paths of the translations in the ZIP with their
        languages. A new one keeps the id of the ZIP if it is free here; one
        here with another id gets the id of the ZIP only with may_adopt, and
        otherwise is found by its path, as before machine ids.
    :param is_translation: Tells whether a document found by the path of a
        translation is that translation; without it, the path finds the
        original.
    :return: The ids, moves and adoptions.
    :raises RouteException: If documents collide; nothing is changed then.
    """
    kept = KeptIds()
    collisions: list[str] = []
    separate: list[str] = []
    """Paths that have another document here: documents made separately."""
    not_adopted: list[str] = []
    zip_path_of: dict[int, str] = {}
    in_zip = set(doc_paths)
    for path in doc_paths:
        doc_id = given_id(metadata.get(path), "doc_id")
        if doc_id is None:
            continue
        other = zip_path_of.setdefault(doc_id, path)
        if other != path:
            collisions.append(
                _("%(path)s and %(other)s are the same document in the ZIP.")
                % {"path": path, "other": other}
            )
            continue
        target = item_path(path)
        here = find_document(target)
        if here is not None:
            if here.id == doc_id:
                continue
            if may_adopt is None:
                separate.append(path)
            elif db.session.get(Block, doc_id) is not None:
                not_adopted.append(
                    _("%(path)s: its id in the ZIP is used here by %(other)s.")
                    % {
                        "path": path,
                        "other": visible_path(doc_id, user) or doc_id,
                    }
                )
            elif is_own_id(doc_id):
                not_adopted.append(
                    _(
                        "%(path)s: its id %(id)s in the ZIP belongs to this machine, "
                        "but no document has it here."
                    )
                    % {"path": path, "id": doc_id}
                )
            elif not may_adopt(here):
                not_adopted.append(
                    _("%(path)s: you do not have the right to manage it here.")
                    % {"path": path}
                )
            else:
                kept.adoptions.append(Adoption(path, here.id, doc_id))
            continue
        block = db.session.get(Block, doc_id)
        if block is None:
            # An id of this machine is not taken: the document gets a new one.
            if not is_own_id(doc_id):
                kept.documents[path] = doc_id
            continue
        if block.type_id != BlockType.Document.value:
            collisions.append(
                _("%(path)s: its id %(id)s is something else than a document here.")
                % {"path": path, "id": doc_id}
            )
            continue
        inside = (
            run_sql(
                select(DocEntry)
                .filter(
                    DocEntry.id == doc_id,
                    DocEntry.name.startswith(root_path + "/", autoescape=True),
                )
                .limit(1)
            )
            .scalars()
            .first()
        )
        trashed = find_in_trash(doc_id) if inside is None else None
        if trashed is not None:
            kept.trashed[path] = trashed
            continue
        old_path = inside.name[len(root_path) + 1 :] if inside is not None else None
        if inside is None or old_path in in_zip:
            collisions.append(
                _("%(path)s is here at %(other)s.")
                % {"path": path, "other": visible_path(doc_id, user) or doc_id}
            )
            continue
        if not may_move(inside, target, user):
            collisions.append(
                _(
                    "%(path)s is here at %(other)s, and you do not have the right "
                    "to move it."
                )
                % {"path": path, "other": visible_path(doc_id, user) or doc_id}
            )
            continue
        kept.moves[path] = inside
    for path, lang in translations or []:
        doc_id = given_id(metadata.get(path), "doc_id")
        if doc_id is None or zip_path_of.setdefault(doc_id, path) != path:
            continue
        here = find_document(item_path(path))
        if here is not None and (
            is_translation is None or not is_translation(here, lang)
        ):
            here = None
        free = is_free_for_new(doc_id)
        if here is None:
            if free:
                kept.translations[path] = doc_id
        elif here.id != doc_id and may_adopt is not None and free and may_adopt(here):
            kept.adoptions.append(Adoption(path, here.id, doc_id))
    if collisions or separate or not_adopted:
        raise RouteException(
            collision_message(separate, collisions, offers_copy, not_adopted)
        )
    for path in dir_paths:
        folder_id = given_id(metadata.get(path), "folder_id")
        if (
            folder_id is not None
            and Folder.find_by_path(item_path(path)) is None
            and is_free_for_new(folder_id)
        ):
            kept.folders[path] = folder_id
    return kept


def apply_moves(kept: KeptIds, item_path: Callable[[str], str]) -> list[str]:
    """Move the documents that have another path in the ZIP.

    :param kept: The plan of plan_kept_ids.
    :param item_path: Gives the TIM path of a ZIP path.
    :return: The new paths in the ZIP of the moved documents.
    """
    for path, entry in kept.moves.items():
        entry.name = item_path(path)
    db.session.flush()
    return sorted(kept.moves)


@dataclass(frozen=True)
class KeptFile:
    """A file of the ZIP whose id and documents the metadata tells."""

    id: int
    """The id of the file in the TIM that made the ZIP, and here if it is kept."""

    documents: tuple[str, ...]
    """Paths in the ZIP of the documents that the file belongs to."""

    created: datetime | None = None
    """When the file was created in the other TIM."""

    is_copy: bool = False
    """The file is saved here with a new id."""

    also: tuple[str, ...] = ()
    """Documents whose own file has the same content and the same path in the ZIP.
    They get this file only if they do not have one."""


def files_here(
    files: dict[str, KeptFile], sha1s: Mapping[str, str]
) -> dict[str, KeptFile]:
    """Keep the files that are unchanged files here, by their ids.

    A ZIP of this machine, as a sync back from tim_sync, lists the ids of its
    files; with such an id and the same content here, the file is that
    upload, whatever its name. A changed file is left to be attached by its
    name, as a new version; but one named <id>_<name> by the export is not,
    as nothing refers to that name: it is kept here to be reported.

    :param files: The files of the ZIP by path, as kept_files reads them.
    :param sha1s: The SHA-1 of the content of each file of the ZIP by path.
    :return: Those whose id is an image or a file here with the same content, or
        with a name that the export changed.
    """
    file_types = (BlockType.Image.value, BlockType.File.value)
    kept: dict[str, KeptFile] = {}
    for path, file in files.items():
        if file.is_copy:
            kept[path] = file
            continue
        block = db.session.get(Block, file.id)
        if block is None or block.type_id not in file_types:
            continue
        upload = UploadedFile.find_by_id(file.id)
        if upload is not None and path in sha1s:
            renamed = path.rsplit("/", 1)[-1] == f"{file.id}_{upload.filename}"
            if renamed or upload.sha1_digest == sha1s[path]:
                kept[path] = file
    return kept


def renamed_copies(files: dict[str, KeptFile]) -> dict[str, KeptFile]:
    """Give the files that a copy must save by the metadata and not by name.

    An export names a file <id>_<name> if another file has its name in the
    folder. Nothing refers to that name, so the metadata tells its documents.

    :param files: The files of the ZIP by path, as kept_files reads them.
    :return: The files with such a name, to be saved with new ids.
    """
    return {
        path: replace(file, created=None, is_copy=True)
        for path, file in files.items()
        if path.rsplit("/", 1)[-1].startswith(f"{file.id}_")
    }


def comes_back(source: dict[str, Any], root_path: str) -> bool:
    """Tell whether a ZIP comes back to the folder of this machine it is of.

    So does a sync back from tim_sync. A ZIP of this machine imported to
    another folder is a copy, whose items get new ids.

    :param source: The source of the ZIP metadata.
    :param root_path: TIM path of the folder imported to.
    :return: True if the ZIP was exported from this folder of this machine.
    """
    folder = source.get("folder")
    return (
        machine_of(source) == this_machine() != NO_MACHINE_ID
        and isinstance(folder, str)
        and folder.strip("/") == root_path.strip("/")
    )


def kept_files(listed: list[dict[str, Any]]) -> dict[str, KeptFile]:
    """Read the files of the ZIP metadata that keep their ids.

    :param listed: The attachments of the ZIP metadata, each with a path.
    :return: The files that belong to documents, by path in the ZIP. A file
        with an id of this machine that nothing has here is left out, so it is
        attached by its name and gets a new id; one named <id>_<name> is a
        copy, to get its own name back. If files of the same content
        have one path, as tim_sync may have them, the first gives the id.
    """
    files: dict[str, KeptFile] = {}
    for item in listed:
        file_id = given_id(item, "id")
        documents = item.get("documents")
        if file_id is None or not isinstance(documents, list):
            continue
        name = item["path"].rsplit("/", 1)[-1]
        is_gone = is_own_id(file_id) and db.session.get(Block, file_id) is None
        if is_gone and not name.startswith(f"{file_id}_"):
            continue
        paths = tuple(d for d in documents if isinstance(d, str))
        if not paths:
            continue
        first = files.get(item["path"])
        if first is None:
            files[item["path"]] = KeptFile(
                file_id, paths, None if is_gone else given_time(item), is_gone
            )
        else:
            files[item["path"]] = replace(first, also=first.also + paths)
    return files


def changed_ids(given: Mapping[str, int], found: Mapping[str, int]) -> dict[int, int]:
    """Pair the ids of the ZIP with the ids that the items got here.

    :param given: The id in the ZIP metadata of each path that has one.
    :param found: The id here of each path that is here.
    :return: The new id of each id of the ZIP that is not kept; the first
        path of an id wins.
    """
    changed: dict[int, int] = {}
    for path, old in given.items():
        if path not in found or old in changed:
            continue
        new = found[path]
        if new != old:
            changed[old] = new
    return changed
