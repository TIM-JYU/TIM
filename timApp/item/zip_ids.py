"""Global ids in a ZIP import: which ids the imported items keep.

With machine ids, the ids of documents and folders are global, so an import
from another machine gives them the ids that they have there. Then id
references in the text, such as rd="..." and /view/<id>, work in both TIMs.

A document is identified by its id: one at the same path with another id,
or one whose id is elsewhere here, is a collision, and the import stops
before it changes anything. The same id at another path inside the imported
folder is a move. A folder is identified by its path, as TIM finds folders
by path: an existing folder is used whatever its id, and a new one gets the
id of the ZIP if it is free. A file keeps its id too and belongs to the same
documents as in the other TIM, so that references to it by id work.

An item that gets another id than it has in the ZIP, as in a copy, has its
id references in the imported documents changed to the new id, so that the
documents of a copy refer to each other and not to the originals.

An item that keeps its id is the same item, so it keeps its creation time
too. A copy is new: it is created at the import.
"""

import re
from dataclasses import dataclass, field
from datetime import datetime
from typing import Any, Callable, Mapping

from flask import current_app
from sqlalchemy import select

from timApp.document.docentry import DocEntry
from timApp.document.docinfo import DocInfo
from timApp.folder.folder import Folder
from timApp.item.block import Block, BlockType
from timApp.item.zip_adopt import Adoption
from timApp.timdb.machine_id import is_official
from timApp.timdb.machine_id_convert import (
    BLOCK_URL,
    FIELD_LINE,
    RD_ATTRIBUTE,
    TALLY_FIELD,
    TASK_ID_IN_TEXT,
)
from timApp.timdb.sqa import db, run_sql
from timApp.upload.uploadedfile import UploadedFile
from timApp.util.flask.requesthelper import RouteException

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


def keeps_ids(source: dict[str, Any], as_copy: bool = False) -> bool:
    """Tell whether an import keeps the ids of the ZIP.

    The ids are kept when both TIMs have a machine id and they differ. A ZIP
    of this machine, such as a copy of a folder, gets new ids, as before, and
    so does an import as a copy.

    :param source: The source of the ZIP metadata, as read_zip gives it.
    :param as_copy: The user asked for a copy with new ids.
    :return: True if the ids are kept.
    """
    if as_copy:
        return False
    own = current_app.config.get("TIM_MACHINE_ID", -1)
    other = source.get("machine_id")
    return (
        isinstance(own, int)
        and own >= 0
        and type(other) is int
        and other >= 0
        and other != own
    )


def given_id(meta: dict[str, Any] | None, key: str) -> int | None:
    """Return a positive id from ZIP metadata.

    :param meta: The metadata of an item, or None.
    :param key: The key of the id, such as doc_id.
    :return: The id, or None if the metadata has none.
    """
    value = (meta or {}).get(key)
    return value if type(value) is int and value > 0 else None


def given_time(meta: dict[str, Any] | None, key: str = "created") -> datetime | None:
    """Return a time with a time zone from ZIP metadata.

    :param meta: The metadata of an item, or None.
    :param key: The key of the time.
    :return: The time, or None if the metadata has no valid time.
    """
    value = (meta or {}).get(key)
    if not isinstance(value, str):
        return None
    try:
        parsed = datetime.fromisoformat(value)
    except ValueError:
        return None
    return parsed if parsed.tzinfo is not None else None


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
                "On the other machine, pull the folder from this machine with the "
                "option Match the same paths by id, or push it from here with the same "
                "option: the documents there keep their answers and get the ids of this "
                "machine, and transfers work both ways after that. Or rename or delete "
                "the folder on one of the machines."
            )
        else:
            advice = _(
                "To give the documents here the ids of the other machine, so that they "
                "keep their answers, transfer the folder again: pull it from the other "
                "machine or push it from there with the option Match the same paths by "
                "id, or import its ZIP with the option Use the ids of the ZIP. Or "
                "rename or delete the folder on one of the machines."
            )
        parts.append(
            _(
                "%(count)s documents are on both machines at the same path, but "
                "they are not the same documents: each machine made its own, for "
                "example when the folder was copied before the machines had "
                "machine ids."
            )
            % {"count": len(separate)}
            + " "
            + advice
            + "\n"
            + _("Documents: %(paths)s") % {"paths": listed(separate, ", ")}
        )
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
                user_of_id = DocEntry.find_by_id(doc_id)
                not_adopted.append(
                    _("%(path)s: its id in the ZIP is used here by %(other)s.")
                    % {
                        "path": path,
                        "other": user_of_id.path if user_of_id else doc_id,
                    }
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
        old_path = inside.name[len(root_path) + 1 :] if inside is not None else None
        if inside is None or old_path in in_zip:
            elsewhere = DocEntry.find_by_id(doc_id)
            collisions.append(
                _("%(path)s is here at %(other)s.")
                % {"path": path, "other": elsewhere.path if elsewhere else doc_id}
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
        free = db.session.get(Block, doc_id) is None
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
            and db.session.get(Block, folder_id) is None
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
    """A file of the ZIP that keeps its id."""

    id: int
    """The id of the file in the other TIM, and here."""

    documents: tuple[str, ...]
    """Paths in the ZIP of the documents that the file belongs to."""

    created: datetime | None = None
    """When the file was created in the other TIM."""


def files_here(
    files: dict[str, KeptFile], sha1s: Mapping[str, str]
) -> dict[str, KeptFile]:
    """Keep the files that are unchanged files here, by their ids.

    A ZIP of this machine, as a sync back from tim_sync, lists the ids of its
    files; with such an id and the same content here, the file is that
    upload, whatever its name. A changed file is left to be attached by its
    name, as a new version.

    :param files: The files of the ZIP by path, as kept_files reads them.
    :param sha1s: The SHA-1 of the content of each file of the ZIP by path.
    :return: Those whose id is an image or a file here with the same content.
    """
    file_types = (BlockType.Image.value, BlockType.File.value)
    kept: dict[str, KeptFile] = {}
    for path, file in files.items():
        block = db.session.get(Block, file.id)
        if block is None or block.type_id not in file_types:
            continue
        upload = UploadedFile.find_by_id(file.id)
        if upload is not None and upload.sha1_digest == sha1s.get(path):
            kept[path] = file
    return kept


def comes_back(source: dict[str, Any], root_path: str) -> bool:
    """Tell whether a ZIP comes back to the folder of this machine it is of.

    So does a sync back from tim_sync. A ZIP of this machine imported to
    another folder is a copy, whose items get new ids.

    :param source: The source of the ZIP metadata.
    :param root_path: TIM path of the folder imported to.
    :return: True if the ZIP was exported from this folder of this machine.
    """
    own = current_app.config.get("TIM_MACHINE_ID", -1)
    other = source.get("machine_id")
    folder = source.get("folder")
    return (
        isinstance(own, int)
        and own >= 0
        and type(other) is int
        and other == own
        and isinstance(folder, str)
        and folder.strip("/") == root_path.strip("/")
    )


def kept_files(value: Any) -> dict[str, KeptFile]:
    """Read the files of the ZIP metadata that keep their ids.

    :param value: The attachments of the ZIP metadata.
    :return: The files that belong to documents, by path in the ZIP.
    """
    if not isinstance(value, list):
        return {}
    files: dict[str, KeptFile] = {}
    for item in value:
        if not isinstance(item, dict) or not isinstance(item.get("path"), str):
            continue
        file_id = given_id(item, "id")
        documents = item.get("documents")
        if file_id is None or not isinstance(documents, list):
            continue
        paths = tuple(d for d in documents if isinstance(d, str))
        if paths:
            files[item["path"]] = KeptFile(file_id, paths, given_time(item))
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


def replace_ids(text: str, ids: dict[int, int], documents: set[int]) -> str:
    """Change id references in a document text to new ids.

    Links such as /view/<id> and /images/<id>/a.png and rd attributes get
    the new id of any item. Task ids <id>.name, as in plugin fields, get the
    new id of a document.

    :param text: The text, as export_markdown gives it.
    :param ids: The new id of each old id.
    :param documents: The old ids that are documents.
    :return: The text with the new ids.
    """
    if not ids:
        return text

    def by(known: set[int] | None) -> Callable[[re.Match[str]], str]:
        """Make a replacement of the id in the second group of a match.

        :param known: The old ids that may be changed; None for all of ids.
        :return: The replacement function.
        """

        def replace(m: re.Match[str]) -> str:
            """Replace one match.

            :param m: The match: the route, attribute or task start, and the id.
            :return: The match with the new id.
            """
            old = int(m.group(2))
            if old not in ids or (known is not None and old not in known):
                return m.group(0)
            return m.group(0)[: m.start(2) - m.start(0)] + str(ids[old])

        return replace

    def task(m: re.Match[str]) -> str:
        """Replace the document id of one task id.

        :param m: The match: the document id and the task name.
        :return: The task id with the new document id.
        """
        old = int(m.group(1))
        if old not in documents or old not in ids:
            return m.group(0)
        return f"{ids[old]}.{m.group(2)}"

    new = BLOCK_URL.sub(by(None), text)
    new = RD_ATTRIBUTE.sub(by(None), new)
    new = FIELD_LINE.sub(by(documents), new)
    new = TALLY_FIELD.sub(by(documents), new)
    return TASK_ID_IN_TEXT.sub(task, new)
