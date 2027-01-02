"""Give documents here the ids of another TIM, in a ZIP import (step 8g).

Before machine ids, a folder copied from one TIM to another got new ids, so
the same folder now has the same paths with other ids in each TIM, and a
transfer between them stops. Adopting the ids gives the documents here the
ids of the ZIP: everything that refers to a document (answers, read marks,
rights, notes, velps, translations, versions) moves with it, and from then on
the documents are the same in both TIMs.

The ids are changed in the running TIM in one transaction, without dropping
foreign keys: a row of a table that others refer to is copied with the new
id, the rows that refer to it are changed, and the old row is deleted.
"""

import json
import re
from dataclasses import dataclass
from pathlib import Path
from typing import Callable

from sqlalchemy import Connection, text

from timApp.timdb.machine_id_convert import (
    BLOCK_URL,
    FIELD_LINE,
    LINK_COLUMNS,
    RD_ATTRIBUTE,
    TALLY_FIELD,
    TASK_ID_IN_TEXT,
    change_pref_ids,
)
from timApp.timdb.sqa import db

TEXT_COLUMNS_WITH_TASK_ID = [
    ("answer", "task_id", "."),
    ("taskblock", "task_id", "."),
    ("pendingnotification", "task_id", "."),
]
"""Text columns that start with a document id: table, column and the
character after the id (task ids docid.name)."""

BLOCK_DESCRIPTIONS_WITH_DOC_ID = [
    (10, "."),
    (8, "/"),
]
"""Block types whose description starts with a document id, and the character
after it: task blocks (docid.name) and answer uploads (docid/task/user/...)."""

BLOCK_COLUMNS_WITHOUT_FOREIGN_KEY = [("rowownerinfo", "doc_id")]
"""Columns that contain a block id but have no foreign key."""

REFERRING_COLUMNS = text(
    """
SELECT c.conrelid::regclass::text AS table_name,
       quote_ident(a.attname) AS column_name,
       cardinality(c.conkey) AS width,
       EXISTS (
           SELECT 1 FROM pg_index i
           WHERE i.indrelid = c.conrelid AND i.indisprimary
             AND i.indnatts = 1 AND i.indkey[0] = c.conkey[1]
       ) AS is_key
FROM pg_constraint c
JOIN pg_attribute a ON a.attrelid = c.conrelid AND a.attnum = c.conkey[1]
WHERE c.contype = 'f' AND c.confrelid = to_regclass(:table)
ORDER BY 1, 2
"""
)
"""The columns whose foreign key refers to a table."""


@dataclass(frozen=True)
class Adoption:
    """A document here that gets the id of the same path in the ZIP."""

    path: str
    """Path of the document in the ZIP."""

    old: int
    """The id of the document here."""

    new: int
    """The id of the document in the ZIP, free here."""


class AdoptionError(Exception):
    """The ids cannot be adopted; nothing was changed."""


def adopt_ids(adoptions: list[Adoption], files_path: Path) -> None:
    """Give documents here the ids of the ZIP, with everything that refers to them.

    The database changes are made in the session; this commits them.
    The folders of the documents in the files are renamed before the commit,
    and back if the commit fails.

    :param adoptions: The documents and their new ids, which must be free here.
    :param files_path: The root of the TIM files (FILES_PATH).
    :raises AdoptionError: If a folder of a new id exists already in the files.
    """
    if not adoptions:
        return
    renames = planned_renames(adoptions, files_path)
    conn = db.session.connection()
    conn.execute(
        text(
            "CREATE TEMP TABLE adopt_map (old bigint PRIMARY KEY, new bigint NOT NULL)"
        )
    )
    # adopt_map is the temporary table just created.
    # noinspection SqlResolve
    conn.execute(
        text("INSERT INTO adopt_map (old, new) VALUES (:old, :new)"),
        [{"old": a.old, "new": a.new} for a in adoptions],
    )
    change_text_columns(conn)
    # The printed versions are made again; their files are named by the id.
    # noinspection SqlResolve
    conn.execute(
        text(
            "DELETE FROM printed_doc p USING adopt_map m "
            "WHERE p.doc_id = m.old OR p.template_doc_id = m.old"
        )
    )
    move_rows(conn, "block", "id", BLOCK_COLUMNS_WITHOUT_FOREIGN_KEY)
    # noinspection SqlResolve
    conn.execute(text("DROP TABLE adopt_map"))
    done: list[tuple[Path, Path]] = []
    try:
        for old, new in renames:
            old.rename(new)
            done.append((old, new))
        db.session.commit()
    except BaseException:
        db.session.rollback()
        for old, new in reversed(done):
            new.rename(old)
        raise
    db.session.expire_all()


def planned_renames(
    adoptions: list[Adoption], files_path: Path
) -> list[tuple[Path, Path]]:
    """List the folders of the documents in the files, named by the old ids.

    :param adoptions: The documents and their new ids.
    :param files_path: The root of the TIM files.
    :return: Pairs of the old and the new path of the folders that exist.
    :raises AdoptionError: If a folder of a new id exists already.
    """
    renames = []
    # The files of answers are in a folder named by the document.
    for kind in ("docs", "pars", "blocks/uploads"):
        for a in adoptions:
            old = files_path / kind / str(a.old)
            new = files_path / kind / str(a.new)
            if new.exists():
                raise AdoptionError(f"{new} exists already.")
            if old.exists():
                renames.append((old, new))
    return renames


def move_rows(
    conn: Connection,
    table: str,
    column: str,
    without_foreign_key: list[tuple[str, str]] | None = None,
) -> None:
    """Give the rows of adopt_map.old in a key column the new ids.

    Rows that others refer to are copied with the new id first, so that every
    foreign key holds after each statement; then the rows that refer to them
    are changed, and the old rows are deleted.

    :param conn: The connection of the session.
    :param table: The table, such as block.
    :param column: Its key column, to which other tables refer.
    :param without_foreign_key: More columns that refer to the key, as pairs
        of table and column; missing ones are skipped.
    :raises AdoptionError: If a foreign key of more than one column refers to
        the table, which this cannot change.
    """
    referring = conn.execute(REFERRING_COLUMNS, {"table": table}).all()
    if any(r.width != 1 for r in referring):
        raise AdoptionError(f"A foreign key of several columns refers to {table}.")
    columns = [
        r.column_name
        for r in conn.execute(
            text(
                "SELECT quote_ident(attname) AS column_name FROM pg_attribute "
                "WHERE attrelid = to_regclass(:table) AND attnum > 0 "
                "AND NOT attisdropped AND attgenerated = '' ORDER BY attnum"
            ),
            {"table": table},
        )
    ]
    values = ", ".join("m.new" if c == column else f"t.{c}" for c in columns)
    conn.execute(
        text(
            f"INSERT INTO {table} ({', '.join(columns)}) "
            f"SELECT {values} FROM {table} t JOIN adopt_map m ON t.{column} = m.old"
        )
    )
    for r in referring:
        if (
            r.is_key
            and conn.execute(REFERRING_COLUMNS, {"table": r.table_name}).first()
        ):
            move_rows(conn, r.table_name, r.column_name)
        else:
            update_column(conn, r.table_name, r.column_name)
    for other_table, other_column in without_foreign_key or []:
        if has_column(conn, other_table, other_column):
            update_column(conn, other_table, other_column)
    conn.execute(
        text(f"DELETE FROM {table} t USING adopt_map m WHERE t.{column} = m.old")
    )


def update_column(conn: Connection, table: str, column: str) -> None:
    """Change the old ids of adopt_map in a column to the new ones.

    :param conn: The connection of the session.
    :param table: The table.
    :param column: The column, quoted if needed.
    """
    conn.execute(
        text(
            f"UPDATE {table} t SET {column} = m.new FROM adopt_map m "
            f"WHERE t.{column} = m.old"
        )
    )


def has_column(conn: Connection, table: str, column: str) -> bool:
    """Tell whether a table has a column, because databases differ.

    :param conn: The connection.
    :param table: The table.
    :param column: The column.
    :return: True if the column exists.
    """
    return bool(
        conn.execute(
            text(
                "SELECT 1 FROM information_schema.columns "
                "WHERE table_schema = current_schema() "
                "AND table_name = :t AND column_name = :c"
            ),
            {"t": table, "c": column},
        ).first()
    )


def change_text_columns(conn: Connection) -> None:
    """Change the document ids at the start of task ids and upload paths.

    Done before the rows move, while the blocks still have their old ids.

    :param conn: The connection of the session.
    """

    def starts_with_id(value: str, separator: str) -> tuple[str, str]:
        """Make the SQL that changes the id at the start of a text column.

        :param value: The column.
        :param separator: The character after the id.
        :return: The SET expression and the WHERE condition.
        """
        return (
            f"m.new::text || substr(t.{value}, length(m.old::text) + 1)",
            f"split_part(t.{value}, '{separator}', 1) = m.old::text",
        )

    for table, column, separator in TEXT_COLUMNS_WITH_TASK_ID:
        if not has_column(conn, table, column):
            continue
        new, where = starts_with_id(column, separator)
        conn.execute(
            text(
                f"UPDATE {table} t SET {column} = {new} FROM adopt_map m WHERE {where}"
            )
        )
    for type_id, separator in BLOCK_DESCRIPTIONS_WITH_DOC_ID:
        new, where = starts_with_id("description", separator)
        conn.execute(
            text(
                f"UPDATE block t SET description = {new} FROM adopt_map m "
                f"WHERE t.type_id = :type AND {where}"
            ),
            {"type": type_id},
        )
    change_scheduled_functions(conn)
    change_links(conn)


def adopted_ids(conn: Connection) -> dict[int, int]:
    """Read adopt_map.

    :param conn: The connection of the session.
    :return: The new id of each old id.
    """
    # noinspection SqlResolve
    rows = conn.execute(text("SELECT old, new FROM adopt_map"))
    return {r.old: r.new for r in rows}


def change_links(conn: Connection) -> None:
    """Change the ids in the preferences of users, in the links of comments and
    messages, and in the paths of the files of the answers of the documents.

    Done after the task ids of the answers have changed.

    :param conn: The connection of the session.
    """
    ids = adopted_ids(conn)

    def link(value: str) -> str:
        """Change the ids of links and rd attributes. Task ids are left, as
        in free text a number and a word may be something else.

        :param value: The text.
        :return: The text with the new ids.
        """
        return replace_ids(value, ids, set())

    def task_id(value: str) -> str:
        """Change the document id of a task id.

        :param value: The task id.
        :return: The task id with the new document id, or the value as it was.
        """
        doc, dot, rest = value.partition(".")
        known = dot and doc.isdigit() and int(doc) in ids
        return f"{ids[int(doc)]}.{rest}" if known else value

    def prefs(value: str) -> str:
        """Change the ids in the preferences of a user.

        :param value: The preferences as JSON.
        :return: The preferences with the new ids.
        """
        return change_pref_ids(value, lambda i: ids.get(i, i), task_id)

    change_rows_with_ids(conn, "useraccount", "prefs", prefs)
    change_rows_with_ids(
        conn,
        "answer",
        "content",
        link,
        "split_part(t.task_id, '.', 1) IN (SELECT new::text FROM adopt_map)",
    )
    for table, column in LINK_COLUMNS:
        if has_column(conn, table, column):
            change_rows_with_ids(conn, table, column, link)


def change_rows_with_ids(
    conn: Connection,
    table: str,
    column: str,
    convert: Callable[[str], str],
    where: str = "true",
) -> None:
    """Rewrite the rows of a text column that have the number of an old id.

    TIM is in use, so the rows are locked when they are read. Then their
    physical address (ctid) holds until they are updated.

    :param conn: The connection of the session.
    :param table: The table.
    :param column: The text column.
    :param convert: Gives the new text from the old one.
    :param where: An extra SQL condition on the table t.
    """
    rows = conn.execute(
        text(
            f"SELECT t.ctid::text AS k, t.{column} AS v FROM {table} t "
            f"WHERE {where} AND EXISTS (SELECT 1 "
            f"FROM regexp_matches(t.{column}, '[0-9]+', 'g') AS r(m) "
            "JOIN adopt_map a ON r.m[1] = a.old::text) FOR UPDATE OF t"
        )
    ).all()
    for r in rows:
        new = convert(r.v)
        if new != r.v:
            conn.execute(
                text(f"UPDATE {table} SET {column} = :v WHERE ctid = CAST(:k AS tid)"),
                {"v": new, "k": r.k},
            )


def change_scheduled_functions(conn: Connection) -> None:
    """Change the task ids of the scheduled functions of the documents.

    Their name is the task id, and the second argument too.

    :param conn: The connection of the session.
    """
    if not has_column(conn, "celery_periodic_task", "args"):
        return
    ids = {str(old): str(new) for old, new in adopted_ids(conn).items()}

    def task_id(value: object) -> object:
        """Change the document id of one task id.

        :param value: The task id, or something else.
        :return: The task id with the new document id, or the value as it was.
        """
        if not isinstance(value, str):
            return value
        doc, dot, rest = value.partition(".")
        return ids[doc] + dot + rest if dot and doc in ids else value

    rows = conn.execute(text("SELECT id, name, args FROM celery_periodic_task")).all()
    for r in rows:
        name = task_id(r.name)
        args = r.args
        try:
            parsed = json.loads(args) if isinstance(args, str) else None
        except ValueError:
            parsed = None
        if isinstance(parsed, list) and len(parsed) > 1:
            changed = [parsed[0], task_id(parsed[1]), *parsed[2:]]
            if changed != parsed:
                args = json.dumps(changed)
        if name != r.name or args != r.args:
            conn.execute(
                text(
                    "UPDATE celery_periodic_task SET name = :name, args = :args "
                    "WHERE id = :id"
                ),
                {"name": name, "args": args, "id": r.id},
            )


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
