"""Converts a TIM that was created on its own to its own machine range.

Before machine ids, every TIM gave ids from 1 on, so the ids of a developer's
machine are in the range of machine 0 (production) and collide with it.
The conversion adds ``machine * 10^11`` to every global id (and subtracts it from
the negative ids of temporary users), and fixes the references:

* the id columns of the database and the columns that refer to them,
* ids in text columns: task ids ``docid.task``, upload paths, preferences,
  scheduled functions and links in comments,
* ids in the files: the folders ``docs/<id>``, ``pars/<id>`` and ``blocks/*/<id>``,
  the changelogs (group ids) and the paragraphs (``rd`` attributes and links).

Caches that contain ids are emptied. Text that only looks like a task id
(``123.name``, where 123 is a document) is not changed but listed,
because it may as well be ordinary text; check those by hand.

Run it only while TIM is stopped, after a backup of the database and the files.
Never on production: machine 0 is not converted.
"""

import json
import os
import re
import shutil
from collections import defaultdict
from dataclasses import dataclass, field
from functools import partial
from pathlib import Path
from typing import Any, Callable, Protocol

from sqlalchemy import Connection, text

from timApp.timdb.machine_id import (
    GLOBAL_ID_TABLES,
    NUMBERS_PER_MACHINE,
    apply_sequence_changes,
    check_machine_id,
    id_range,
    plan_machine_sequences,
    sequence_states,
)

LOW_MAX = NUMBERS_PER_MACHINE - 1
"""The largest id of machine 0."""

COLUMNS_WITHOUT_FOREIGN_KEY = [
    ("internalmessage", "replies_to"),
    ("rowownerinfo", "doc_id"),
    ("readparagraph", "usergroup_id"),
    ("readparagraphs", "usergroup_id"),
]
"""Columns that contain a global id but have no foreign key. Same as in the bigint migration."""

FIND_COLUMNS = text(
    """
WITH RECURSIVE fk AS (
    SELECT c.conrelid, a.k AS attnum, c.confrelid, a.fk AS confattnum
    FROM pg_constraint c, unnest(c.conkey, c.confkey) AS a(k, fk)
    WHERE c.contype = 'f'
), col(rel, attnum) AS (
    SELECT i.indrelid, i.indkey[0]
    FROM pg_index i
    WHERE i.indisprimary
      AND i.indrelid = ANY (CAST(CAST(:tables AS text[]) AS regclass[]))
    UNION
    SELECT fk.conrelid, fk.attnum
    FROM col JOIN fk ON fk.confrelid = col.rel AND fk.confattnum = col.attnum
), wanted AS (
    SELECT rel, attnum FROM col
    UNION
    SELECT a.attrelid, a.attnum
    FROM unnest(CAST(:extra_tables AS text[]), CAST(:extra_columns AS text[])) AS e(t, c)
    JOIN pg_attribute a ON a.attrelid = to_regclass(e.t) AND a.attname = e.c
)
SELECT w.rel::oid AS rel, w.rel::regclass::text AS table_name, w.attnum AS attnum,
       quote_ident(a.attname) AS column_name
FROM wanted w
JOIN pg_attribute a ON a.attrelid = w.rel AND a.attnum = w.attnum
ORDER BY 2, 4
"""
)
"""The primary keys of the global tables and every column that refers to them,
directly or through another table (such as docentry.id -> block.id)."""

FIND_FOREIGN_KEYS = text(
    """
SELECT c.conrelid::oid AS rel, c.conkey AS conkey,
       c.confrelid::oid AS ref_rel, c.confkey AS confkey,
       c.conrelid::regclass::text AS table_name, quote_ident(c.conname) AS name,
       pg_get_constraintdef(c.oid) AS definition
FROM pg_constraint c
WHERE c.contype = 'f'
ORDER BY 5, 6
"""
)

BLOCK_ROUTES = (
    "view|teacher|velp|answers|review|slide|show_slide|manage|print|download|"
    "images|files|uploads|getBlock|edit|translations"
)
"""Routes whose next path part may be a block id."""

BLOCK_URL = re.compile(rf"(?<![\w.])/({BLOCK_ROUTES})/(\d+)(?=[/?#\"'\s)\]|<>]|$)")
"""A link to a block by id, such as /view/123 or /images/123/a.png."""

LECTURE_URL = re.compile(
    r"(?<![\w.])/(showLectureInfo|lecture)/(\d+)(?=[/?#\"'\s)\]|<>]|$)"
)
"""A link to a lecture by id."""

EVENT_URL = re.compile(r"(?<![\w.])/(events)/(\d+)(?=[/?#\"'\s)\]|<>]|$)")
"""A link to an event by id."""

RD_ATTRIBUTE = re.compile(r"(\brd\s*=\s*[\"']?)(\d+)(?=[\"'\s}]|$)")
"""A paragraph reference attribute written in text, such as rd="123"."""

TASK_ID_START = re.compile(r"^(\d+)(?=\.)")
"""The document id at the start of a task id 123.task."""

UPLOAD_PATH_START = re.compile(r"^(\d+)(?=/)")
"""The document id at the start of an upload path 123/task/user/1/file."""

FIELD_LINE = re.compile(r"(?m)^(\s*-\s*(?:tally:)?)(\d+)(?=\.[A-Za-z_])")
"""A line of a fields list of a plugin, such as "- 14.hetu=HETU" or
"- tally:641.total_points=t11": the number is always a document id."""

TALLY_FIELD = re.compile(r"(\btally:)(\d+)(?=\.[A-Za-z_])")
"""A tally field of another document, such as tally:641.total_points."""

TASK_ID_IN_TEXT = re.compile(r"(?<![\w./$@%-])(\d+)\.([A-Za-z_][\w-]*)")
"""Something that looks like a task id 123.name in text, such as in the fields of
jsrunner. Changed only if the document has a task of that name; otherwise listed."""

LINK_COLUMNS = (
    ("usernotes", "content"),
    ("usernotes", "html"),
    ("annotationcomment", "content"),
    ("velpcontent", "content"),
    ("message", "message"),
    ("event", "message"),
)
"""Columns of free text that may have links to documents and files by id."""


@dataclass(frozen=True)
class KeepUser:
    """A user who gets given ids instead of ids of the new machine,
    such as the developer's own account with its ids in production."""

    name: str
    """The user name on this machine."""

    user_id: int
    """The id that the user gets."""

    group_id: int
    """The id that the personal group of the user gets."""

    @staticmethod
    def parse(value: str) -> "KeepUser":
        """Reads a user from the form name=user_id:group_id.

        :param value: The text, such as "vesal=1:5".
        :return: The user.
        :raises ConversionError: If the text is not in that form.
        """
        m = re.fullmatch(r"([^=]+)=(\d+):(\d+)", value.strip())
        if not m:
            raise ConversionError(
                f"Give the user as name=user_id:group_id, not {value!r}."
            )
        return KeepUser(m.group(1), int(m.group(2)), int(m.group(3)))


@dataclass(frozen=True)
class KeepGroup:
    """A group that gets a given id instead of an id of the new machine,
    such as a group that the installation created, with its id in production."""

    name: str
    """The group name on this machine."""

    group_id: int
    """The id that the group gets."""

    @staticmethod
    def parse(value: str) -> "KeepGroup":
        """Reads a group from the form name=group_id.

        :param value: The text, such as "Administrators=803".
        :return: The group.
        :raises ConversionError: If the text is not in that form.
        """
        m = re.fullmatch(r"([^=]+)=(\d+)", value.strip())
        if not m:
            raise ConversionError(f"Give the group as name=group_id, not {value!r}.")
        return KeepGroup(m.group(1), int(m.group(2)))


@dataclass
class OldIds:
    """The ids that existed before the conversion, by table."""

    blocks: set[int] = field(default_factory=set)
    """Ids of blocks (documents, folders, files, ...)."""

    users: set[int] = field(default_factory=set)
    """Ids of users, also the negative ones of temporary users."""

    groups: set[int] = field(default_factory=set)
    """Ids of user groups."""

    lectures: set[int] = field(default_factory=set)
    """Ids of lectures."""

    events: set[int] = field(default_factory=set)
    """Ids of calendar events."""

    documents: set[int] = field(default_factory=set)
    """Ids of documents and translations."""

    tasks: set[str] = field(default_factory=set)
    """Known task ids docid.name: from answers, task blocks and the taskId
    attributes of paragraphs."""


@dataclass
class ConversionReport:
    """What the conversion changed or would change."""

    machine: int
    """The machine converted to."""

    rows: dict[str, int] = field(default_factory=dict)
    """Changed rows by table (id columns)."""

    text_rows: dict[str, int] = field(default_factory=dict)
    """Changed rows by text column, as table.column."""

    renamed_dirs: int = 0
    """Folders renamed from the old id to the new one."""

    changed_files: int = 0
    """Paragraph and changelog files whose content changed."""

    emptied_caches: list[str] = field(default_factory=list)
    """Caches that were emptied."""

    to_check: list[str] = field(default_factory=list)
    """Text that looks like a reference to an old id and was not changed."""

    kept_users: list[str] = field(default_factory=list)
    """Users who got given ids, as text."""


class ConversionError(Exception):
    """The conversion cannot be done."""


def shift_id(value: int, offset: int) -> int:
    """Moves one id from the range of machine 0 to the range of another machine.

    0 stays 0, because it is reserved (anonymous user, group "Logged-in users").

    :param value: The id.
    :param offset: machine * 10^11.
    :return: The id in the new range: positive ids grow, negative ones decrease.
    """
    if 0 < value <= LOW_MAX:
        return value + offset
    if -LOW_MAX <= value < 0:
        return value - offset
    return value


def shift_if_known(match_text: str, known: set[int], offset: int) -> str:
    """Moves an id written as text, if it is a known old id.

    :param match_text: The digits of the id.
    :param known: The old ids that may be moved.
    :param offset: machine * 10^11.
    :return: The new id as text, or the text as it was.
    """
    value = int(match_text)
    return str(shift_id(value, offset)) if value in known else match_text


def change_pref_ids(
    value: str, doc_id: Callable[[int], int], task_id: Callable[[str], str]
) -> str:
    """Changes the document ids in the preferences of a user.

    :param value: The preferences as JSON.
    :param doc_id: Gives the new id of a document, or the id as it was.
    :param task_id: Gives the new form of a task id 123.task, or it as it was.
    :return: The preferences with the new ids; the same text if nothing changed.
    """
    try:
        p = json.loads(value)
    except ValueError:
        return value
    if not isinstance(p, dict):
        return value
    for key in ("style_doc_ids", "quick_select_style_doc_ids"):
        if isinstance(p.get(key), list):
            p[key] = [doc_id(i) if isinstance(i, int) else i for i in p[key]]
    fetch = p.get("last_answer_fetch")
    if isinstance(fetch, dict):
        p["last_answer_fetch"] = {task_id(k): v for k, v in fetch.items()}
    return value if p == json.loads(value) else json.dumps(p)


class IdColumn(Protocol):
    """A column that contains global ids, as a row of FIND_COLUMNS."""

    rel: int
    """The oid of the table."""

    table_name: str
    """The table, quoted if needed."""

    attnum: int
    """The number of the column in the table."""

    column_name: str
    """The column, quoted if needed."""


def check_no_other_connections(conn: Connection) -> None:
    """Checks that no other program uses the database.

    :param conn: The database connection.
    :raises ConversionError: If there are other connections, so TIM seems to be running.
    """
    others = conn.execute(
        text(
            "SELECT count(*) FROM pg_stat_activity "
            "WHERE datname = current_database() AND pid <> pg_backend_pid() "
            "AND backend_type = 'client backend'"
        )
    ).scalar_one()
    if others:
        raise ConversionError(
            f"{others} other connections to the database: stop TIM first "
            "(also the containers run from PyCharm)."
        )


def find_id_columns(
    conn: Connection, tables: list[str], extra: list[tuple[str, str]]
) -> list[Any]:
    """Finds the primary keys of tables and every column that refers to them.

    :param conn: The database connection.
    :param tables: The tables.
    :param extra: Columns without a foreign key that refer to the tables,
        as pairs of table and column. Missing ones are skipped.
    :return: Rows with the fields of IdColumn.
    """
    return list(
        conn.execute(
            FIND_COLUMNS,
            {
                "tables": tables,
                "extra_tables": [t for t, _ in extra],
                "extra_columns": [c for _, c in extra],
            },
        ).all()
    )


def find_group_columns(conn: Connection) -> list[Any]:
    """Finds the id column of user groups and every column that refers to it.

    :param conn: The database connection.
    :return: Rows with the fields of IdColumn.
    """
    return find_id_columns(
        conn,
        ["usergroup"],
        [tc for tc in COLUMNS_WITHOUT_FOREIGN_KEY if tc[1] == "usergroup_id"],
    )


def drop_foreign_keys(conn: Connection, columns: list[Any]) -> list[Any]:
    """Drops the foreign keys from or to columns, so that the columns
    can be changed one table at a time.

    :param conn: The database connection.
    :param columns: The columns, from find_id_columns.
    :return: The dropped foreign keys for restore_foreign_keys.
    """
    changed = {(c.rel, c.attnum) for c in columns}
    foreign_keys = [
        fk
        for fk in conn.execute(FIND_FOREIGN_KEYS).all()
        if any((fk.rel, k) in changed for k in fk.conkey)
        or any((fk.ref_rel, k) in changed for k in fk.confkey)
    ]
    for fk in foreign_keys:
        conn.exec_driver_sql(f"ALTER TABLE {fk.table_name} DROP CONSTRAINT {fk.name}")
    return foreign_keys


def restore_foreign_keys(conn: Connection, foreign_keys: list[Any]) -> None:
    """Creates the dropped foreign keys again. The database checks every row.

    :param conn: The database connection.
    :param foreign_keys: The foreign keys from drop_foreign_keys.
    """
    for fk in foreign_keys:
        definition = fk.definition.removesuffix(" NOT VALID")
        conn.exec_driver_sql(
            f"ALTER TABLE {fk.table_name} ADD CONSTRAINT {fk.name} {definition}"
        )


def change_log_groups(content: str, new_ids: dict[int, int]) -> str:
    """Changes the group ids of a changelog, one JSON object on each line.

    :param content: The changelog.
    :param new_ids: Old group id -> new group id. Other groups stay.
    :return: The changelog with the new group ids.
    """
    lines = []
    for line in content.splitlines(keepends=True):
        try:
            entry = json.loads(line)
        except ValueError:
            lines.append(line)
            continue
        gid = entry.get("group_id") if isinstance(entry, dict) else None
        if isinstance(gid, int) and gid in new_ids:
            entry["group_id"] = new_ids[gid]
            end = "\n" if line.endswith("\n") else ""
            lines.append(json.dumps(entry) + end)
        else:
            lines.append(line)
    return "".join(lines)


def replace_file(path: Path, content: str) -> None:
    """Writes a file so that it has either the old or the new content, never a part.

    :param path: The file.
    :param content: The new content.
    """
    tmp = path.with_name(path.name + ".convert-tmp")
    tmp.write_text(content, encoding="utf-8")
    os.replace(tmp, path)


class Converter:
    """Converts one database and its files to a machine. See the module docstring."""

    def __init__(
        self,
        conn: Connection,
        machine: int,
        files_path: Path,
        cache_path: Path | None,
        clear_redis: Callable[[], None] | None = None,
        keep_users: list[KeepUser] | None = None,
        keep_groups: list[KeepGroup] | None = None,
    ) -> None:
        """Prepares a conversion.

        :param conn: The database connection. The caller commits or rolls back.
        :param machine: The machine to convert to, 1 or more.
        :param files_path: The root of the TIM files (FILES_PATH).
        :param cache_path: The cache folder (/cache), or None to leave it alone.
        :param clear_redis: Empties the Redis cache, or None to leave it alone.
        :param keep_users: Users who get given ids, such as the developer's own
            account with its ids in production.
        :param keep_groups: Groups that get given ids, such as the groups that the
            installation created, with their ids in production.
        :raises ConversionError: If the machine id is 0 or not valid.
        """
        try:
            check_machine_id(machine)
        except ValueError as e:
            raise ConversionError(str(e)) from e
        if machine == 0:
            raise ConversionError("Machine 0 is production; it is never converted.")
        self.conn = conn
        self.machine = machine
        self.offset = machine * NUMBERS_PER_MACHINE
        self.files_path = files_path
        self.cache_path = cache_path
        self.clear_redis = clear_redis
        self.old = OldIds()
        self.report = ConversionReport(machine)
        self.keep_users = keep_users or []
        self.keep_groups = keep_groups or []
        self.paragraph_texts: list[tuple[str, str, str, str]] = []
        """The paragraph files read by read_paragraph_tasks: document folder,
        paragraph folder, file name and content."""
        self.user_map: dict[int, int] = {}
        """Old user id -> given id, for the kept users."""
        self.group_map: dict[int, int] = {}
        """Old group id -> given id, for the personal groups of the kept users."""
        self.renamed: list[tuple[Path, Path]] = []
        """The folders renamed, as pairs of the old and the new path."""
        self.rewritten: list[tuple[Path, str]] = []
        """The files written, with their old content."""

    def check_preconditions(self, allow_other_connections: bool = False) -> None:
        """Checks that the conversion can be done.

        :param allow_other_connections: Whether other connections to the database are allowed.
        :raises ConversionError: If TIM seems to be running, the sequences are already
            limited to a machine or the range of the machine already has rows.
        """
        if not allow_other_connections:
            check_no_other_connections(self.conn)
        for s in sequence_states(self.conn):
            if s.machine not in (None, 0):
                raise ConversionError(
                    f"{s.sequence} is already limited to machine {s.machine}."
                )
        r = id_range(self.machine)
        for table, column in self.id_columns_of_global_tables():
            used = self.conn.execute(
                text(
                    f"SELECT count(*) FROM {table} WHERE {column} BETWEEN :lo AND :hi"
                ),
                {"lo": r.min_value, "hi": r.max_value},
            ).scalar_one()
            if used:
                raise ConversionError(
                    f"{table} already has {used} rows in the range of machine {self.machine}."
                )

    def id_columns_of_global_tables(self) -> list[tuple[str, str]]:
        """Returns the primary key columns of the global tables.

        :return: Pairs of table and column.
        """
        rows = self.conn.execute(
            text(
                "SELECT i.indrelid::regclass::text AS table_name, "
                "quote_ident(a.attname) AS column_name "
                "FROM pg_index i JOIN pg_attribute a "
                "ON a.attrelid = i.indrelid AND a.attnum = i.indkey[0] "
                "WHERE i.indisprimary "
                "AND i.indrelid = ANY (CAST(CAST(:tables AS text[]) AS regclass[]))"
            ),
            {"tables": GLOBAL_ID_TABLES},
        )
        return [(r.table_name, r.column_name) for r in rows]

    def read_old_ids(self) -> None:
        """Reads the ids that exist before the conversion."""

        def ids(sql: str) -> set[int]:
            """Reads one set of ids.

            :param sql: A query that returns one id column.
            :return: The ids.
            """
            return set(self.conn.execute(text(sql)).scalars())

        self.old.blocks = ids("SELECT id FROM block")
        self.old.users = ids("SELECT id FROM useraccount")
        self.old.groups = ids("SELECT id FROM usergroup")
        self.old.lectures = ids("SELECT lecture_id FROM lecture")
        self.old.events = ids("SELECT event_id FROM event")
        self.old.documents = ids("SELECT id FROM docentry") | ids(
            "SELECT doc_id FROM translation"
        )
        for table in ("answer", "taskblock"):
            self.old.tasks |= set(
                self.conn.execute(
                    text(
                        f"SELECT DISTINCT split_part(task_id, '.', 1) || '.' || "
                        f"split_part(task_id, '.', 2) FROM {table} "
                        f"WHERE task_id ~ '^[0-9]+[.]'"
                    )
                ).scalars()
            )
        self.read_paragraph_tasks()

    def read_paragraph_tasks(self) -> None:
        """Reads all paragraph files once, keeps their text for convert_files
        and adds their taskId attributes to the known tasks."""
        self.paragraph_texts = []
        for doc_dir in self.doc_dirs("pars"):
            for par_dir in doc_dir.iterdir():
                if not par_dir.is_dir():
                    continue
                for f in par_dir.iterdir():
                    if not f.is_file() or f.is_symlink():
                        continue
                    try:
                        content = f.read_text(encoding="utf-8")
                    except (UnicodeDecodeError, OSError):
                        continue
                    self.paragraph_texts.append(
                        (doc_dir.name, par_dir.name, f.name, content)
                    )
                    try:
                        par = json.loads(content)
                    except ValueError:
                        continue
                    attrs = par.get("attrs") if isinstance(par, dict) else None
                    task = attrs.get("taskId") if isinstance(attrs, dict) else None
                    if isinstance(task, str) and task:
                        self.old.tasks.add(f"{doc_dir.name}.{task}")

    def resolve_kept_users(self) -> None:
        """Finds the kept users, their personal groups and the kept groups,
        and checks the given ids.

        :raises ConversionError: If a user, its personal group or a group is not found,
            or a given id is 0, given twice or would collide with a converted id.
        """
        shifted_users = {shift_id(i, self.offset) for i in self.old.users}
        shifted_groups = {shift_id(i, self.offset) for i in self.old.groups}
        for k in self.keep_users:
            row = self.conn.execute(
                text(
                    "SELECT u.id AS user_id, g.id AS group_id FROM useraccount u "
                    "JOIN usergroupmember m ON m.user_id = u.id "
                    "JOIN usergroup g ON g.id = m.usergroup_id AND g.name = u.name "
                    "WHERE u.name = :name"
                ),
                {"name": k.name},
            ).first()
            if row is None:
                raise ConversionError(
                    f"User {k.name} or the personal group of the user was not found."
                )
            for given, used, mapping, what in (
                (k.user_id, shifted_users, self.user_map, "user"),
                (k.group_id, shifted_groups, self.group_map, "group"),
            ):
                if given == 0 or given in used or given in mapping.values():
                    raise ConversionError(
                        f"The {what} id {given} of {k.name} is 0, used twice "
                        "or the same as a converted id."
                    )
            self.user_map[row.user_id] = k.user_id
            self.group_map[row.group_id] = k.group_id
            self.report.kept_users.append(
                f"{k.name}: user {row.user_id} -> {k.user_id}, "
                f"group {row.group_id} -> {k.group_id}"
            )
        for g in self.keep_groups:
            old_id = self.conn.execute(
                text("SELECT id FROM usergroup WHERE name = :name"), {"name": g.name}
            ).scalar()
            if old_id is None:
                raise ConversionError(f"Group {g.name} was not found.")
            if (
                g.group_id == 0
                or old_id == 0
                or old_id in self.group_map
                or g.group_id in shifted_groups
                or g.group_id in self.group_map.values()
            ):
                raise ConversionError(
                    f"The group {g.name} is reserved or kept twice, or its id "
                    f"{g.group_id} is 0, used twice or the same as a converted id."
                )
            self.group_map[old_id] = g.group_id
            self.report.kept_users.append(f"group {g.name}: {old_id} -> {g.group_id}")

    def new_user_id(self, old: int) -> int:
        """Gives the new id of a user.

        :param old: The id before the conversion.
        :return: The given id of a kept user, otherwise the id in the machine range.
        """
        return self.user_map.get(old, shift_id(old, self.offset))

    def new_group_id(self, old: int) -> int:
        """Gives the new id of a user group.

        :param old: The id before the conversion.
        :return: The given id of a kept personal group, otherwise the id in the machine range.
        """
        return self.group_map.get(old, shift_id(old, self.offset))

    def run(self, dry_run: bool) -> ConversionReport:
        """Does the whole conversion.

        The database changes are made in the transaction of the connection;
        the caller commits them. With dry_run, the database is changed but the
        caller rolls it back, and no file is touched. If this fails or the
        caller cannot commit, the caller calls restore_files.

        :param dry_run: Whether to only report what would change.
        :return: The report.
        """
        self.read_old_ids()
        self.resolve_kept_users()
        self.convert_text_columns()
        self.convert_id_columns()
        self.delete_printed_documents()
        file_plan = self.plan_files()
        self.report.renamed_dirs = len(file_plan)
        # The files are changed last, when nothing in the database can fail.
        apply_sequence_changes(
            self.conn,
            plan_machine_sequences(self.conn, self.machine, sequence_states(self.conn)),
        )
        if not dry_run:
            self.rename_dirs(file_plan)
            self.empty_caches()
        self.convert_files(dry_run)
        return self.report

    def restore_files(self) -> None:
        """Gives the files their old content and the folders their old names back,
        when the database changes are not committed. The emptied caches stay empty."""
        while self.rewritten:
            path, content = self.rewritten[-1]
            replace_file(path, content)
            self.rewritten.pop()
        while self.renamed:
            old, new = self.renamed[-1]
            new.rename(old)
            self.renamed.pop()

    # Database: id columns

    def convert_id_columns(self) -> None:
        """Moves every global id and every column that refers to one.

        The foreign keys are dropped first and recreated afterwards,
        so that the columns can be changed one table at a time.
        """
        columns = find_id_columns(
            self.conn, GLOBAL_ID_TABLES, COLUMNS_WITHOUT_FOREIGN_KEY
        )
        # Found before the foreign keys are dropped, because they are found through them.
        user_columns = find_id_columns(self.conn, ["useraccount"], [])
        group_columns = find_group_columns(self.conn)
        by_table: dict[str, list[str]] = defaultdict(list)
        for c in columns:
            by_table[c.table_name].append(c.column_name)
        foreign_keys = drop_foreign_keys(self.conn, columns)
        params = {"low": LOW_MAX, "offset": self.offset}
        for table, names in by_table.items():
            sets = ", ".join(
                f"{n} = CASE WHEN {n} BETWEEN 1 AND :low THEN {n} + :offset "
                f"WHEN {n} BETWEEN -:low AND -1 THEN {n} - :offset ELSE {n} END"
                for n in names
            )
            where = " OR ".join(
                f"{n} BETWEEN 1 AND :low OR {n} BETWEEN -:low AND -1" for n in names
            )
            result = self.conn.execute(
                text(f"UPDATE {table} SET {sets} WHERE {where}"), params
            )
            if result.rowcount:
                self.report.rows[table] = result.rowcount
        self.give_kept_ids(user_columns, self.user_map)
        self.give_kept_ids(group_columns, self.group_map)
        restore_foreign_keys(self.conn, foreign_keys)

    def give_kept_ids(self, columns: list[Any], mapping: dict[int, int]) -> None:
        """Gives the kept users or groups their given ids, after the shift.

        Called while the foreign keys are dropped.

        :param columns: The id column of the users or groups and the columns
            that refer to it, from find_id_columns.
        :param mapping: Old id -> given id.
        """
        for c in columns:
            for old, given in mapping.items():
                self.conn.execute(
                    text(
                        f"UPDATE {c.table_name} SET {c.column_name} = :given "
                        f"WHERE {c.column_name} = :shifted"
                    ),
                    {"given": given, "shifted": shift_id(old, self.offset)},
                )

    # Database: text columns

    def update_text_column(
        self,
        table: str,
        column: str,
        convert: Callable[[str], str],
        where: str = "",
    ) -> None:
        """Rewrites one text column row by row.

        Rows are found by their physical address (ctid), because some tables
        have no single-column key. Each row is updated once, so the address holds.

        :param table: The table.
        :param column: The text column.
        :param convert: Gives the new text from the old one.
        :param where: An extra SQL condition, such as "type_id = 10".
        """
        condition = f"{column} IS NOT NULL" + (f" AND {where}" if where else "")
        rows = self.conn.execute(
            text(
                f"SELECT ctid::text AS k, {column} AS v FROM {table} WHERE {condition}"
            )
        ).all()
        count = 0
        for r in rows:
            new = convert(r.v)
            if new != r.v:
                self.conn.execute(
                    text(
                        f"UPDATE {table} SET {column} = :v WHERE ctid = CAST(:k AS tid)"
                    ),
                    {"v": new, "k": r.k},
                )
                count += 1
        if count:
            self.report.text_rows[f"{table}.{column}"] = count

    def task_id(self, value: str) -> str:
        """Moves the document id of a task id 123.task.

        :param value: The task id.
        :return: The task id with the new document id.
        """
        return TASK_ID_START.sub(
            lambda m: shift_if_known(m.group(1), self.old.blocks, self.offset), value
        )

    def upload_path(self, value: str) -> str:
        """Moves the document id of an upload path 123/task/user/1/file.

        :param value: The path.
        :return: The path with the new document id.
        """
        return UPLOAD_PATH_START.sub(
            lambda m: shift_if_known(m.group(1), self.old.blocks, self.offset), value
        )

    def links(self, value: str, where: str | None = None) -> str:
        """Moves the ids in links and rd attributes of free text.

        Task ids 123.name are moved if the document has a task of that name.
        Others that start with a document id are listed in the report.

        :param value: The text.
        :param where: Where the text is, for the report; None to not report.
        :return: The text with the new ids.
        """

        def by(known: set[int]) -> Callable[[re.Match[str]], str]:
            """Makes a replacement that moves the second group if it is a known id.

            :param known: The old ids that may be moved.
            :return: The replacement function.
            """

            def replace(m: re.Match[str]) -> str:
                """Replaces one match.

                :param m: The match: the route or attribute, and the id.
                :return: The match with the new id.
                """
                return m.group(0)[: m.start(2) - m.start(0)] + shift_if_known(
                    m.group(2), known, self.offset
                )

            return replace

        new = BLOCK_URL.sub(by(self.old.blocks), value)
        new = LECTURE_URL.sub(by(self.old.lectures), new)
        new = EVENT_URL.sub(by(self.old.events), new)
        new = RD_ATTRIBUTE.sub(by(self.old.blocks), new)
        new = FIELD_LINE.sub(by(self.old.documents), new)
        new = TALLY_FIELD.sub(by(self.old.documents), new)

        def task(m: re.Match[str]) -> str:
            """Moves one task id if it is a known task of a document.

            :param m: The match: the document id and the task name.
            :return: The task id with the new document id, or the text as it was.
            """
            doc_id = int(m.group(1))
            if doc_id not in self.old.documents:
                return m.group(0)
            if m.group(0) in self.old.tasks:
                return f"{shift_id(doc_id, self.offset)}.{m.group(2)}"
            if where is not None:
                self.report.to_check.append(f"{where}: {m.group(0)}")
            return m.group(0)

        return TASK_ID_IN_TEXT.sub(task, new)

    def prefs(self, value: str) -> str:
        """Moves the document ids in the preferences of a user.

        :param value: The preferences as JSON.
        :return: The preferences with the new ids.
        """
        return change_pref_ids(
            value,
            lambda i: shift_id(i, self.offset) if i in self.old.blocks else i,
            self.task_id,
        )

    def scheduled_args(self, value: str) -> str:
        """Moves the ids in the arguments of a scheduled function: [user id, task id, args].

        :param value: The arguments as JSON.
        :return: The arguments with the new ids.
        """
        try:
            args = json.loads(value)
        except ValueError:
            return value
        if not isinstance(args, list) or len(args) < 2:
            return value
        if isinstance(args[0], int) and args[0] in self.old.users:
            args[0] = self.new_user_id(args[0])
        if isinstance(args[1], str):
            args[1] = self.task_id(args[1])
        new = json.dumps(args)
        return value if json.loads(new) == json.loads(value) else new

    def convert_text_columns(self) -> None:
        """Moves the ids in the text columns listed in the plan (step 2).

        Done before the id columns, so that the keys of the rows are still the old ones.
        """
        upd = self.update_text_column
        for table in ("answer", "taskblock", "pendingnotification"):
            upd(table, "task_id", self.task_id)
        upd("block", "description", self.task_id, "type_id = 10")
        upd("block", "description", self.upload_path, "type_id = 8")
        upd("answer", "content", self.links)
        upd("useraccount", "prefs", self.prefs)
        upd("celery_periodic_task", "name", self.task_id)
        upd("celery_periodic_task", "args", self.scheduled_args)
        for table, column in LINK_COLUMNS:
            if self.has_column(table, column):
                upd(table, column, partial(self.links, where=f"{table}.{column}"))

    def has_column(self, table: str, column: str) -> bool:
        """Tells whether a table has a column, because databases differ.

        :param table: The table.
        :param column: The column.
        :return: True if the column exists.
        """
        return bool(
            self.conn.execute(
                text(
                    "SELECT 1 FROM information_schema.columns "
                    "WHERE table_schema = current_schema() "
                    "AND table_name = :t AND column_name = :c"
                ),
                {"t": table, "c": column},
            ).first()
        )

    def delete_printed_documents(self) -> None:
        """Deletes the cached printed documents, whose paths contain ids."""
        result = self.conn.execute(text("DELETE FROM printed_doc"))
        if result.rowcount:
            self.report.rows["printed_doc (deleted)"] = result.rowcount

    # Files

    def plan_files(self) -> list[tuple[Path, Path]]:
        """Lists the folders named by an old id.

        :return: Pairs of the old and the new path.
        :raises ConversionError: If a folder with a new name exists already.
        """
        plan = []
        for parent in (
            self.files_path / "docs",
            self.files_path / "pars",
            self.files_path / "blocks" / "files",
            self.files_path / "blocks" / "images",
            self.files_path / "blocks" / "uploads",
        ):
            if not parent.is_dir():
                continue
            for d in parent.iterdir():
                if d.is_dir() and d.name.isdigit() and int(d.name) in self.old.blocks:
                    new = parent / str(shift_id(int(d.name), self.offset))
                    if new.exists():
                        raise ConversionError(f"{new} exists already.")
                    plan.append((d, new))
        return plan

    def rename_dirs(self, plan: list[tuple[Path, Path]]) -> None:
        """Renames the folders.

        :param plan: Pairs of the old and the new path, from plan_files.
        """
        for old, new in plan:
            old.rename(new)
            self.renamed.append((old, new))

    def empty_caches(self) -> None:
        """Empties the caches that contain ids: the files under /cache that
        are named by ids, the SHA-1 cache, the clipboards and Redis."""
        candidates = [self.files_path / "sha1-cache", self.files_path / "clipboard"]
        if self.cache_path:
            candidates += [
                self.cache_path / "refs",
                self.cache_path / "printed_documents",
            ]
        for path in candidates:
            if path.exists():
                shutil.rmtree(path)
                self.report.emptied_caches.append(str(path))
        if self.clear_redis:
            self.clear_redis()
            self.report.emptied_caches.append("redis")

    def convert_files(self, dry_run: bool) -> None:
        """Moves the ids inside the changelogs and paragraphs.

        Paragraph files lose their rendered HTML cache ("h"), because it may
        contain old ids; TIM renders them again.

        :param dry_run: Whether to only count the changes. Then the folders still
            have their old names.
        """
        changelog = partial(
            change_log_groups,
            new_ids={g: self.new_group_id(g) for g in self.old.groups},
        )
        for doc_dir in self.doc_dirs("docs"):
            log = doc_dir / "changelog"
            if log.is_file():
                self.rewrite(log, changelog, dry_run)
        pars = self.files_path / "pars"
        for doc_name, par_name, file_name, content in self.paragraph_texts:
            doc_id = int(doc_name)
            current = (
                doc_name
                if dry_run or doc_id not in self.old.blocks
                else str(shift_id(doc_id, self.offset))
            )
            self.rewrite(
                pars / current / par_name / file_name,
                partial(self.paragraph, where=f"{doc_name}/{par_name}"),
                dry_run,
                content,
            )

    def doc_dirs(self, kind: str) -> list[Path]:
        """Lists the document folders of docs or pars.

        :param kind: "docs" or "pars".
        :return: The folders.
        """
        parent = self.files_path / kind
        if not parent.is_dir():
            return []
        return [d for d in parent.iterdir() if d.is_dir() and d.name.isdigit()]

    def rewrite(
        self,
        path: Path,
        convert: Callable[[str], str],
        dry_run: bool,
        content: str | None = None,
    ) -> None:
        """Rewrites one file if its content changes.

        :param path: The file.
        :param convert: Gives the new content from the old one.
        :param dry_run: Whether to only count the change.
        :param content: The content read already; None to read the file.
        """
        old = content
        if old is None:
            try:
                old = path.read_text(encoding="utf-8")
            except (UnicodeDecodeError, OSError):
                return
        new = convert(old)
        if new == old:
            return
        self.report.changed_files += 1
        if not dry_run:
            self.rewritten.append((path, old))
            replace_file(path, new)

    def paragraph(self, content: str, where: str) -> str:
        """Moves the ids in one paragraph file: rd attributes and links in the text.

        :param content: The paragraph as JSON.
        :param where: Where the paragraph is, for the report.
        :return: The paragraph with the new ids and without the HTML cache.
        """
        try:
            par: dict[str, Any] = json.loads(content)
        except ValueError:
            return content
        if not isinstance(par, dict):
            return content
        original = json.loads(content)
        attrs = par.get("attrs")
        if isinstance(attrs, dict):
            rd = attrs.get("rd")
            if isinstance(rd, str) and rd.isdigit():
                attrs["rd"] = shift_if_known(rd, self.old.blocks, self.offset)
        md = par.get("md")
        if isinstance(md, str):
            par["md"] = self.links(md, f"pars/{where}")
        if par == original:
            return content
        par.pop("h", None)
        return json.dumps(par)


def describe(report: ConversionReport, dry_run: bool) -> list[str]:
    """Describes a conversion report for the user.

    :param report: The report.
    :param dry_run: Whether nothing was changed.
    :return: The lines to print.
    """
    verb = "Would change" if dry_run else "Changed"
    lines = [f"{verb} ids to machine {report.machine}:"]
    for table, n in sorted(report.rows.items()):
        lines.append(f"  {table}: {n} rows")
    for column, n in sorted(report.text_rows.items()):
        lines.append(f"  {column}: {n} rows (text)")
    lines.append(f"  folders renamed: {report.renamed_dirs}")
    lines.append(f"  files changed: {report.changed_files}")
    for k in report.kept_users:
        lines.append(f"  kept: {k}")
    if report.emptied_caches:
        lines.append(f"  caches emptied: {', '.join(report.emptied_caches)}")
    if report.to_check:
        lines.append(
            f"Check these {len(report.to_check)} places by hand: "
            "they look like task ids of old documents but were not changed:"
        )
        lines += [f"  {p}" for p in report.to_check]
    return lines
