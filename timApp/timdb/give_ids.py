"""Gives users and groups of an already converted TIM the ids that they have in production.

``flask machine-id convert`` can give such ids only while it converts the TIM.
This does the same afterwards, for example for a colleague who starts to use
a test machine: the user, its personal group or another group gets the given id
and everything that refers to it is changed:

* the id columns of the database and the columns that refer to them,
* the user ids in the arguments of scheduled functions,
* the group ids in the changelogs of the documents.

Run it only while TIM is stopped, after a backup of the database and the files.
Never on production (machine 0), because the other machines use its ids.
"""

import json
from dataclasses import dataclass, field
from pathlib import Path

from sqlalchemy import Connection, text

from timApp.timdb.machine_id import NO_MACHINE_ID, id_range
from timApp.timdb.machine_id_convert import (
    ConversionError,
    IdColumn,
    KeepGroup,
    KeepUser,
    change_log_groups,
    drop_foreign_keys,
    find_group_columns,
    find_id_columns,
    replace_file,
    restore_foreign_keys,
)


@dataclass
class GiveIdsReport:
    """What was changed or would be changed."""

    given: list[str] = field(default_factory=list)
    """The users and groups that get a new id, with the old and the new id."""

    already: list[str] = field(default_factory=list)
    """The users and groups that have the given id already."""

    rows: dict[str, int] = field(default_factory=dict)
    """Changed rows by column, as table.column."""

    changed_files: int = 0
    """Changelogs whose content changed."""


class IdGiver:
    """Gives ids to users and groups. See the module docstring."""

    def __init__(
        self,
        conn: Connection,
        machine: int,
        files_path: Path,
        users: list[KeepUser],
        groups: list[KeepGroup],
    ) -> None:
        """Prepares the change.

        :param conn: The database connection. The caller commits or rolls back.
        :param machine: The machine id of this TIM (TIM_MACHINE_ID).
        :param files_path: The root of the TIM files (FILES_PATH).
        :param users: The users and the ids for them and their personal groups.
        :param groups: The groups and their ids.
        :raises ConversionError: If this TIM has no machine id or is production,
            or no users or groups are given.
        """
        if machine == NO_MACHINE_ID:
            raise ConversionError(
                "This TIM has no machine id. Use machine-id convert, "
                "which has the same options --user and --group."
            )
        if machine == 0:
            raise ConversionError(
                "Machine 0 is production; other machines use its ids, "
                "so they are never changed."
            )
        if not users and not groups:
            raise ConversionError("Give at least one --user or --group.")
        self.conn = conn
        self.own_range = id_range(machine)
        self.files_path = files_path
        self.users = users
        self.groups = groups
        self.user_map: dict[int, int] = {}
        """Old user id -> given id."""
        self.group_map: dict[int, int] = {}
        """Old group id -> given id."""
        self.report = GiveIdsReport()
        self.old_logs: list[tuple[Path, str]] = []
        """The changelogs written, with their old content."""

    def run(self, dry_run: bool) -> GiveIdsReport:
        """Gives the ids.

        The database changes are made in the transaction of the connection.
        If the caller cannot commit them, it calls restore_files.

        :param dry_run: Whether to only report what would change. Then nothing
            is written or locked, so TIM may be running.
        :return: The report.
        :raises ConversionError: If a user or a group is not found or an id cannot be given.
        """
        self.resolve()
        if not self.user_map and not self.group_map:
            return self.report
        user_columns = find_id_columns(self.conn, ["useraccount"], [])
        group_columns = find_group_columns(self.conn)
        if dry_run:
            self.count_rows(user_columns, self.user_map)
            self.count_rows(group_columns, self.group_map)
        else:
            foreign_keys = drop_foreign_keys(self.conn, user_columns + group_columns)
            self.change_rows(user_columns, self.user_map)
            self.change_rows(group_columns, self.group_map)
            restore_foreign_keys(self.conn, foreign_keys)
        self.change_scheduled_functions(dry_run)
        self.change_logs(dry_run)
        return self.report

    def resolve(self) -> None:
        """Finds the old ids of the users and groups and checks the given ids.

        :raises ConversionError: If a user, its personal group or a group is not found
            or an id cannot be given.
        """
        for u in self.users:
            row = self.conn.execute(
                text(
                    "SELECT u.id AS user_id, g.id AS group_id FROM useraccount u "
                    "JOIN usergroupmember m ON m.user_id = u.id "
                    "JOIN usergroup g ON g.id = m.usergroup_id AND g.name = u.name "
                    "WHERE u.name = :name"
                ),
                {"name": u.name},
            ).first()
            if row is None:
                raise ConversionError(
                    f"User {u.name} or the personal group of the user was not found. "
                    "The user must log in to this TIM once first."
                )
            self.add("useraccount", u.name, row.user_id, u.user_id, self.user_map)
            self.add("usergroup", u.name, row.group_id, u.group_id, self.group_map)
        for g in self.groups:
            old = self.conn.execute(
                text("SELECT id FROM usergroup WHERE name = :name"), {"name": g.name}
            ).scalar()
            if old is None:
                raise ConversionError(f"Group {g.name} was not found.")
            self.add("usergroup", g.name, old, g.group_id, self.group_map)

    def add(
        self, table: str, name: str, old: int, given: int, mapping: dict[int, int]
    ) -> None:
        """Checks one given id and adds it to the mapping.

        :param table: useraccount or usergroup.
        :param name: The name of the user or the group.
        :param old: Its id now.
        :param given: The id to give.
        :param mapping: Old id -> given id for the table.
        :raises ConversionError: If the id cannot be given.
        """
        what = "User" if table == "useraccount" else "Group"
        if old == given:
            self.report.already.append(f"{what} {name}: {given}")
            return
        if old <= 0:
            raise ConversionError(f"{what} {name} is reserved or temporary.")
        if old in mapping:
            raise ConversionError(f"{what} {name} is given twice.")
        if given <= 0 or self.own_range.contains(given):
            raise ConversionError(
                f"{what} {name} cannot get the id {given}: "
                "it is not an id of another TIM."
            )
        if given in mapping.values():
            raise ConversionError(f"The id {given} is given to two in {table}.")
        # Only the two table names above are used.
        user_with_id = self.conn.execute(
            text(f"SELECT name FROM {table} WHERE id = :id"), {"id": given}
        ).first()
        if user_with_id is not None:
            raise ConversionError(
                f"{what} {name} cannot get the id {given}: "
                f"{user_with_id.name} has it here."
            )
        mapping[old] = given
        self.report.given.append(f"{what} {name}: {old} -> {given}")

    def count_rows(self, columns: list[IdColumn], mapping: dict[int, int]) -> None:
        """Counts the rows that change_rows would change.

        :param columns: The columns that contain the ids.
        :param mapping: Old id -> given id.
        """
        if not mapping:
            return
        for c in columns:
            n = self.conn.execute(
                text(
                    f"SELECT count(*) FROM {c.table_name} "
                    f"WHERE {c.column_name} = ANY (CAST(:old AS bigint[]))"
                ),
                {"old": list(mapping)},
            ).scalar_one()
            if n:
                self.report.rows[f"{c.table_name}.{c.column_name}"] = n

    def change_rows(self, columns: list[IdColumn], mapping: dict[int, int]) -> None:
        """Changes the ids in the columns. Called while the foreign keys are dropped.

        :param columns: The columns that contain the ids.
        :param mapping: Old id -> given id.
        """
        if not mapping:
            return
        for c in columns:
            result = self.conn.execute(
                text(
                    f"UPDATE {c.table_name} SET {c.column_name} = m.given "
                    "FROM unnest(CAST(:old AS bigint[]), CAST(:given AS bigint[])) "
                    f"AS m(old, given) WHERE {c.column_name} = m.old"
                ),
                {"old": list(mapping), "given": list(mapping.values())},
            )
            if result.rowcount:
                self.report.rows[f"{c.table_name}.{c.column_name}"] = result.rowcount

    def change_scheduled_functions(self, dry_run: bool) -> None:
        """Changes the user ids in the arguments of scheduled functions:
        [user id, task id, args].

        :param dry_run: Whether to only count the changes.
        """
        rows = self.conn.execute(
            text("SELECT id, args FROM celery_periodic_task WHERE args IS NOT NULL")
        ).all()
        count = 0
        for r in rows:
            try:
                args = json.loads(r.args)
            except ValueError:
                continue
            # A scheduled function has the task id second; other tasks are left alone.
            if (
                not isinstance(args, list)
                or len(args) < 2
                or not isinstance(args[0], int)
                or not isinstance(args[1], str)
                or args[0] not in self.user_map
            ):
                continue
            args[0] = self.user_map[args[0]]
            count += 1
            if not dry_run:
                self.conn.execute(
                    text("UPDATE celery_periodic_task SET args = :args WHERE id = :id"),
                    {"args": json.dumps(args), "id": r.id},
                )
        if count:
            self.report.rows["celery_periodic_task.args"] = count

    def change_logs(self, dry_run: bool) -> None:
        """Changes the group ids in the changelogs of the documents.

        If writing fails, the changelogs already written get their old content back.

        :param dry_run: Whether to only count the changes.
        """
        docs = self.files_path / "docs"
        if not self.group_map or not docs.is_dir():
            return
        try:
            for doc_dir in docs.iterdir():
                log = doc_dir / "changelog"
                if not doc_dir.name.isdigit() or not log.is_file():
                    continue
                old = log.read_text(encoding="utf-8")
                new = change_log_groups(old, self.group_map)
                if new == old:
                    continue
                self.report.changed_files += 1
                if not dry_run:
                    self.old_logs.append((log, old))
                    replace_file(log, new)
        except BaseException:
            self.restore_files()
            raise

    def restore_files(self) -> None:
        """Gives the changelogs their old content back, when the database
        changes are not committed."""
        while self.old_logs:
            path, content = self.old_logs.pop()
            replace_file(path, content)


def describe_given_ids(report: GiveIdsReport, dry_run: bool) -> list[str]:
    """Describes the report for the user.

    :param report: The report.
    :param dry_run: Whether nothing was changed.
    :return: The lines to print.
    """
    lines = [f"Has the id already: {a}" for a in report.already]
    if not report.given:
        return lines + ["Nothing to change."]
    lines.append("Would change:" if dry_run else "Changed:")
    lines += [f"  {g}" for g in report.given]
    lines += [f"  {column}: {n} rows" for column, n in sorted(report.rows.items())]
    lines.append(f"  changelogs: {report.changed_files}")
    return lines
