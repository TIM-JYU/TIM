"""Give machines decimal id ranges of 10^11 and make six more tables global.

A global id was machine * 2^37 + number; it becomes machine * 10^11 + number,
so that people can read the machine from a raw id. The sequences of machine 0
get the new upper limit 10^11 - 1. A database whose sequences are limited to
another machine in the old ranges cannot be moved by this migration: restore
it from a backup taken before its conversion and convert it again.

The ids of readparagraph, annotationcomment, usernotes, lectureanswer, message
and answertag become global too: their rows can be transferred between machines
and have no natural key. Their ids, and every column that refers to them,
become bigint.

Revision ID: 9b3d5f7a1c08
Revises: 5e1a7c3b9d24
Create Date: 2026-12-26 12:00:00

"""

import sys

from alembic import op
from sqlalchemy import Connection, text

# revision identifiers, used by Alembic.
revision = "9b3d5f7a1c08"
down_revision = "5e1a7c3b9d24"

NEW_BASE = 10**11
"""Ids of one machine with the new layout."""

OLD_BASE = 2**37
"""Ids of one machine with the old layout."""

OLD_GLOBAL_TABLES = [
    "annotation",
    "answer",
    "askedjson",
    "askedquestion",
    "block",
    "event",
    "eventtag",
    "internalmessage",
    "lecture",
    "useraccount",
    "usergroup",
    "velp",
    "velplabel",
    "velpversion",
]
"""Tables that were global already in migration 7c41b0e5d9f2."""

NEW_GLOBAL_TABLES = [
    "readparagraph",
    "annotationcomment",
    "usernotes",
    "lectureanswer",
    "message",
    "answertag",
]
"""Tables that become global here."""

TEMP_USER_SEQUENCE = "useraccount_temp_id_seq"
"""The descending sequence of temporary users, from migration 5e1a7c3b9d24."""

SEQUENCES = text(
    """
SELECT c.relname AS table_name, quote_ident(a.attname) AS column_name,
       pg_get_serial_sequence(quote_ident(c.relname), a.attname) AS sequence,
       s.min_value, s.max_value, s.last_value
FROM pg_class c
JOIN pg_index i ON i.indrelid = c.oid AND i.indisprimary
JOIN pg_attribute a ON a.attrelid = c.oid AND a.attnum = i.indkey[0]
JOIN pg_sequences s
  ON quote_ident(s.schemaname) || '.' || quote_ident(s.sequencename)
     = pg_get_serial_sequence(quote_ident(c.relname), a.attname)
WHERE c.relname::text = ANY (CAST(:tables AS text[])) AND c.relnamespace = 'public'::regnamespace
ORDER BY 1
"""
)

REFERRING_INT_COLUMNS = text(
    """
SELECT DISTINCT c.conrelid::regclass::text AS table_name,
       quote_ident(a.attname) AS column_name
FROM pg_constraint c
JOIN unnest(c.conkey) AS k(attnum) ON true
JOIN pg_attribute a ON a.attrelid = c.conrelid AND a.attnum = k.attnum
WHERE c.contype = 'f' AND c.confrelid = to_regclass(:table)
  AND a.atttypid = 'integer'::regtype
"""
)

PRIMARY_KEY_INT_COLUMN = text(
    """
SELECT quote_ident(a.attname)
FROM pg_index i
JOIN pg_attribute a ON a.attrelid = i.indrelid AND a.attnum = i.indkey[0]
WHERE i.indrelid = to_regclass(:table) AND i.indisprimary
  AND a.atttypid = 'integer'::regtype
"""
)


def check_not_converted(conn: Connection) -> None:
    """Stops if a sequence is limited to another machine than 0 in the old ranges.

    :param conn: The database connection.
    :raises RuntimeError: If the database was converted to another machine.
    """
    rows = conn.execute(SEQUENCES, {"tables": OLD_GLOBAL_TABLES}).all()
    temp = conn.execute(
        text(
            "SELECT min_value FROM pg_sequences WHERE sequencename = :name",
        ),
        {"name": TEMP_USER_SEQUENCE},
    ).scalar()
    machine_0 = (OLD_BASE - 1, NEW_BASE - 1)
    converted = [
        r.sequence
        for r in rows
        if OLD_BASE <= r.max_value < 2**62 and r.max_value not in machine_0
    ]
    if temp is not None and -temp not in machine_0:
        converted.append(TEMP_USER_SEQUENCE)
    if converted:
        message = (
            "These sequences are limited to another machine than 0 in the old "
            f"ranges of 2^37 ids: {', '.join(converted)}. Restore the database "
            "from a backup taken before 'flask machine-id convert' and convert it again."
        )
        # Flask-Migrate does not show the exception, so print the reason.
        print(message, file=sys.stderr)
        raise RuntimeError(message)


def widen_to_bigint(conn: Connection, table: str) -> None:
    """Changes the primary key of a table, and the columns that refer to it, to bigint.

    :param conn: The database connection.
    :param table: The table.
    """
    pk = conn.execute(PRIMARY_KEY_INT_COLUMN, {"table": table}).scalar()
    if pk is None:
        return
    for r in conn.execute(REFERRING_INT_COLUMNS, {"table": table}).all():
        op.execute(
            f"ALTER TABLE {r.table_name} ALTER COLUMN {r.column_name} TYPE bigint"
        )
    op.execute(f"ALTER TABLE {table} ALTER COLUMN {pk} TYPE bigint")


def set_limits(conn: Connection, max_value: int) -> None:
    """Gives the sequences of all global tables the limits of machine 0.

    :param conn: The database connection.
    :param max_value: The largest id of machine 0.
    :raises RuntimeError: If a sequence has already given a larger id.
    """
    rows = conn.execute(
        SEQUENCES, {"tables": OLD_GLOBAL_TABLES + NEW_GLOBAL_TABLES}
    ).all()
    for r in rows:
        if r.last_value is not None and r.last_value > max_value:
            raise RuntimeError(
                f"{r.sequence} is at {r.last_value}, above the range of machine 0."
            )
        op.execute(f"ALTER SEQUENCE {r.sequence} AS bigint MAXVALUE {max_value}")
    exists = conn.execute(
        text("SELECT 1 FROM pg_sequences WHERE sequencename = :name"),
        {"name": TEMP_USER_SEQUENCE},
    ).scalar()
    if exists:
        op.execute(f"ALTER SEQUENCE {TEMP_USER_SEQUENCE} MINVALUE {-max_value}")


def upgrade() -> None:
    """Widens the new global tables and moves the limits to the decimal ranges.

    :raises RuntimeError: If the database was converted to another machine.
    """
    conn = op.get_bind()
    check_not_converted(conn)
    for table in NEW_GLOBAL_TABLES:
        widen_to_bigint(conn, table)
    set_limits(conn, NEW_BASE - 1)


def downgrade() -> None:
    """Moves the limits of machine 0 back to the old range. The columns stay bigint.

    :raises RuntimeError: If a sequence has already given an id above the old range.
    """
    set_limits(op.get_bind(), OLD_BASE - 1)
