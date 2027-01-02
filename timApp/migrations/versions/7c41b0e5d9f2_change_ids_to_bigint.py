"""Change ids to bigint

There are three kinds of ids:

* Global ids are the same in all TIM instances: machine * 2^37 + number.
  Production is machine 0, so this migration does not change any existing id.
* Local ids are plain numbers without the machine part.
* Ids that are set by the code, such as accesstype.id. They stay as integers,
  and so do the ids of the Celery scheduler tables.

The migration rewrites the largest tables in one transaction:

* TIM must not be in use while it runs.
* It needs free disk space for about a second copy of the database, plus WAL.

Foreign keys are recreated as NOT VALID, so they apply to new rows immediately.
Check the existing rows afterwards, while TIM is in use, with

    ./tim pg validate-fks

Revision ID: 7c41b0e5d9f2
Revises: 3c7d2e9a41b8
Create Date: 2026-12-20 12:00:00

"""

# revision identifiers, used by Alembic.
revision = "7c41b0e5d9f2"
down_revision = "3c7d2e9a41b8"

import logging
from collections import defaultdict

from alembic import op
from sqlalchemy import text

logger = logging.getLogger("alembic.runtime.migration")

# Tables whose own id is global. The sequence is limited to the range of the machine.
GLOBAL_ID_TABLES = [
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

# Tables whose own id is local to the TIM instance.
LOCAL_ID_TABLES = [
    "annotationcomment",
    "answertag",
    "consentchange",
    "haka_organization",
    "internalmessage_display",
    "lectureanswer",
    "message",
    "messagelist",
    "messagelist_distribution",
    "messagelist_member",
    "oauth2_auth_code",
    "oauth2_token",
    "peer_review",
    "pendingnotification",
    "personal_api_key",
    "plugintype",
    "printed_doc",
    "question",
    "readparagraph",
    "translationservicekey",
    "useranswer",
    "usercontact",
    "usernotes",
    "velpgrouplabel",
    "zip_sync_state",
]

# Columns that contain a global id but have no foreign key. Missing ones are skipped.
COLUMNS_WITHOUT_FOREIGN_KEY = [
    ("internalmessage", "replies_to"),
    ("rowownerinfo", "doc_id"),
    # The foreign key is missing in the production database.
    ("readparagraph", "usergroup_id"),
    # This table exists only in the production database.
    ("readparagraphs", "usergroup_id"),
]

# Largest id of machine 0.
MAX_ID = 2**37 - 1

# The primary keys of the tables, and every column that refers to them
# directly or through another table (such as docentry.id -> block.id).
# The columns are read from the database because databases differ from the models.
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
WHERE a.atttypid = CAST(:old_type AS regtype)
ORDER BY pg_total_relation_size(w.rel) DESC, w.rel, w.attnum
"""
)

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

FIND_SEQUENCES = text(
    """
SELECT pg_get_serial_sequence(i.indrelid::regclass::text, a.attname) AS name
FROM pg_index i
JOIN pg_attribute a ON a.attrelid = i.indrelid AND a.attnum = i.indkey[0]
WHERE i.indisprimary
  AND i.indrelid = ANY (CAST(CAST(:tables AS text[]) AS regclass[]))
"""
)


def change_id_type(old_type: str, new_type: str) -> None:
    """Changes the type of the id columns and of every column that refers to them.

    The columns are the primary keys of GLOBAL_ID_TABLES and LOCAL_ID_TABLES,
    the columns that refer to them directly or through another table,
    and COLUMNS_WITHOUT_FOREIGN_KEY. Columns that already have another type are skipped,
    so a partly converted database can be converted again.

    The foreign keys of the columns are dropped first and recreated as NOT VALID.
    The changed tables are analyzed at the end,
    because the change removes their statistics.
    Fails if a table stays locked for more than 30 seconds.

    :param old_type: The current type of the columns, such as "integer".
    :param new_type: The type to change the columns to, such as "bigint".
    """
    conn = op.get_bind()
    # Fail instead of waiting if TIM is still using the tables.
    conn.execute(text("SET LOCAL lock_timeout = '30s'"))

    columns = conn.execute(
        FIND_COLUMNS,
        {
            "tables": GLOBAL_ID_TABLES + LOCAL_ID_TABLES,
            "extra_tables": [t for t, _ in COLUMNS_WITHOUT_FOREIGN_KEY],
            "extra_columns": [c for _, c in COLUMNS_WITHOUT_FOREIGN_KEY],
            "old_type": old_type,
        },
    ).all()
    changed = {(c.rel, c.attnum) for c in columns}
    columns_by_table = defaultdict(list)
    for c in columns:
        columns_by_table[c.table_name].append(c.column_name)

    foreign_keys = [
        fk
        for fk in conn.execute(FIND_FOREIGN_KEYS).all()
        if any((fk.rel, k) in changed for k in fk.conkey)
        or any((fk.ref_rel, k) in changed for k in fk.confkey)
    ]

    for fk in foreign_keys:
        conn.exec_driver_sql(f"ALTER TABLE {fk.table_name} DROP CONSTRAINT {fk.name}")

    # One statement for each table, so that the table and its indexes are rewritten once.
    for table, names in columns_by_table.items():
        logger.info(f"Changing {table} ({', '.join(names)}) to {new_type}")
        changes = ", ".join(f"ALTER COLUMN {n} TYPE {new_type}" for n in names)
        conn.exec_driver_sql(f"ALTER TABLE {table} {changes}")

    for fk in foreign_keys:
        definition = fk.definition.removesuffix(" NOT VALID")
        conn.exec_driver_sql(
            f"ALTER TABLE {fk.table_name} ADD CONSTRAINT {fk.name} {definition} NOT VALID"
        )

    # The type change removes the statistics of the columns.
    for table in columns_by_table:
        conn.exec_driver_sql(f"ANALYZE {table}")


def set_sequence_limit(tables: list[str], limit: str) -> None:
    """Makes the id sequences of the tables bigint and sets their largest value.

    Tables whose id does not come from a sequence are skipped.

    :param tables: Names of the tables whose sequences are changed.
    :param limit: The limit as SQL, such as "MAXVALUE 137438953471" or "NO MAXVALUE".
    """
    conn = op.get_bind()
    for (sequence,) in conn.execute(FIND_SEQUENCES, {"tables": tables}).all():
        if sequence:
            conn.exec_driver_sql(f"ALTER SEQUENCE {sequence} AS bigint {limit}")


def upgrade():
    """Changes the ids to bigint.

    The global sequences are limited to the range of machine 0.
    """
    change_id_type("integer", "bigint")
    set_sequence_limit(GLOBAL_ID_TABLES, f"MAXVALUE {MAX_ID}")
    set_sequence_limit(LOCAL_ID_TABLES, "NO MAXVALUE")


def downgrade():
    """Changes the ids back to integer.

    Fails if the database already has ids that do not fit in an integer.
    """
    change_id_type("bigint", "integer")
    set_sequence_limit(GLOBAL_ID_TABLES + LOCAL_ID_TABLES, "NO MAXVALUE")
