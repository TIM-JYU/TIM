"""Add a descending sequence for the ids of temporary users.

Temporary users have negative ids. They were given as min(useraccount.id) - 1,
which would continue from the range of another machine after a transfer,
and two logins at the same time could get the same id.

The sequence is created in the range of machine 0 (-1 ... -(10^11 - 1)) and
continues below the smallest id there. ``flask machine-id set`` moves it to
the range of another machine.

Revision ID: 5e1a7c3b9d24
Revises: a6c2e41f9d07
Create Date: 2026-12-25 23:00:00

"""

from alembic import op

# revision identifiers, used by Alembic.
revision = "5e1a7c3b9d24"
down_revision = "a6c2e41f9d07"

# The smallest id of temporary users of machine 0.
MIN_ID = -(10**11 - 1)


def upgrade() -> None:
    """Creates the sequence and moves it below the existing temporary users."""
    op.execute(
        "CREATE SEQUENCE useraccount_temp_id_seq AS bigint INCREMENT BY -1 "
        f"MINVALUE {MIN_ID} MAXVALUE -1 START WITH -1"
    )
    op.execute(
        "SELECT setval('useraccount_temp_id_seq', "
        f"(SELECT coalesce(min(id) - 1, -1) FROM useraccount WHERE id BETWEEN {MIN_ID} AND -1), "
        "false)"
    )


def downgrade() -> None:
    """Drops the sequence."""
    op.execute("DROP SEQUENCE useraccount_temp_id_seq")
