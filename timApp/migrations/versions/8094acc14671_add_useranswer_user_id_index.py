"""Add index useranswer (user_id, answer_id)

Fetching one user's answers to a task, which TIM does on every page view and save,
then uses this index instead of scanning the answers of all users to the task.

The index is built with CREATE INDEX CONCURRENTLY, so answering is not blocked while it is built.

Revision ID: 8094acc14671
Revises: e03fd2104ce9
Create Date: 2026-12-25 22:00:00.000000

"""

# revision identifiers, used by Alembic.
revision = "8094acc14671"
down_revision = "e03fd2104ce9"

from alembic import op

INDEX = "ix_useranswer_user_id_answer_id"


def upgrade() -> None:
    """
    Creates the index without blocking writes. An invalid index left by an interrupted
    earlier build is dropped first, because IF NOT EXISTS would otherwise keep it.
    """
    with op.get_context().autocommit_block():
        op.execute(
            f"""
            DO $$
            BEGIN
                IF EXISTS (
                    SELECT 1 FROM pg_index i JOIN pg_class c ON c.oid = i.indexrelid
                    WHERE c.relname = '{INDEX}' AND NOT i.indisvalid
                ) THEN
                    DROP INDEX {INDEX};
                END IF;
            END
            $$
            """
        )
        op.execute(
            f"CREATE INDEX CONCURRENTLY IF NOT EXISTS {INDEX} ON useranswer (user_id, answer_id)"
        )


def downgrade() -> None:
    """Drops the index without blocking writes."""
    with op.get_context().autocommit_block():
        op.execute(f"DROP INDEX CONCURRENTLY IF EXISTS {INDEX}")
