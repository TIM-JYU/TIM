"""Add the sync state of manage page ZIP transfers between TIM instances.

Revision ID: 652039175ad3
Revises: d807b4f312aa
"""

from alembic import op
import sqlalchemy as sa

revision = "652039175ad3"
down_revision = "d807b4f312aa"


def upgrade():
    """Create the table of the last times a local and a remote folder were the same."""
    op.create_table(
        "zip_sync_state",
        sa.Column("id", sa.Integer(), nullable=False),
        sa.Column("folder_id", sa.Integer(), nullable=False),
        sa.Column("url", sa.String(2048), nullable=False),
        sa.Column("remote_folder", sa.String(1024), nullable=False),
        sa.Column("local_synced_at", sa.DateTime(timezone=True), nullable=False),
        sa.Column("remote_synced_at", sa.DateTime(timezone=True), nullable=False),
        sa.ForeignKeyConstraint(["folder_id"], ["block.id"], ondelete="CASCADE"),
        sa.PrimaryKeyConstraint("id"),
        sa.UniqueConstraint("folder_id", "url", "remote_folder"),
    )
    op.create_index(
        op.f("ix_zip_sync_state_folder_id"), "zip_sync_state", ["folder_id"]
    )


def downgrade():
    """Drop the sync state table."""
    op.drop_index(op.f("ix_zip_sync_state_folder_id"), table_name="zip_sync_state")
    op.drop_table("zip_sync_state")
