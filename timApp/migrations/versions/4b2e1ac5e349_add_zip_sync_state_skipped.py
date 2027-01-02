"""Add the items that the last sync skipped to the sync state of ZIP transfers.

Revision ID: 4b2e1ac5e349
Revises: 3c7d2e9a41b8
"""

from alembic import op
import sqlalchemy as sa

revision = "4b2e1ac5e349"
down_revision = "3c7d2e9a41b8"


def upgrade():
    """Add the JSON list of the paths that the last sync skipped."""
    op.add_column("zip_sync_state", sa.Column("skipped", sa.Text(), nullable=True))


def downgrade():
    """Drop the list of skipped paths."""
    op.drop_column("zip_sync_state", "skipped")
