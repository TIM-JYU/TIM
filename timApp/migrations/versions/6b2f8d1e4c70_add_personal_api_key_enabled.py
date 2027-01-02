"""Let the owner of a personal API key disable it for a while.

Revision ID: 6b2f8d1e4c70
Revises: 9b3d5f7a1c08
"""

from alembic import op
import sqlalchemy as sa

revision = "6b2f8d1e4c70"
down_revision = "9b3d5f7a1c08"


def upgrade():
    """Add the state of a key; the existing keys stay enabled."""
    op.add_column(
        "personal_api_key",
        sa.Column("enabled", sa.Boolean(), nullable=False, server_default=sa.true()),
    )


def downgrade():
    """Remove the state, which enables every key."""
    op.drop_column("personal_api_key", "enabled")
