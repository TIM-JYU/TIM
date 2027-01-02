"""Let a personal API key be borrowed from its home TIM.

A borrowed key has the address of the TIM where it was made. That TIM
tells whether the key is valid and its folders, so that a key is deleted
or changed in one place.

Revision ID: 3c7d2e9a41b8
Revises: 5a1e0c9d7b21
"""

from alembic import op
import sqlalchemy as sa

revision = "3c7d2e9a41b8"
down_revision = "5a1e0c9d7b21"


def upgrade():
    """Add the home TIM of a key and the time it was last asked."""
    op.add_column(
        "personal_api_key", sa.Column("origin", sa.String(512), nullable=True)
    )
    op.add_column(
        "personal_api_key",
        sa.Column("origin_checked", sa.DateTime(timezone=True), nullable=True),
    )


def downgrade():
    """Remove the home TIM of keys."""
    op.drop_column("personal_api_key", "origin_checked")
    op.drop_column("personal_api_key", "origin")
