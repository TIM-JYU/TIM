"""Restrict personal keys to ZIP transfers and track authentication attempts.

Revision ID: d807b4f312aa
Revises: b793d120a011
"""

from alembic import op
import sqlalchemy as sa

revision = "d807b4f312aa"
down_revision = "b793d120a011"


def upgrade():
    """Assign the ZIP transfer scope to existing keys and add attempt tracking."""
    op.add_column(
        "personal_api_key",
        sa.Column("scope", sa.String(40), nullable=False, server_default="zip_push"),
    )
    op.alter_column("personal_api_key", "scope", server_default=None)
    op.add_column(
        "personal_api_key",
        sa.Column("last_auth_attempt", sa.DateTime(timezone=True), nullable=True),
    )


def downgrade():
    """Remove key scope and authentication attempt tracking."""
    op.drop_column("personal_api_key", "last_auth_attempt")
    op.drop_column("personal_api_key", "scope")
