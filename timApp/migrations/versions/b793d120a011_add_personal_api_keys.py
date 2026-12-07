"""Add personal API keys.

Revision ID: b793d120a011
Revises: e03fd2104ce9
"""

from alembic import op
import sqlalchemy as sa

revision = "b793d120a011"
down_revision = "e03fd2104ce9"


def upgrade():
    """Create the personal API key table and owner index."""
    op.create_table(
        "personal_api_key",
        sa.Column("id", sa.Integer(), primary_key=True),
        sa.Column(
            "user_id",
            sa.Integer(),
            sa.ForeignKey("useraccount.id", ondelete="CASCADE"),
            nullable=False,
        ),
        sa.Column("name", sa.String(200), nullable=False),
        sa.Column("prefix", sa.String(5), nullable=False),
        sa.Column("secret_hash", sa.String(60), nullable=False),
        sa.Column("created", sa.DateTime(timezone=True), nullable=False),
    )
    op.create_index("ix_personal_api_key_user_id", "personal_api_key", ["user_id"])


def downgrade():
    """Remove the personal API key table and owner index."""
    op.drop_index("ix_personal_api_key_user_id", table_name="personal_api_key")
    op.drop_table("personal_api_key")
