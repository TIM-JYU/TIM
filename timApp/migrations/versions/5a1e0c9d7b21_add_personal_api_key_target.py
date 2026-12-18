"""Give personal API keys a target, such as the folder of a ZIP transfer key.

Keys made before this have an empty target and work nowhere; their owners
make new keys for a folder.

Revision ID: 5a1e0c9d7b21
Revises: 652039175ad3
"""

from alembic import op
import sqlalchemy as sa

revision = "5a1e0c9d7b21"
down_revision = "652039175ad3"


def upgrade():
    """Add the target of keys; existing keys get an empty one."""
    op.add_column(
        "personal_api_key",
        sa.Column("target", sa.String(1024), nullable=False, server_default=""),
    )
    op.alter_column("personal_api_key", "target", server_default=None)


def downgrade():
    """Remove the target of keys."""
    op.drop_column("personal_api_key", "target")
