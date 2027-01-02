"""Merge the skipped paths of the ZIP sync state with the bigint ids.

Revision ID: 9d3f6b2a8c15
Revises: 7c41b0e5d9f2, 4b2e1ac5e349
"""

revision = "9d3f6b2a8c15"
down_revision = ("7c41b0e5d9f2", "4b2e1ac5e349")


def upgrade():
    """Nothing to do: both branches have their own changes."""


def downgrade():
    """Nothing to do: both branches have their own changes."""
