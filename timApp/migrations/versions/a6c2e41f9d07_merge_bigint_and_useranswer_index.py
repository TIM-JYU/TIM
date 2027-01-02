"""Merge the bigint ids with the index useranswer (user_id, answer_id).

Revision ID: a6c2e41f9d07
Revises: 9d3f6b2a8c15, 8094acc14671
"""

revision = "a6c2e41f9d07"
down_revision = ("9d3f6b2a8c15", "8094acc14671")


def upgrade() -> None:
    """Nothing to do: both branches have their own changes."""


def downgrade() -> None:
    """Nothing to do: both branches have their own changes."""
