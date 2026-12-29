"""add the values of aggregated quasi-static data

Revision ID: e6a1c4f8b235
Revises: d5f9b3e7a124
Create Date: 2026-12-29 10:00:00.000000

"""
import sqlalchemy as sa

from alembic import op

# revision identifiers, used by Alembic.
revision = "e6a1c4f8b235"
down_revision = "d5f9b3e7a124"
branch_labels = None
depends_on = None

COLUMNS = ("strength", "failure_strain", "young_modulus", "poisson_ratio", "toughness")


def upgrade() -> None:
    # A publication rarely gives all of them, so each one can be empty.
    for name in COLUMNS:
        op.add_column("test", sa.Column(name, sa.Float(), nullable=True))


def downgrade() -> None:
    for name in reversed(COLUMNS):
        op.drop_column("test", name)
