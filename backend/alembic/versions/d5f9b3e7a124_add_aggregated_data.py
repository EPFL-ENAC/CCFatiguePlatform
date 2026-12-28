"""add aggregated data

Revision ID: d5f9b3e7a124
Revises: c4e8a2d6f013
Create Date: 2026-12-28 10:00:00.000000

"""
import sqlalchemy as sa

from alembic import op

# revision identifiers, used by Alembic.
revision = "d5f9b3e7a124"
down_revision = "c4e8a2d6f013"
branch_labels = None
depends_on = None

data_level = sa.Enum("measurements", "aggregated", name="data_level")


def upgrade() -> None:
    data_level.create(op.get_bind())
    # The existing experiments all have measurements.
    op.add_column(
        "experiment",
        sa.Column(
            "data_level", data_level, server_default="measurements", nullable=False
        ),
    )
    op.add_column("test", sa.Column("stress_ratio", sa.Float(), nullable=True))
    op.add_column("test", sa.Column("maximum_stress", sa.Float(), nullable=True))


def downgrade() -> None:
    op.drop_column("test", "maximum_stress")
    op.drop_column("test", "stress_ratio")
    op.drop_column("experiment", "data_level")
    data_level.drop(op.get_bind())
