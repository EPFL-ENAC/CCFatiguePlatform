"""add submission and result tables

Revision ID: b7d3f1a94c26
Revises: e0c0f0f3af64
Create Date: 2026-12-23 09:30:00.000000

"""
import sqlalchemy as sa

from alembic import op

# revision identifiers, used by Alembic.
revision = "b7d3f1a94c26"
down_revision = "e0c0f0f3af64"
branch_labels = None
depends_on = None


def rename_measuring_point(old: str, new: str) -> None:
    """Rename the table and the objects that PostgreSQL named after it."""
    op.rename_table(old, new)
    op.execute(f"ALTER SEQUENCE {old}_id_seq RENAME TO {new}_id_seq")
    for suffix in ("pkey", "test_id_fkey"):
        op.execute(
            f"ALTER TABLE {new} RENAME CONSTRAINT {old}_{suffix} TO {new}_{suffix}"
        )


def upgrade() -> None:
    # An old migration forgot these two choices.
    op.execute("ALTER TYPE experiment_type ADD VALUE IF NOT EXISTS 'OT'")
    op.execute("ALTER TYPE control_mode ADD VALUE IF NOT EXISTS 'Strain controlled'")

    rename_measuring_point("test_measuring_point", "measuring_point")
    op.add_column("test", sa.Column("test_date", sa.Date(), nullable=True))

    op.create_table(
        "user_account",
        sa.Column("id", sa.Integer(), nullable=False),
        sa.Column("email", sa.String(), nullable=False),
        sa.Column("name", sa.String(), nullable=True),
        sa.Column("role", sa.Enum("admin", name="user_role"), nullable=False),
        sa.Column(
            "created_at",
            sa.DateTime(timezone=True),
            server_default=sa.func.now(),
            nullable=False,
        ),
        sa.PrimaryKeyConstraint("id"),
        sa.UniqueConstraint("email"),
    )

    op.create_table(
        "submission",
        sa.Column("id", sa.Integer(), nullable=False),
        sa.Column(
            "status",
            sa.Enum(
                "checking",
                "failed",
                "waiting for approval",
                "approved",
                "rejected",
                "hidden",
                name="submission_status",
            ),
            nullable=False,
        ),
        sa.Column("uploader_email", sa.String(), nullable=True),
        sa.Column("check_report", sa.JSON(), nullable=True),
        sa.Column("corrections", sa.JSON(), nullable=True),
        sa.Column(
            "created_at",
            sa.DateTime(timezone=True),
            server_default=sa.func.now(),
            nullable=False,
        ),
        sa.Column("reviewed_at", sa.DateTime(timezone=True), nullable=True),
        sa.Column("reviewed_by", sa.Integer(), nullable=True),
        sa.Column("rejection_reason", sa.String(), nullable=True),
        sa.Column("experiment_id", sa.Integer(), nullable=True),
        sa.ForeignKeyConstraint(["reviewed_by"], ["user_account.id"]),
        sa.ForeignKeyConstraint(["experiment_id"], ["experiment.id"]),
        sa.PrimaryKeyConstraint("id"),
        sa.UniqueConstraint("experiment_id"),
    )

    op.create_table(
        "test_result",
        sa.Column("id", sa.Integer(), nullable=False),
        sa.Column("test_id", sa.Integer(), nullable=False),
        sa.Column("code_version", sa.String(), nullable=False),
        sa.Column("calculated_at", sa.DateTime(timezone=True), nullable=False),
        # Fatigue
        sa.Column("n_fail", sa.Integer(), nullable=True),
        sa.Column("stress_at_failure", sa.Float(), nullable=True),
        sa.Column("strain_at_failure", sa.Float(), nullable=True),
        sa.Column("total_dissipated_energy", sa.Float(), nullable=True),
        sa.Column("warning_messages", sa.Boolean(), nullable=True),
        # Fatigue with fracture
        sa.Column("c_paris_mbt", sa.Float(), nullable=True),
        sa.Column("c_paris_mcc", sa.Float(), nullable=True),
        sa.Column("c_paris_ecm", sa.Float(), nullable=True),
        sa.Column("m_paris_mbt", sa.Float(), nullable=True),
        sa.Column("m_paris_mcc", sa.Float(), nullable=True),
        sa.Column("m_paris_ecm", sa.Float(), nullable=True),
        sa.Column("g_th_mbt", sa.Float(), nullable=True),
        sa.Column("g_th_mcc", sa.Float(), nullable=True),
        sa.Column("g_th_ecm", sa.Float(), nullable=True),
        # Quasi-static
        sa.Column("toughness", sa.Float(), nullable=True),
        sa.Column("young_modulus", sa.Float(), nullable=True),
        sa.Column("poisson_ratio", sa.Float(), nullable=True),
        # Quasi-static with fracture
        sa.Column("g_init_mbt", sa.Float(), nullable=True),
        sa.Column("g_init_mcc", sa.Float(), nullable=True),
        sa.Column("g_init_ecm", sa.Float(), nullable=True),
        sa.Column("bridging_length_mbt", sa.Float(), nullable=True),
        sa.Column("bridging_length_mcc", sa.Float(), nullable=True),
        sa.Column("bridging_length_ecm", sa.Float(), nullable=True),
        sa.Column("g_plateau_mbt", sa.Float(), nullable=True),
        sa.Column("g_plateau_mcc", sa.Float(), nullable=True),
        sa.Column("g_plateau_ecm", sa.Float(), nullable=True),
        sa.ForeignKeyConstraint(["test_id"], ["test.id"]),
        sa.PrimaryKeyConstraint("id"),
        sa.UniqueConstraint("test_id"),
    )

    op.create_table(
        "data_file",
        sa.Column("id", sa.Integer(), nullable=False),
        sa.Column("submission_id", sa.Integer(), nullable=False),
        sa.Column("test_id", sa.Integer(), nullable=True),
        sa.Column(
            "kind",
            sa.Enum("original upload", "measurements", "curves", name="data_file_kind"),
            nullable=False,
        ),
        sa.Column("path", sa.String(), nullable=False),
        sa.Column("original_name", sa.String(), nullable=True),
        sa.Column(
            "created_at",
            sa.DateTime(timezone=True),
            server_default=sa.func.now(),
            nullable=False,
        ),
        sa.ForeignKeyConstraint(["submission_id"], ["submission.id"]),
        sa.ForeignKeyConstraint(["test_id"], ["test.id"]),
        sa.PrimaryKeyConstraint("id"),
        sa.UniqueConstraint("path"),
    )


def downgrade() -> None:
    for table in ("data_file", "test_result", "submission", "user_account"):
        op.drop_table(table)
    for enum in ("data_file_kind", "submission_status", "user_role"):
        op.execute(f"DROP TYPE {enum}")

    op.drop_column("test", "test_date")
    rename_measuring_point("measuring_point", "test_measuring_point")

    # PostgreSQL cannot remove a choice: 'OT' and 'Strain controlled' stay.
