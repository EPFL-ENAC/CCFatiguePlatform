"""
Columns of a file of aggregated data: one row for each specimen, with its final values.

The names are those of the AGG format, so the S-N curve tools read the same files.
"""
from ccfatigue.upload.vocabulary.column_list import ColumnDefinition, ColumnList

REQUIRED_KEYS = ("stress_ratio", "stress_max", "cycles_to_failure")

AGGREGATED_COLUMNS = ColumnList(
    columns=(
        ColumnDefinition(
            "stress_ratio",
            "R ratio",
            "Minimum stress divided by maximum stress.",
            "no_unit",
            ("stress_ratio", "r", "r ratio", "load ratio"),
        ),
        ColumnDefinition(
            "stress_max",
            "Maximum stress",
            "Largest stress of a cycle, without sign.",
            "stress",
            (
                "stress_max",
                "max stress",
                "maximum stress",
                "sigma_max",
                "σ_max",
                "s_max",
            ),
            # The files of the AGG format have no units.
            is_unit_optional=True,
        ),
        ColumnDefinition(
            "cycles_to_failure",
            "Cycles to failure",
            "Number of cycles until the specimen breaks, or until the test stops.",
            "count",
            (
                "cycles_to_failure",
                "number of cycles to failure",
                "n",
                "nf",
                "n_cycles",
                "cycles",
                "number of cycles",
                "fatigue life",
            ),
            is_integer=True,
            minimum_value=1.0,
        ),
        ColumnDefinition(
            "run_out",
            "Run-out",
            "Yes if the test stopped before the specimen broke. Empty means no.",
            "no_unit",
            ("run_out",),
            is_boolean=True,
        ),
    ),
    get_required_groups=lambda _answers: [{key} for key in REQUIRED_KEYS],
    ignored_names=("stress_cluster_number", "residual_strength"),
    ignored_reason="only the S-N curve tools need it",
)
