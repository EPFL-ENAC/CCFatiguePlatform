"""
Columns of a file of aggregated data: one row for each specimen, with its final values.

Fatigue and quasi-static tests have their own list. The names for fatigue are those of
the AGG format, so the S-N curve tools read the same files.
"""
from ccfatigue.upload.vocabulary.column_list import ColumnDefinition, ColumnList
from ccfatigue.upload.vocabulary.experiment_fields import get_raw_value

REQUIRED_KEYS = ("stress_ratio", "stress_max", "cycles_to_failure")

AGGREGATED_FATIGUE_COLUMNS = ColumnList(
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

# The keys are the columns of the table test.
_QUASI_STATIC_COLUMNS = (
    ColumnDefinition(
        "strength",
        "Strength",
        "Largest stress that the specimen can carry.",
        "stress",
        (
            "strength",
            "ultimate strength",
            "tensile strength",
            "ultimate tensile strength",
            "uts",
            "compressive strength",
            "shear strength",
            "flexural strength",
            "bending strength",
            "failure stress",
            "stress at failure",
            "max stress",
            "maximum stress",
            "stress_max",
            "sigma_max",
            "σ_max",
        ),
    ),
    ColumnDefinition(
        "failure_strain",
        "Failure strain",
        "Strain when the specimen breaks.",
        "strain",
        (
            "failure_strain",
            "strain at failure",
            "strain to failure",
            "strain at break",
            "elongation at break",
            "ultimate strain",
            "max strain",
            "maximum strain",
            "epsilon_f",
            "ε_f",
        ),
    ),
    ColumnDefinition(
        "young_modulus",
        "Young's modulus",
        "Slope at the start of the stress-strain curve. For a shear test, it is the "
        "shear modulus.",
        "modulus",
        (
            "young_modulus",
            "young's modulus",
            "e",
            "e modulus",
            "modulus",
            "elastic modulus",
            "modulus of elasticity",
            "tensile modulus",
            "compressive modulus",
            "shear modulus",
            "flexural modulus",
            "bending modulus",
        ),
    ),
    ColumnDefinition(
        "poisson_ratio",
        "Poisson's ratio",
        "Transverse strain divided by axial strain, with the opposite sign.",
        "no_unit",
        ("poisson_ratio", "poisson's ratio", "poisson", "nu", "ν"),
    ),
    ColumnDefinition(
        "toughness",
        "Toughness",
        "Area under the stress-strain curve. It is not the fracture toughness.",
        "energy_density",
        (
            "toughness",
            "tensile toughness",
            "modulus of toughness",
            "strain energy density",
        ),
    ),
)

AGGREGATED_QUASI_STATIC_COLUMNS = ColumnList(
    columns=_QUASI_STATIC_COLUMNS,
    # A publication rarely gives all the values: one for each specimen is enough.
    get_required_groups=lambda _answers: [{c.key for c in _QUASI_STATIC_COLUMNS}],
    can_mix_required_columns=True,
)


def get_aggregated_columns(experiment_answers: dict) -> ColumnList:
    """Return the columns for this type of experiment."""
    if get_raw_value(experiment_answers, "experiment_type") == "QS":
        return AGGREGATED_QUASI_STATIC_COLUMNS
    return AGGREGATED_FATIGUE_COLUMNS
