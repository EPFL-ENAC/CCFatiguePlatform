"""Tests of the fields of the specimen form."""
import pytest

from ccfatigue.models.database import Test as SpecimenTable
from ccfatigue.upload.vocabulary.specimen_fields import (
    SPECIMEN_FIELDS,
    SPECIMEN_FIELDS_BY_KEY,
    get_required_specimen_field_keys,
    get_visible_specimen_field_keys,
)
from ccfatigue.upload.vocabulary.unit_catalog import UNITS_BY_DIMENSION

FATIGUE = {"number_of_cycles", "maximum_load", "run_out"}
FRACTURE = {"initial_crack_length", "t", "l_prime"}


def test_the_fields_are_the_columns_of_the_database():
    columns = {column.name for column in SpecimenTable.__table__.columns}
    # We fill these columns ourselves.
    columns -= {"id", "experiment_id", "sequential_number"}
    # These come from the file of aggregated data.
    columns -= {"stress_ratio", "maximum_stress"}
    columns -= {"strength", "failure_strain", "young_modulus"}
    columns -= {"poisson_ratio", "toughness"}
    # The measuring points have their own table.
    assert set(SPECIMEN_FIELDS_BY_KEY) - {"measuring_points"} == columns
    assert len(SPECIMEN_FIELDS_BY_KEY) == len(SPECIMEN_FIELDS)


def test_each_field_is_complete():
    for field in SPECIMEN_FIELDS:
        assert field.help_text, field.key
        assert field.dimension is None or field.dimension in UNITS_BY_DIMENSION


@pytest.mark.parametrize(
    "experiment_type, test_type, hidden, required",
    [
        ("FA", "tensile", FRACTURE, FATIGUE),
        ("FA", "fracture", set(), FATIGUE | {"initial_crack_length"}),
        ("QS", "tensile", FATIGUE | FRACTURE, set()),
        ("QS", "fracture", FATIGUE, {"initial_crack_length"}),
        ("OT", "DMA", FATIGUE | FRACTURE, set()),
    ],
)
def test_fields_of_each_kind_of_test(experiment_type, test_type, hidden, required):
    values = {
        "experiment_type": experiment_type,
        f"{experiment_type}_experiment_type".lower(): test_type,
    }
    visible = get_visible_specimen_field_keys(values)
    assert set(SPECIMEN_FIELDS_BY_KEY) - visible == hidden
    always = {"specimen_name", "width", "thickness"}
    assert get_required_specimen_field_keys(values) == always | required
