"""Tests of the fields of the experiment form."""
from types import SimpleNamespace

import pytest

from ccfatigue.models.database import Experiment
from ccfatigue.upload.vocabulary.experiment_fields import (
    ALWAYS_REQUIRED_KEYS,
    EXPERIMENT_FIELDS,
    EXPERIMENT_FIELDS_BY_KEY,
    get_field_dimension,
    get_raw_value,
    get_required_experiment_field_keys,
    get_visible_experiment_field_keys,
    is_aggregated,
    is_fracture_test,
)
from ccfatigue.upload.vocabulary.unit_catalog import UNITS_BY_DIMENSION

FATIGUE = {
    "fa_experiment_type",
    "fatigue_loading_type_flt",
    "flt_add_info",
    "fatigue_r_ratio",
    "fatigue_frequency",
}
FATIGUE_REQUIRED = {"fa_experiment_type", "fatigue_loading_type_flt", "fatigue_r_ratio"}
FRACTURE = {"fracture_mode_fm", "fm_add_info"}
OTHER_TEST = {"ot_experiment_type", "ot_add_info"}
FIBER = {
    "material_type_fiber_material",
    "material_type_fiber_form",
    "material_type_area_density",
}
GLUE = {
    "glue",
    "glue_curing_time",
    "glue_curing_temperature",
    "glue_curing_pressure",
}
LAMINATE = {
    "laminates_and_assemblies_stacking_sequence",
    "laminates_and_assemblies_fiber_volume_ratio",
}
POLYMER = {"other_polymers_add_info"}


def test_the_fields_are_the_columns_of_the_database():
    columns = {column.name for column in Experiment.__table__.columns}
    # The database keeps the first and the last name together.
    columns -= {"id", "researcher"}
    columns |= {"researcher_first_name", "researcher_last_name"}
    # It is in the table submission, because an experiment is public.
    columns.add("uploader_email")
    assert set(EXPERIMENT_FIELDS_BY_KEY) == columns
    assert len(EXPERIMENT_FIELDS_BY_KEY) == len(EXPERIMENT_FIELDS)


def test_each_field_is_complete():
    for field in EXPERIMENT_FIELDS:
        assert field.help_text, field.key
        assert field.dimension is None or field.dimension in UNITS_BY_DIMENSION
        assert (field.value_type == "choice") == (field.options is not None)


@pytest.mark.parametrize(
    "answer, expected",
    [("   ", None), ([], None), (None, None), (" x ", "x"), (False, False), (0, 0)],
)
def test_an_empty_answer_is_no_answer(answer, expected):
    assert get_raw_value({"a": answer}, "a") == expected
    # The drafts keep the answer in an object.
    assert get_raw_value({"a": SimpleNamespace(value=answer)}, "a") == expected
    assert get_raw_value({}, "a") is None


@pytest.mark.parametrize(
    "values, hidden",
    [
        (
            {"experiment_type": "FA", "fa_experiment_type": "tensile"},
            {"qs_experiment_type"} | OTHER_TEST | FRACTURE,
        ),
        (
            {"experiment_type": "FA", "fa_experiment_type": "fracture"},
            {"qs_experiment_type", "data_level"} | OTHER_TEST,
        ),
        # The R ratio of each specimen is in the file.
        (
            {"experiment_type": "FA", "data_level": "aggregated"},
            {"qs_experiment_type", "fatigue_r_ratio"} | OTHER_TEST | FRACTURE,
        ),
        (
            {"experiment_type": "QS", "qs_experiment_type": "tensile"},
            FATIGUE | OTHER_TEST | FRACTURE,
        ),
        (
            {"experiment_type": "QS", "qs_experiment_type": "fracture"},
            {"data_level"} | FATIGUE | OTHER_TEST,
        ),
        (
            {"experiment_type": "OT", "ot_experiment_type": "DMA"},
            {"qs_experiment_type", "data_level"} | FATIGUE | FRACTURE,
        ),
    ],
)
def test_fields_shown_for_each_kind_of_test(values, hidden):
    visible = get_visible_experiment_field_keys({**values, "material_tested": "?"})
    hidden_by_material = GLUE | LAMINATE | POLYMER
    assert set(EXPERIMENT_FIELDS_BY_KEY) - visible == hidden | hidden_by_material


@pytest.mark.parametrize(
    "material, shown",
    [
        ("Laminates", FIBER | LAMINATE),
        ("Bulk adhesives", set()),
        ("Adhesive joints", FIBER | LAMINATE | GLUE),
        ("Other polymers", FIBER | POLYMER),
        (None, FIBER),
    ],
)
def test_fields_shown_for_each_material(material, shown):
    visible = get_visible_experiment_field_keys({"material_tested": material})
    assert visible & (FIBER | LAMINATE | GLUE | POLYMER) == shown


@pytest.mark.parametrize(
    "values, required",
    [
        ({}, set()),
        # A fatigue test needs a frequency or a loading rate.
        (
            {"experiment_type": "FA"},
            FATIGUE_REQUIRED | {"fatigue_frequency", "loading_rate"},
        ),
        (
            {"experiment_type": "FA", "fatigue_frequency": 5},
            FATIGUE_REQUIRED | {"fatigue_frequency"},
        ),
        (
            {"experiment_type": "FA", "loading_rate": 2},
            FATIGUE_REQUIRED | {"loading_rate"},
        ),
        (
            {"experiment_type": "FA", "loading_rate": 2, "fatigue_frequency": 5},
            FATIGUE_REQUIRED,
        ),
        (
            {"experiment_type": "FA", "loading_rate": 2, "data_level": "aggregated"},
            (FATIGUE_REQUIRED | {"loading_rate"}) - {"fatigue_r_ratio"},
        ),
        (
            {"experiment_type": "QS", "qs_experiment_type": "fracture"},
            {"qs_experiment_type", "fracture_mode_fm"},
        ),
        # An answer "Other" must be described.
        (
            {"experiment_type": "OT", "ot_experiment_type": "DMA"},
            {"ot_experiment_type"},
        ),
        ({"experiment_type": "OT", "ot_experiment_type": "Other"}, OTHER_TEST),
        ({"material_tested": "Other polymers"}, POLYMER),
    ],
)
def test_required_fields(values, required):
    assert get_required_experiment_field_keys(values) == ALWAYS_REQUIRED_KEYS | required


def test_other_loading_type_must_be_described():
    values = {"experiment_type": "FA", "fatigue_loading_type_flt": "Other"}
    assert "flt_add_info" in get_required_experiment_field_keys(values)


def test_an_old_hidden_answer_does_not_count():
    """The user chose a fatigue fracture test, then changed to quasi-static."""
    values = {
        "experiment_type": "QS",
        "fa_experiment_type": "fracture",
        "qs_experiment_type": "tensile",
    }
    assert not is_fracture_test(values)


@pytest.mark.parametrize(
    "changes, expected",
    [
        ({}, True),
        ({"data_level": "measurements"}, False),
        ({"data_level": None}, False),
        # The old answer of a field that is now hidden.
        ({"fa_experiment_type": "fracture"}, False),
        ({"experiment_type": "QS"}, True),
        ({"experiment_type": "QS", "qs_experiment_type": "fracture"}, False),
        ({"experiment_type": "OT"}, False),
    ],
)
def test_aggregated_data_are_only_for_tests_without_fracture(changes, expected):
    values = {"experiment_type": "FA", "data_level": "aggregated", **changes}
    assert is_aggregated(values) is expected


@pytest.mark.parametrize(
    "control_mode, dimension",
    [
        ("Load Controlled", "force_rate"),
        ("Displacement Controlled", "displacement_rate"),
        ("Strain controlled", "strain_rate"),
        (None, None),
    ],
)
def test_unit_of_the_loading_rate(control_mode, dimension):
    field = EXPERIMENT_FIELDS_BY_KEY["loading_rate"]
    assert get_field_dimension(field, {"control_mode": control_mode}) == dimension
