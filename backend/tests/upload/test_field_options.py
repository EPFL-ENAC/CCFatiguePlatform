"""Tests of the answers of the dropdown fields."""
import pytest

from ccfatigue.models.database import Experiment
from ccfatigue.upload.vocabulary.experiment_fields import EXPERIMENT_FIELDS
from ccfatigue.upload.vocabulary.field_options import Option, get_database_options

CHOICE_FIELDS = [field for field in EXPERIMENT_FIELDS if field.options]


@pytest.mark.parametrize("field", CHOICE_FIELDS, ids=lambda field: field.key)
def test_the_options_are_those_of_the_database(field):
    values = [option.value for option in field.options]
    assert len(set(values)) == len(values)
    # Some columns accept any text: they have no list of values.
    accepted = getattr(Experiment.__table__.columns[field.key].type, "enums", values)
    assert values == accepted


def test_a_value_without_label_shows_itself():
    options = get_database_options("fatigue_loading_type_flt", CA="Constant")
    assert options[0] == Option("CA", "Constant")
    assert options[1] == Option("VA", "VA")
