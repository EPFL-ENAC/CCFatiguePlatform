"""
Vocabulary: the fields, options, columns and units, each written only once.

The upload page receives them from the backend, so it has no list of its own.
"""
from dataclasses import asdict

from ccfatigue.upload.vocabulary.aggregated_columns import (
    AGGREGATED_FATIGUE_COLUMNS,
    AGGREGATED_QUASI_STATIC_COLUMNS,
)
from ccfatigue.upload.vocabulary.experiment_fields import EXPERIMENT_FIELDS
from ccfatigue.upload.vocabulary.measurement_columns import MEASUREMENT_COLUMNS
from ccfatigue.upload.vocabulary.specimen_fields import SPECIMEN_FIELDS
from ccfatigue.upload.vocabulary.unit_catalog import UNITS_BY_DIMENSION


def build_vocabulary_payload() -> dict:
    """Return what the upload page needs, ready to be sent as JSON."""
    return {
        "experiment_fields": [asdict(field) for field in EXPERIMENT_FIELDS],
        "specimen_fields": [asdict(field) for field in SPECIMEN_FIELDS],
        "measurement_columns": [
            asdict(column) for column in MEASUREMENT_COLUMNS.columns
        ],
        "aggregated_fatigue_columns": [
            asdict(column) for column in AGGREGATED_FATIGUE_COLUMNS.columns
        ],
        "aggregated_quasi_static_columns": [
            asdict(column) for column in AGGREGATED_QUASI_STATIC_COLUMNS.columns
        ],
        # The unit that we store comes first.
        "units_by_dimension": {
            dimension: [asdict(unit) for unit in units]
            for dimension, units in UNITS_BY_DIMENSION.items()
        },
    }
