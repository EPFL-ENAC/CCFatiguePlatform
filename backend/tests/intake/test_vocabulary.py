"""Tests of what the upload page receives."""
import json

from ccfatigue.intake.vocabulary import build_vocabulary_payload


def test_the_vocabulary_can_be_sent_as_json():
    payload = json.loads(json.dumps(build_vocabulary_payload()))

    fields = {field["key"]: field for field in payload["experiment_fields"]}
    # The value that we store is not always the text that we show.
    assert {"value": "Strain controlled", "label": "Strain Controlled"} in fields[
        "control_mode"
    ]["options"]
    assert payload["specimen_fields"][0]["key"] == "specimen_name"
    assert payload["measurement_columns"][0]["key"] == "Load"
    # The unit that we store comes first.
    assert payload["units_by_dimension"]["force"][0]["symbol"] == "N"
