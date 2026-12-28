"""
Turn a complete upload into a dataset, that stays hidden until an admin approves it.
"""
import json
import logging
from pathlib import PureWindowsPath

from sqlalchemy.orm import Session

from ccfatigue.experiment.processing import process_experiment
from ccfatigue.models.database import Experiment, MeasuringPoint, Submission, Test
from ccfatigue.services.dataset_storage import (
    store_dataset,
    store_measurements,
    store_original,
)
from ccfatigue.upload.drafts.draft_models import Draft, SpecimenDraft
from ccfatigue.upload.findings import CheckReport
from ccfatigue.upload.normalizing.form_values import (
    get_experiment_values,
    get_specimen_values,
    parse_date,
)
from ccfatigue.upload.normalizing.prepared_table import TABLE_CACHE, LoadedFile
from ccfatigue.upload.normalizing.table_normalizer import NormalizedTable
from ccfatigue.upload.vocabulary.measurement_columns import MEASUREMENT_COLUMNS

logger = logging.getLogger(__name__)


def store_submission(
    session: Session, draft: Draft, files: dict[str, LoadedFile], report: CheckReport
) -> Submission:
    """
    Store a draft that has no error. `files` gives the file of each specimen id.

    If the results cannot be calculated, the dataset is kept with the status "failed",
    so that an admin can look at the problem.
    """
    values = get_experiment_values(draft.experiment_values)
    submission = Submission(
        status="waiting for approval",
        uploader_email=values.pop("uploader_email"),
        check_report=json.loads(report.json()),
        corrections=_list_corrections(draft, report),
    )
    names = values.pop("researcher_first_name"), values.pop("researcher_last_name")
    experiment = Experiment(
        **values,
        researcher=" ".join(names),
        tests=[
            _make_test(number, specimen, draft.experiment_values)
            for number, specimen in enumerate(draft.specimens, start=1)
        ],
    )
    with store_dataset(session, submission, experiment):
        for test, specimen in zip(experiment.tests, draft.specimens):
            file = files[specimen.specimen_id]
            # The name comes from the user: keep only its last part.
            name = PureWindowsPath(file.original_filename).name
            content = file.read_content()
            number = test.sequential_number
            store_original(session, submission.id, test.id, number, name, content)
            # One table at a time, because all of them could fill the memory.
            prepared = TABLE_CACHE.get(file, specimen, MEASUREMENT_COLUMNS)
            measurements = to_csv(prepared.table)
            store_measurements(session, submission.id, test.id, name, measurements)
        try:
            # After an error, only the results are cancelled.
            with session.begin_nested():
                process_experiment(session, experiment)
        except Exception:
            logger.exception("Submission %s: no results", submission.id)
            submission.status = "failed"
    return submission


def _make_test(number: int, specimen: SpecimenDraft, experiment_answers: dict) -> Test:
    """Create the row of a specimen from its form."""
    values = get_specimen_values(specimen.field_values, experiment_answers)
    points = values.pop("measuring_points", [])
    if "test_date" in values:
        values["test_date"] = parse_date(values["test_date"])
    return Test(
        **values,
        sequential_number=number,
        measuring_points=[
            MeasuringPoint(measuring_point_id=index, x_coordinate=x, y_coordinate=y)
            for index, (x, y) in enumerate(points, start=1)
        ],
    )


def to_csv(table: NormalizedTable) -> bytes:
    """Write the columns that we know, corrected and in the units that we store."""
    values = table.values.copy()
    for key, column in table.columns.items():
        if column.concept.is_integer:
            # 200 and not 200.0. This type also accepts empty cells.
            values[key] = values[key].astype("Int64")
    return values.to_csv(index=False, lineterminator="\n").encode()


def _list_corrections(draft: Draft, report: CheckReport) -> list[dict]:
    """List what the user corrected in each file, for the admin."""
    return [
        {
            "sequential_number": number,
            "columns": [
                column.dict() for column in summary.columns if column.source == "user"
            ],
            "cells": [edit.dict(exclude={"edited_at"}) for edit in specimen.cell_edits],
        }
        for number, (specimen, summary) in enumerate(
            zip(draft.specimens, report.specimens), start=1
        )
        if specimen.cell_edits or specimen.column_overrides
    ]
