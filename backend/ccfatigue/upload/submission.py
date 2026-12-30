"""
Turn a complete upload into a dataset, that stays hidden until an admin approves it.
"""
import json
import logging
import math
from pathlib import PureWindowsPath

from sqlalchemy.orm import Session

from ccfatigue.experiment.processing import process_experiment
from ccfatigue.models.database import Experiment, MeasuringPoint, Submission, Test
from ccfatigue.services.dataset_storage import (
    store_dataset,
    store_measurements,
    store_original,
)
from ccfatigue.upload.checks.check_runner import get_specimens
from ccfatigue.upload.drafts.draft_models import Draft, SpecimenDraft
from ccfatigue.upload.findings import CheckReport
from ccfatigue.upload.normalizing.form_values import (
    get_experiment_values,
    get_specimen_values,
    parse_date,
)
from ccfatigue.upload.normalizing.prepared_table import (
    TABLE_CACHE,
    LoadedFile,
    get_column_list,
)
from ccfatigue.upload.normalizing.table_normalizer import NormalizedTable
from ccfatigue.upload.vocabulary.experiment_fields import is_aggregated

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
    experiment = Experiment(**values, researcher=" ".join(names))
    if is_aggregated(draft.experiment_values):
        file = files[draft.aggregated_file.specimen_id]
        table = _get_table(file, draft.aggregated_file, draft.experiment_values)
        experiment.tests = (
            _make_quasi_static_tests(table)
            if experiment.experiment_type == "QS"
            else _make_fatigue_tests(table)
        )
        r_ratios = {test.stress_ratio for test in experiment.tests}
        # The experiment has an R ratio only if it is the same for all the specimens.
        experiment.fatigue_r_ratio = r_ratios.pop() if len(r_ratios) == 1 else None
    else:
        experiment.tests = [
            _make_test(number, specimen, draft.experiment_values)
            for number, specimen in enumerate(draft.specimens, start=1)
        ]
    with store_dataset(session, submission, experiment):
        _store_files(session, submission.id, experiment, draft, files)
        try:
            # After an error, only the results are cancelled.
            with session.begin_nested():
                process_experiment(session, experiment)
        except Exception:
            logger.exception("Submission %s: no results", submission.id)
            submission.status = "failed"
    return submission


def _get_table(
    file: LoadedFile, specimen: SpecimenDraft, experiment_answers: dict
) -> NormalizedTable:
    """Read a file, with the corrections of the user."""
    column_list = get_column_list(specimen, experiment_answers)
    return TABLE_CACHE.get(file, specimen, column_list).table


def _store_files(
    session: Session,
    submission_id: int,
    experiment: Experiment,
    draft: Draft,
    files: dict[str, LoadedFile],
) -> None:
    """Store each file as it was sent, and the clean measurements."""
    for number, specimen in enumerate(get_specimens(draft), start=1):
        file = files[specimen.specimen_id]
        # The name comes from the user: keep only its last part.
        name = PureWindowsPath(file.original_filename).name
        content = file.read_content()
        if specimen.is_aggregated:
            # The values are already in the table test.
            store_original(session, submission_id, None, 0, name, content)
            continue
        test_id = experiment.tests[number - 1].id
        store_original(session, submission_id, test_id, number, name, content)
        # One table at a time, because all of them could fill the memory.
        measurements = to_csv(_get_table(file, specimen, draft.experiment_values))
        store_measurements(session, submission_id, test_id, name, measurements)


def _make_quasi_static_tests(table: NormalizedTable) -> list[Test]:
    """Create one specimen for each row of an aggregated quasi-static file."""
    return [
        Test(
            sequential_number=number,
            # The columns have the same names in the database. An empty cell is not
            # a number, and the database keeps it empty.
            **{key: value for key, value in row.items() if not math.isnan(value)},
        )
        for number, row in enumerate(table.values.to_dict("records"), start=1)
    ]


def _make_fatigue_tests(table: NormalizedTable) -> list[Test]:
    """Create one specimen for each row of an aggregated fatigue file."""
    values = table.values
    # Without this column, or in an empty cell, the specimen broke.
    run_outs = values["run_out"].eq(1) if "run_out" in values else [False] * len(values)
    return [
        Test(
            sequential_number=number,
            stress_ratio=ratio,
            maximum_stress=stress,
            number_of_cycles=int(cycles),
            run_out=bool(run_out),
        )
        for number, (ratio, stress, cycles, run_out) in enumerate(
            zip(
                values["stress_ratio"],
                values["stress_max"],
                values["cycles_to_failure"],
                run_outs,
            ),
            start=1,
        )
    ]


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
            zip(get_specimens(draft), report.specimens), start=1
        )
        if specimen.cell_edits or specimen.column_overrides
    ]
