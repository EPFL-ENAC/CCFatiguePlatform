"""
Import the datasets of the Data folder, once.

They were prepared before the upload on the website existed. Each one gets an
approved submission, and its results are calculated. A dataset that is already
imported is skipped, so the command can be run again without creating duplicates.

Run it from the backend folder:

    python -m ccfatigue.import_datasets
"""
import json
import re
from pathlib import Path
from typing import Dict, List, Optional

import pandas as pd
from sqlalchemy.orm import Session

from ccfatigue.config import settings
from ccfatigue.experiment.processing import process_experiment
from ccfatigue.models.database import (
    DataFile,
    Experiment,
    MeasuringPoint,
    Submission,
    Test,
)
from ccfatigue.services import database
from ccfatigue.services.dataset_storage import (
    store_dataset,
    store_measurements,
    store_original,
)
from init_db import upgrade_database

# Columns of the table test that have the same name in tests.csv, with spaces.
TEST_COLUMNS = [
    "sequential_number",
    "specimen_name",
    "number_of_cycles",
    "maximum_load",
    "length",
    "width",
    "thickness",
    "initial_crack_length",
    "t",
    "temperature",
    "humidity",
    "subset_size",
    "step_size",
]


def import_datasets(session: Session) -> List[str]:
    """Import the datasets that are not imported yet, and return their names."""
    imported = []
    for folder in sorted(Path(settings.data_path, "preprocessed").glob("TST_*")):
        if not is_imported(session, folder.name):
            import_dataset(session, folder)
            imported.append(folder.name)
    return imported


def is_imported(session: Session, name: str) -> bool:
    """Tell if a dataset is already imported, from the names of its files."""
    files = session.query(DataFile).filter(
        DataFile.original_name.startswith(f"{name}/", autoescape=True)
    )
    return files.first() is not None


def import_dataset(session: Session, folder: Path) -> None:
    """Import one dataset completely, or not at all."""
    submission = Submission(status="approved")
    values = read_experiment(folder)
    experiment = find_old_experiment(session, values)
    if experiment is None:
        experiment = Experiment(**values, tests=read_tests(folder))
    with store_dataset(session, submission, experiment):
        store_files(session, folder, submission.id, experiment.tests)
        process_experiment(session, experiment)


def find_old_experiment(session: Session, values: Dict) -> Optional[Experiment]:
    """
    Find the same experiment, added before the submissions existed.

    It is reused, so its address on the website does not change.
    """
    has_submission = (
        session.query(Submission)
        .filter(Submission.experiment_id == Experiment.id)
        .exists()
    )
    return (
        session.query(Experiment)
        .filter_by(
            researcher=values["researcher"],
            date=values["date"],
            experiment_type=values["experiment_type"],
        )
        .filter(~has_submission)
        .one_or_none()
    )


def read_experiment(folder: Path) -> Dict:
    """Read experiment.json and give the values of the table experiment."""
    content = json.loads((folder / "experiment.json").read_text(encoding="utf-8"))
    general = content["general"]
    publication = content.get("publication", {})
    material = content.get("material info", {})
    laminates = content.get("laminates and assemblies", {})
    fatigue = content.get("fatigue", {})
    return dict(
        laboratory=general.get("laboratory"),
        researcher=general["researcher"],
        date=general["date"],
        experiment_type=general["experiment type"],
        fa_experiment_type=general.get("fa experiment type"),
        qs_experiment_type=general.get("qs experiment type"),
        ot_experiment_type=general.get("ot experiment type"),
        ot_add_info=general.get("ot add info"),
        fracture_mode_fm=general.get("fracture mode (fm)"),
        fm_add_info=general.get("fm add info"),
        control_mode=general.get("control mode"),
        fatigue_loading_type_flt=general.get("fatigue loading type (flt)"),
        flt_add_info=general.get("flt add info"),
        measuring_equipment=general.get("measuring equipment"),
        loading_rate=general.get("loading rate"),
        publication_doi=publication.get("doi"),
        material_tested=material.get("material tested"),
        material_type_sample_type=material.get("sample type"),
        sample_type_add_info=material.get("sample type add info"),
        material_type_fiber_material=material.get("fiber material"),
        material_type_fiber_form=material.get("fiber form"),
        material_type_area_density=material.get("area density"),
        material_type_resin=material.get("resin"),
        material_type_hardener=material.get("hardener"),
        material_type_mixing_ratio=material.get("mixing ratio"),
        other_polymers_add_info=material.get("other polymers add info"),
        curing_time=material.get("curing time"),
        curing_temperature=material.get("curing temperature"),
        curing_pressure=material.get("curing pressure"),
        postcuring_time=material.get("postcuring time"),
        postcuring_temperature=material.get("postcuring temperature"),
        postcuring_pressure=material.get("postcuring pressure"),
        glue=material.get("glue"),
        glue_curing_time=material.get("glue curing time"),
        glue_curing_temperature=material.get("glue curing temperature"),
        glue_curing_pressure=material.get("glue curing pressure"),
        laminates_and_assemblies_stacking_sequence=laminates.get("stacking sequence"),
        laminates_and_assemblies_fiber_volume_ratio=laminates.get("fiber volume ratio"),
        fatigue_r_ratio=fatigue.get("r ratio"),
        fatigue_frequency=fatigue.get("frequency"),
    )


def read_tests(folder: Path) -> List[Test]:
    """Read tests.csv: one test for each line."""
    table = pd.read_csv(folder / "tests.csv", low_memory=False).astype(object)
    # An empty cell must be empty in the database too, not "not a number".
    table = table.where(table.notna(), None)
    tests = []
    for row in table.to_dict("records"):
        values = {name: row.get(name.replace("_", " ")) for name in TEST_COLUMNS}
        tests.append(
            Test(
                **values,
                l_prime=row.get("l'"),
                run_out=to_bool_or_none(row.get("run out")),
                measuring_points=read_measuring_points(row),
            )
        )
    return tests


def read_measuring_points(row: Dict) -> List[MeasuringPoint]:
    """Read the positions of the measuring points in a line of tests.csv."""
    points = []
    for column in row:
        match = re.fullmatch(r"x coordinate of measuring point (\d+)", column)
        if match:
            number = match.group(1)
            points.append(
                MeasuringPoint(
                    measuring_point_id=int(number),
                    x_coordinate=row[column],
                    y_coordinate=row.get(f"y coordinate of measuring point {number}"),
                )
            )
    return points


def to_bool_or_none(value) -> Optional[bool]:
    """Understand True, False, and the texts that start with "y" or "n"."""
    if isinstance(value, bool):
        return value
    if isinstance(value, str):
        return {"y": True, "n": False}.get(value.strip().lower()[:1])
    return None


def store_files(
    session: Session, folder: Path, submission_id: int, tests: List[Test]
) -> None:
    """Copy the files of a dataset to the file storage."""
    test_ids = {test.sequential_number: test.id for test in tests}
    for number, test_id in test_ids.items():
        source = folder / f"measure_{number:03d}.csv"
        name = f"{folder.name}/{source.name}"
        store_measurements(session, submission_id, test_id, name, source.read_bytes())

    # The files sent by the researcher: one for each test, and the metadata.
    originals = Path(settings.data_path, "raw", folder.name).glob("*")
    for number, source in enumerate(sorted(originals), 1):
        match = re.search(r"_(\d+)\.csv$", source.name)
        test_id = test_ids.get(int(match.group(1))) if match else None
        name = f"{folder.name}/{source.name}"
        content = source.read_bytes()
        store_original(session, submission_id, test_id, number, name, content)


if __name__ == "__main__":
    upgrade_database()
    with Session(database.sync_engine) as session:
        names = import_datasets(session)
    print(f"{len(names)} dataset(s) imported: {', '.join(names) or 'nothing new'}")
