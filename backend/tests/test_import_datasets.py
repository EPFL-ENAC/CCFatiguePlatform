"""
Tests of the import of the Data folder.

They read the real datasets, but write in a temporary database and folder.

"""
from pathlib import Path
from types import SimpleNamespace

import pytest
from sqlalchemy.orm import Session

from ccfatigue import import_datasets as importer
from ccfatigue.models.database import DataFile, Experiment, Submission, Test
from ccfatigue.services import file_storage
from init_db import upgrade_database

DATA = Path(__file__).resolve().parents[2] / "Data"
DATASETS = sorted(folder.name for folder in (DATA / "preprocessed").glob("TST_*"))


@pytest.fixture
def storage(tmp_path, monkeypatch):
    """Read the real Data folder, and write in a temporary storage folder."""
    folder = tmp_path / "storage"
    settings = SimpleNamespace(data_path=str(DATA), storage_path=str(folder))
    monkeypatch.setattr(importer, "settings", settings)
    monkeypatch.setattr(file_storage, "settings", settings)
    return folder


@pytest.fixture
def session(engine, storage):
    """Open a temporary database that has its tables."""
    upgrade_database()
    with Session(engine) as session:
        yield session


def count_files(folder):
    return sum(path.is_file() for path in folder.rglob("*"))


def test_every_dataset_is_imported_and_approved(session, storage):
    """Each experiment has its tests, its files and an approved submission."""
    assert importer.import_datasets(session) == DATASETS

    submissions = session.query(Submission).all()
    assert [row.status for row in submissions] == ["approved"] * len(DATASETS)
    assert len({row.experiment_id for row in submissions}) == len(DATASETS)

    files = session.query(DataFile).all()
    assert count_files(storage) == len(files)
    # Each stored file is the same as its source.
    for file in files:
        source = "preprocessed" if file.kind == "measurements" else "raw"
        content = (DATA / source / file.original_name).read_bytes()
        assert file_storage.read(file.path) == content

    # Each test has its measurements and its original file.
    for test in session.query(Test):
        kinds = sorted(file.kind for file in files if file.test_id == test.id)
        assert kinds == ["measurements", "original upload"]


def test_values_are_read_correctly(session):
    """Check one specimen against its line in tests.csv."""
    importer.import_datasets(session)
    test = session.query(Test).filter_by(specimen_name="DCB_F_830_1").one()
    assert test.number_of_cycles == 2057000
    assert test.t == 27.45125
    assert test.run_out is False
    # This column is not in the file.
    assert test.l_prime is None
    assert test.experiment.fracture_mode_fm == "Mode I"


def test_a_second_import_or_a_restart_changes_nothing(session, storage):
    """No duplicate, no lost row, and the same ids."""
    importer.import_datasets(session)
    before = session.query(Test.id, Test.experiment_id).order_by(Test.id).all()
    files = count_files(storage)

    # The backend does this each time it starts.
    upgrade_database()
    assert importer.import_datasets(session) == []

    after = session.query(Test.id, Test.experiment_id).order_by(Test.id).all()
    assert after == before
    assert count_files(storage) == files


def test_an_old_experiment_is_reused(session):
    """An experiment loaded by the old version keeps its id."""
    folder = DATA / "preprocessed" / DATASETS[-1]
    old = Experiment(
        **importer.read_experiment(folder), tests=importer.read_tests(folder)
    )
    session.add(old)
    session.commit()

    importer.import_datasets(session)

    assert session.query(Experiment).count() == len(DATASETS)
    submission = session.query(Submission).filter_by(experiment_id=old.id).one()
    measurements = session.query(DataFile).filter_by(
        submission_id=submission.id, kind="measurements"
    )
    assert measurements.count() == len(old.tests)


def test_a_failed_import_leaves_nothing(session, storage, monkeypatch):
    """If a file cannot be stored, no row and no file stay behind."""

    def crash(*_args):
        raise OSError("disk problem")

    # The measurements are already written when this fails.
    monkeypatch.setattr(file_storage, "save_original", crash)
    with pytest.raises(OSError):
        importer.import_datasets(session)

    assert session.query(Experiment).count() == 0
    assert session.query(Submission).count() == 0
    assert count_files(storage) == 0


@pytest.mark.parametrize(
    "value, expected",
    [(True, True), (False, False), ("Yes", True), (" no", False), ("", None)]
    + [(None, None), ("maybe", None)],
)
def test_run_out_values(value, expected):
    """The files write yes and no in several ways."""
    assert importer.to_bool_or_none(value) is expected
