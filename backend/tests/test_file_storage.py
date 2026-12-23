"""
Tests of the file storage.

Each test works in its own temporary folder, never in the real storage.

"""
import os
from types import SimpleNamespace

import pytest

from ccfatigue.services import file_storage


@pytest.fixture(autouse=True)
def root(tmp_path, monkeypatch):
    """Use a temporary storage folder."""
    folder = tmp_path / "storage"
    monkeypatch.setattr(
        file_storage, "settings", SimpleNamespace(storage_path=str(folder))
    )
    return folder


def files_in(folder):
    """List all the files of a folder."""
    return sorted(
        path.relative_to(folder).as_posix()
        for path in folder.rglob("*")
        if path.is_file()
    )


def test_files_are_saved_in_the_expected_place(root):
    """Each kind of file has its own place, and is read back unchanged."""
    content = b"a,b\r\n1,\xff\n"
    paths = [
        file_storage.save_original(7, 1, "My data.CSV", content),
        file_storage.save_measurements(12, content),
        file_storage.save_curves(12, content),
    ]

    assert paths == [
        "submissions/7/original/001.csv",
        "tests/12/measurements.csv",
        "tests/12/curves.json",
    ]
    # No temporary file is left.
    assert files_in(root) == sorted(paths)
    assert all(file_storage.read(path) == content for path in paths)


def test_an_original_is_never_replaced():
    """Saving a second original at the same place is refused."""
    path = file_storage.save_original(1, 1, "a.csv", b"first")
    with pytest.raises(FileExistsError):
        file_storage.save_original(1, 1, "a.csv", b"second")
    assert file_storage.read(path) == b"first"


def test_new_curves_replace_the_old_ones():
    """Results can be calculated again."""
    file_storage.save_curves(1, b"old")
    assert file_storage.read(file_storage.save_curves(1, b"new")) == b"new"


def test_a_crash_keeps_the_old_file(root, monkeypatch):
    """If the writing fails, the old file is still complete."""
    path = file_storage.save_curves(1, b"old")

    def crash(*_args):
        raise OSError("disk problem")

    monkeypatch.setattr(os, "replace", crash)
    with pytest.raises(OSError):
        file_storage.save_curves(1, b"new")
    assert file_storage.read(path) == b"old"
    assert files_in(root) == [path]


@pytest.mark.parametrize("name", ["../../evil", "a.c/sv", "a.verylong", "noextension"])
def test_an_unsafe_extension_is_removed(name):
    """The name given by the user never decides where the file goes."""
    path = file_storage.save_original(1, 1, name, b"")
    assert path == "submissions/1/original/001"


@pytest.mark.parametrize("path", ["../secret.txt", "tests/../../secret.txt", "", "."])
def test_a_path_out_of_the_storage_is_refused(path):
    """Only the files inside the storage folder can be read."""
    with pytest.raises(ValueError):
        file_storage.read(path)


def test_an_id_must_be_a_number():
    """A text cannot be used as an id."""
    with pytest.raises(ValueError):
        file_storage.delete_test("../submissions")


def test_delete_removes_only_the_chosen_files(root):
    """The files of the other datasets stay."""
    file_storage.save_original(1, 1, "a.csv", b"")
    kept_original = file_storage.save_original(2, 1, "a.csv", b"")
    file_storage.save_measurements(1, b"")
    kept_measurements = file_storage.save_measurements(2, b"")

    file_storage.delete_submission(1)
    file_storage.delete_test(1)
    # A second time: no error.
    file_storage.delete_test(1)

    assert files_in(root) == sorted([kept_original, kept_measurements])
