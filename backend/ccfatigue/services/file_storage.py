"""
File storage: save, read and delete the files of the datasets.

    submissions/<submission_id>/original/001.csv   file as uploaded, never changed
    tests/<test_id>/measurements.csv               cleaned measurements
    tests/<test_id>/curves.json                    points drawn by the test page
    drafts/<draft_id>/...                          uploads that are not submitted yet

The drafts are managed by upload/drafts/draft_storage.py.

The save functions return the path to write in the table data_file. It starts
from the storage folder, so this folder can be moved without changing the database.
"""
import os
import re
import shutil
from pathlib import Path
from uuid import uuid4

from ccfatigue.config import settings


def full_path(path: str) -> Path:
    """Turn a path of the table data_file into a real path on the disk."""
    root = Path(settings.storage_path).resolve()
    result = (root / path).resolve()
    # Never go out of the storage folder, for example with "../".
    if root not in result.parents:
        raise ValueError(f"'{path}' is not a path of the file storage.")
    return result


def get_safe_extension(uploaded_name: str) -> str:
    """Return a simple extension, such as ".csv", or nothing if it is unusual."""
    extension = Path(uploaded_name).suffix.lower()
    return extension if re.fullmatch(r"\.[a-z0-9]{1,5}", extension) else ""


def save_original(
    submission_id: int, number: int, uploaded_name: str, content: bytes
) -> str:
    """Save a file exactly as uploaded. It can never be replaced."""
    # The user's file name is not used: it could be unsafe or used twice.
    extension = get_safe_extension(uploaded_name)
    path = f"{_submission_folder(submission_id)}/original/{number:03d}{extension}"
    if full_path(path).exists():
        raise FileExistsError(f"'{path}' already exists.")
    return save(path, content)


def save_measurements(test_id: int, content: bytes) -> str:
    """Save the cleaned measurements of a specimen, replacing the old ones."""
    return save(f"{_test_folder(test_id)}/measurements.csv", content)


def save_curves(test_id: int, content: bytes) -> str:
    """Save the curves of a specimen, replacing the old ones."""
    return save(f"{_test_folder(test_id)}/curves.json", content)


def read(path: str) -> bytes:
    """Read a file."""
    return full_path(path).read_bytes()


def delete_submission(submission_id: int) -> None:
    """Delete the original files of a submission."""
    delete_folder(_submission_folder(submission_id))


def delete_test(test_id: int) -> None:
    """Delete the measurements and the curves of a specimen."""
    delete_folder(_test_folder(test_id))


# ":d" accepts only a whole number, so an id can never contain "../".
def _submission_folder(submission_id: int) -> str:
    return f"submissions/{submission_id:d}"


def _test_folder(test_id: int) -> str:
    return f"tests/{test_id:d}"


def save(path: str, content: bytes) -> str:
    """Write a file, replacing the old one."""
    target = full_path(path)
    target.parent.mkdir(parents=True, exist_ok=True)
    # Write under another name, then rename: a crash never leaves half a file.
    temporary = target.with_name(f"{uuid4().hex}.tmp")
    try:
        temporary.write_bytes(content)
        os.replace(temporary, target)
    finally:
        temporary.unlink(missing_ok=True)
    return path


def delete_folder(path: str) -> None:
    """Delete a folder and all its files."""
    folder = full_path(path)
    # Nothing to do if it was already deleted.
    if folder.exists():
        shutil.rmtree(folder)
