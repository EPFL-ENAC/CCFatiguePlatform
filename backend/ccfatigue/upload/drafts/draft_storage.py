"""
Save the uploads that are not submitted yet, so that the user can continue later.

    drafts/<draft_id>/draft.json          the forms and the corrections
    drafts/<draft_id>/files/<name>.csv    the data files, never changed

There is no login: who knows the id of a draft can open it. So the id is random,
and too long to be guessed.
"""
import time
from contextlib import suppress
from uuid import UUID, uuid4

from ccfatigue.services import file_storage
from ccfatigue.upload.drafts.draft_models import DataFileInfo, Draft
from ccfatigue.upload.normalizing.prepared_table import LoadedFile

DRAFT_LIFETIME_DAYS = 30


def create_draft() -> Draft:
    """Create an empty draft. Its folder is created when it is saved."""
    return Draft(draft_id=str(uuid4()))


def save_draft(draft: Draft) -> None:
    """Write the forms and the corrections of a draft."""
    file_storage.save(_draft_file(draft.draft_id), draft.json().encode())


def load_draft(draft_id: str) -> Draft | None:
    """Read a draft. Return None if it does not exist."""
    if not _is_draft_id(draft_id):
        return None
    try:
        return Draft.parse_raw(file_storage.read(_draft_file(draft_id)))
    except FileNotFoundError:
        return None


def delete_draft(draft_id: str) -> None:
    """Delete a draft and its files."""
    file_storage.delete_folder(_draft_folder(draft_id))


def delete_old_drafts() -> None:
    """Delete the drafts that nobody changed for a long time."""
    oldest = time.time() - DRAFT_LIFETIME_DAYS * 24 * 3600
    drafts = file_storage.full_path("drafts")
    for file in drafts.glob("*/draft.json"):
        # Another request can delete the same draft at the same time.
        with suppress(OSError):
            if _is_draft_id(file.parent.name) and file.stat().st_mtime < oldest:
                delete_draft(file.parent.name)


def save_data_file(draft_id: str, uploaded_name: str, content: bytes) -> DataFileInfo:
    """
    Save a data file, exactly as uploaded.

    Each file has a new name, so a new file never replaces the old one: the old
    file must be deleted after the draft is saved. If something fails in between,
    the draft still has its old file.
    """
    name = f"{uuid4().hex}{file_storage.get_safe_extension(uploaded_name)}"
    file_storage.save(_data_file(draft_id, name), content)
    return DataFileInfo(original_filename=uploaded_name, stored_filename=name)


def get_data_file(draft_id: str, file: DataFileInfo) -> LoadedFile | None:
    """
    Return a data file, or None if it is lost: the user can then send it again.

    Its content is read only when it is needed.
    """
    path = _data_file(draft_id, file.stored_filename)
    if not file_storage.full_path(path).is_file():
        return None
    return LoadedFile(
        original_filename=file.original_filename,
        file_id=path,
        read_content=lambda: file_storage.read(path),
    )


def delete_data_file(draft_id: str, file: DataFileInfo) -> None:
    """Delete a data file, if it still exists."""
    path = _data_file(draft_id, file.stored_filename)
    file_storage.full_path(path).unlink(missing_ok=True)


def _is_draft_id(text: str) -> bool:
    """Tell if this is an id that we created. It comes from the address of the page."""
    try:
        return str(UUID(text)) == text
    except ValueError:
        return False


def _draft_folder(draft_id: str) -> str:
    if not _is_draft_id(draft_id):
        raise ValueError(f"'{draft_id}' is not the id of a draft.")
    return f"drafts/{draft_id}"


def _draft_file(draft_id: str) -> str:
    return f"{_draft_folder(draft_id)}/draft.json"


def _data_file(draft_id: str, name: str) -> str:
    return f"{_draft_folder(draft_id)}/files/{name}"
