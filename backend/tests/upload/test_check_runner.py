"""Tests of the report on a whole upload."""
from datetime import date

from table_helpers import make_file, make_values

from ccfatigue.upload.checks.check_runner import run_all_checks
from ccfatigue.upload.drafts.draft_models import CellEdit, Draft, SpecimenDraft
from ccfatigue.upload.normalizing.prepared_table import LoadedFile

TODAY = date(2026, 6, 15)

EXPERIMENT = {
    "laboratory": "CCLab",
    "researcher_first_name": "Ada",
    "researcher_last_name": "Lovelace",
    "uploader_email": "ada@example.org",
    "date": "2021-03",
    "experiment_type": "QS",
    "qs_experiment_type": "tensile",
    "control_mode": "Load Controlled",
    "material_tested": "Laminates",
    "material_type_sample_type": "ASTM D3039",
}
CORRECT_FILE = "Load [kN],exx [-]\n1,0.001\n2,0.002\n3,0.003\n"
WRONG_FILE = "Load [N],exx [-]\n1000,0.001\n2000,x\ny,0.003\n"


def make_specimen(name, **changes):
    values = {"specimen_name": name, "width": 25, "thickness": 2, **changes}
    return SpecimenDraft(specimen_id=name, field_values=make_values(**values))


def check(specimens, files, **changes):
    """Check an upload. `files` gives the text of the file of each specimen."""
    draft = Draft(
        draft_id="1",
        experiment_values=make_values(**{**EXPERIMENT, **changes}),
        specimens=specimens,
    )
    loaded_files = {
        name: file if isinstance(file, LoadedFile) else make_file(file)
        for name, file in files.items()
    }
    return run_all_checks(draft, loaded_files, TODAY)


def get_codes(report):
    return [finding.code for finding in report.findings]


def test_correct_upload():
    report = check([make_specimen("S1")], {"S1": CORRECT_FILE})
    assert get_codes(report) == ["UNIT_CONVERTED"]
    assert report.can_submit
    assert (report.error_count, report.warning_count) == (0, 0)
    [summary] = report.specimens
    assert summary.row_count == 3
    assert [column.concept_key for column in summary.columns] == ["Load", "exx"]


def test_the_problems_are_in_the_order_of_the_page():
    report = check(
        [make_specimen("S2", width=None), make_specimen("S1")],
        {"S2": WRONG_FILE},
        laboratory=None,
        publication_doi="wrong",
    )
    assert [
        (f.code, f.location.specimen_id, f.location.row_number) for f in report.findings
    ] == [
        ("FIELD_REQUIRED", None, None),
        ("DOI_FORMAT", None, None),
        ("FIELD_REQUIRED", "S2", None),
        ("VALUE_NOT_NUMERIC", "S2", 3),
        ("VALUE_NOT_NUMERIC", "S2", 4),
        ("FILE_MISSING", "S1", None),
    ]
    assert not report.can_submit
    assert (report.error_count, report.warning_count) == (5, 1)
    assert [summary.row_count for summary in report.specimens] == [3, 0]


def test_a_broken_file_does_not_stop_the_others():
    specimens = [make_specimen("S1"), make_specimen("S2")]
    files = {"S1": make_file("garbage", "data.xlsx"), "S2": CORRECT_FILE}
    report = check(specimens, files)
    assert get_codes(report) == ["FILE_UNREADABLE", "UNIT_CONVERTED"]
    assert [summary.row_count for summary in report.specimens] == [0, 3]


def test_the_specimens_are_compared():
    assert get_codes(check([], {})) == ["NO_SPECIMEN"]
    twins = [make_specimen("S1"), make_specimen("S1").copy(update={"specimen_id": "2"})]
    report = check(twins, {"S1": CORRECT_FILE, "2": CORRECT_FILE})
    assert get_codes(report).count("SPECIMEN_NAME_DUPLICATE") == 2


def test_the_corrections_of_the_user_are_used():
    specimen = make_specimen("S1")
    specimen.cell_edits = [
        CellEdit(row_number=3, column_index=1, old_value="x", new_value="0.002"),
        CellEdit(row_number=4, column_index=0, old_value="y", new_value="3000"),
    ]
    assert check([specimen], {"S1": WRONG_FILE}).findings == []


def test_the_hidden_answers_are_not_compared():
    """The specimen has old answers of a fatigue test, now quasi-static."""
    specimen = make_specimen("S1", number_of_cycles=2, maximum_load=1, run_out=True)
    other = make_specimen("S2", number_of_cycles=9, maximum_load=1, run_out=False)
    report = check([specimen, other], {"S1": CORRECT_FILE, "S2": CORRECT_FILE})
    assert set(get_codes(report)) == {"FIELD_NOT_APPLICABLE", "UNIT_CONVERTED"}
    assert report.can_submit


def test_a_change_in_the_form_does_not_read_the_file_again():
    read_count = 0

    def read_content():
        nonlocal read_count
        read_count += 1
        return CORRECT_FILE.encode()

    file = LoadedFile("data.csv", "read once", read_content)
    assert check([make_specimen("S1")], {"S1": file}).can_submit
    assert not check([make_specimen("S1", width=-1)], {"S1": file}).can_submit
    assert read_count == 1
