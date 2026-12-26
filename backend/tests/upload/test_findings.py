"""Tests of the findings and of the report."""
from datetime import datetime, timezone

from ccfatigue.upload.findings import CheckReport, Severity, make_finding


def test_make_finding_fills_the_location():
    finding = make_finding(
        "VALUE_NOT_NUMERIC",
        Severity.ERROR,
        "Cell is not a number.",
        raw_value="abc",
        scope="cell",
        specimen_id="0123456789ab",
        column_index=2,
        row_number=5,
    )
    assert finding.raw_value == "abc"
    assert finding.location.dict() == {
        "scope": "cell",
        "field_key": None,
        "specimen_id": "0123456789ab",
        "column_index": 2,
        "row_number": 5,
    }


def test_a_report_can_be_sent_as_json():
    column = {
        "column_index": 0,
        "raw_header": "Load [kN]",
        "concept_key": "Load",
        "unit_symbol": "kN",
        "canonical_unit_symbol": "N",
        "status": "recognized",
        "source": "automatic",
    }
    report = CheckReport(
        findings=[make_finding("DOI_FORMAT", Severity.WARNING, "x", scope="draft")],
        error_count=0,
        warning_count=1,
        can_submit=True,
        specimens=[{"specimen_id": "a", "row_count": 10, "columns": [column]}],
        checked_at=datetime(2026, 1, 2, tzinfo=timezone.utc),
    )
    text = report.json()
    assert '"severity": "warning"' in text
    assert CheckReport.parse_raw(text) == report
