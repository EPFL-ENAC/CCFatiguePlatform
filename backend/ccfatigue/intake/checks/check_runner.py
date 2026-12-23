"""
Run all the checks of an upload.
"""
from datetime import date

from ccfatigue.intake.checks.coherence_checks import (
    check_run_outs,
    run_coherence_checks,
)
from ccfatigue.intake.checks.column_checks import (
    check_file_attached,
    run_column_checks,
)
from ccfatigue.intake.checks.experiment_checks import run_experiment_checks
from ccfatigue.intake.checks.measurement_checks import run_measurement_checks
from ccfatigue.intake.checks.specimen_checks import (
    check_specimen_list,
    run_specimen_checks,
)
from ccfatigue.intake.drafts.draft_models import Draft, SpecimenDraft, utc_now
from ccfatigue.intake.findings import CheckReport, Finding, Severity, SpecimenSummary
from ccfatigue.intake.normalizing.column_mapping import to_column_summary
from ccfatigue.intake.normalizing.form_values import (
    get_experiment_values,
    get_specimen_values,
)
from ccfatigue.intake.normalizing.prepared_table import TABLE_CACHE, LoadedFile


def _check_file(
    specimen: SpecimenDraft, experiment_answers: dict, file: LoadedFile | None
) -> tuple[list[Finding], SpecimenSummary]:
    """Check the file of a specimen, and compare it with the forms."""
    specimen_id = specimen.specimen_id
    summary = SpecimenSummary(specimen_id=specimen_id, row_count=0, columns=[])
    findings = check_file_attached(specimen_id, file is not None)
    if file is None:
        return findings, summary
    prepared = TABLE_CACHE.get(file, specimen)
    findings += prepared.read_findings
    if prepared.table is None:
        return findings, summary

    table, columns = prepared.table, prepared.resolved_columns
    findings += run_column_checks(
        columns, table.raw_table, experiment_answers, specimen_id
    )
    findings += run_measurement_checks(table, experiment_answers, specimen_id)
    findings += run_coherence_checks(
        get_experiment_values(experiment_answers),
        get_specimen_values(specimen.field_values, experiment_answers),
        table,
        specimen_id,
    )
    summary.row_count = table.row_count
    summary.columns = [to_column_summary(column) for column in columns]
    return findings, summary


def _sort_findings(findings: list[Finding], draft: Draft) -> list[Finding]:
    """Put the experiment first, then each specimen: its form, then its file."""
    positions = {
        specimen.specimen_id: position
        for position, specimen in enumerate(draft.specimens, start=1)
    }

    def get_sort_key(finding: Finding) -> tuple[int, int, int]:
        location = finding.location
        column = -1 if location.column_index is None else location.column_index
        return (
            positions.get(location.specimen_id, 0),
            location.row_number or 0,
            column,
        )

    return sorted(findings, key=get_sort_key)


def run_all_checks(
    draft: Draft, files: dict[str, LoadedFile], today: date | None = None
) -> CheckReport:
    """
    Check the forms and the files. `files` gives the file of each specimen id.

    A file that we cannot read does not stop the checks of the other specimens.
    """
    answers = draft.experiment_values
    findings = run_experiment_checks(answers, today)
    findings += check_specimen_list(draft.specimens)
    summaries = []
    for specimen in draft.specimens:
        findings += run_specimen_checks(specimen, answers, today)
        file = files.get(specimen.specimen_id)
        file_findings, summary = _check_file(specimen, answers, file)
        findings += file_findings
        summaries.append(summary)
    findings += check_run_outs(
        {
            specimen.specimen_id: get_specimen_values(specimen.field_values, answers)
            for specimen in draft.specimens
        }
    )

    severities = [finding.severity for finding in findings]
    error_count = severities.count(Severity.ERROR)
    return CheckReport(
        findings=_sort_findings(findings, draft),
        error_count=error_count,
        warning_count=severities.count(Severity.WARNING),
        can_submit=error_count == 0,
        specimens=summaries,
        checked_at=utc_now(),
    )
