"""
Run all the checks of an upload.
"""
from datetime import date

from ccfatigue.upload.checks.aggregated_checks import run_aggregated_checks
from ccfatigue.upload.checks.coherence_checks import (
    check_run_outs,
    run_coherence_checks,
)
from ccfatigue.upload.checks.column_checks import check_file_attached, run_column_checks
from ccfatigue.upload.checks.experiment_checks import run_experiment_checks
from ccfatigue.upload.checks.measurement_checks import run_measurement_checks
from ccfatigue.upload.checks.specimen_checks import (
    check_specimen_list,
    run_specimen_checks,
)
from ccfatigue.upload.drafts.draft_models import Draft, SpecimenDraft, utc_now
from ccfatigue.upload.findings import (
    CheckReport,
    Finding,
    Severity,
    SpecimenFeedback,
    SpecimenSummary,
)
from ccfatigue.upload.normalizing.column_mapping import to_column_summary
from ccfatigue.upload.normalizing.form_values import (
    get_experiment_values,
    get_specimen_values,
)
from ccfatigue.upload.normalizing.prepared_table import (
    TABLE_CACHE,
    LoadedFile,
    get_column_list,
)
from ccfatigue.upload.vocabulary.experiment_fields import is_aggregated


def get_specimens(draft: Draft) -> list[SpecimenDraft]:
    """Return what must be checked and stored: the specimens, or the common file."""
    if is_aggregated(draft.experiment_values):
        return [draft.aggregated_file]
    return draft.specimens


def _check_file(
    specimen: SpecimenDraft, experiment_answers: dict, file: LoadedFile | None
) -> tuple[list[Finding], SpecimenSummary]:
    """Check the file of a specimen, and compare it with the forms."""
    specimen_id = specimen.specimen_id
    summary = SpecimenSummary(specimen_id=specimen_id, row_count=0, columns=[])
    findings = check_file_attached(
        specimen_id, file is not None, specimen.is_aggregated
    )
    if file is None:
        return findings, summary
    column_list = get_column_list(specimen, experiment_answers)
    prepared = TABLE_CACHE.get(file, specimen, column_list)
    findings += prepared.read_findings
    if prepared.table is None:
        return findings, summary

    table, columns = prepared.table, prepared.resolved_columns
    findings += run_column_checks(
        columns, table.raw_table, experiment_answers, specimen_id, column_list
    )
    findings += run_measurement_checks(
        table, experiment_answers, specimen_id, column_list
    )
    if specimen.is_aggregated:
        findings += run_aggregated_checks(
            table, columns, experiment_answers, specimen_id
        )
    else:
        findings += run_coherence_checks(
            get_experiment_values(experiment_answers),
            get_specimen_values(specimen.field_values, experiment_answers),
            table,
            specimen_id,
        )
    summary.row_count = table.row_count
    summary.columns = [to_column_summary(column) for column in columns]
    return findings, summary


def _sort_findings(
    findings: list[Finding], specimens: list[SpecimenDraft]
) -> list[Finding]:
    """Put the experiment first, then each specimen: its form, then its file."""
    positions = {
        specimen.specimen_id: position
        for position, specimen in enumerate(specimens, start=1)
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


def check_specimen(
    specimen: SpecimenDraft,
    experiment_answers: dict,
    file: LoadedFile | None,
    today: date | None = None,
) -> SpecimenFeedback:
    """Check the form and the file of one specimen. Aggregated data have no form."""
    findings = []
    if not specimen.is_aggregated:
        findings += run_specimen_checks(specimen, experiment_answers, today)
    file_findings, summary = _check_file(specimen, experiment_answers, file)
    findings = _sort_findings(findings + file_findings, [specimen])
    return SpecimenFeedback(findings=findings, summary=summary)


def compare_specimens(draft: Draft) -> list[Finding]:
    """Compare the forms of the specimens with each other. No file is read."""
    if is_aggregated(draft.experiment_values):
        return []
    return check_specimen_list(draft.specimens) + check_run_outs(
        {
            specimen.specimen_id: get_specimen_values(
                specimen.field_values, draft.experiment_values
            )
            for specimen in draft.specimens
        }
    )


def run_all_checks(
    draft: Draft, files: dict[str, LoadedFile | None], today: date | None = None
) -> CheckReport:
    """
    Check the forms and the files. `files` gives the file of each specimen id.

    A file that we cannot read does not stop the checks of the other specimens.
    """
    answers, specimens = draft.experiment_values, get_specimens(draft)
    feedbacks = [
        check_specimen(specimen, answers, files.get(specimen.specimen_id), today)
        for specimen in specimens
    ]
    findings = run_experiment_checks(answers, today) + compare_specimens(draft)
    for feedback in feedbacks:
        findings += feedback.findings

    severities = [finding.severity for finding in findings]
    error_count = severities.count(Severity.ERROR)
    return CheckReport(
        findings=_sort_findings(findings, specimens),
        error_count=error_count,
        warning_count=severities.count(Severity.WARNING),
        can_submit=error_count == 0,
        specimens=[feedback.summary for feedback in feedbacks],
        checked_at=utc_now(),
    )
