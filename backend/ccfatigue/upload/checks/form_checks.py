"""
Checks that are the same for the experiment form and the specimen form.
"""
from ccfatigue.upload.findings import Finding, Severity, make_finding
from ccfatigue.upload.normalizing.form_values import (
    format_number,
    get_canonical_values,
    is_ambiguous_number,
    parse_field_value,
    parse_form_number,
)
from ccfatigue.upload.vocabulary.experiment_fields import (
    FieldDefinition,
    get_field_dimension,
    get_raw_value,
    has_value,
)
from ccfatigue.upload.vocabulary.unit_catalog import (
    UNITS_BY_DIMENSION,
    get_canonical_unit,
)

FIELD_REQUIRED = "FIELD_REQUIRED"
FIELD_NOT_APPLICABLE = "FIELD_NOT_APPLICABLE"
CHOICE_NOT_ALLOWED = "CHOICE_NOT_ALLOWED"
NUMBER_INVALID = "NUMBER_INVALID"
NUMBER_AMBIGUOUS = "NUMBER_AMBIGUOUS"
UNIT_INVALID_FOR_FIELD = "UNIT_INVALID_FOR_FIELD"
VALUE_NOT_POSITIVE = "VALUE_NOT_POSITIVE"
VALUE_NEGATIVE = "VALUE_NEGATIVE"
VALUE_OUT_OF_PLAUSIBLE_RANGE = "VALUE_OUT_OF_PLAUSIBLE_RANGE"


class FormChecker:
    """
    The answers of one form, and the problems that we find in them.

    The page does not show the fields that make no sense for this kind of test.
    We do not check them: the user could not correct them.
    """

    def __init__(
        self,
        fields: tuple[FieldDefinition, ...],
        visible_keys: set[str],
        answers: dict,
        experiment_answers: dict,
        specimen_id: str | None = None,
    ):
        self.fields = {field.key: field for field in fields}
        self.answers = {key: answers.get(key) for key in visible_keys}
        self.hidden_keys = [
            key
            for key in self.fields
            if key not in visible_keys and has_value(answers, key)
        ]
        self.experiment_answers = experiment_answers
        self.specimen_id = specimen_id
        # The correct answers, in the units that we store.
        self.values = get_canonical_values(self.answers, fields, experiment_answers)
        self.findings: list[Finding] = []

    def get_raw(self, key: str):
        """Return an answer as the user wrote it, or None if it is empty."""
        return get_raw_value(self.answers, key)

    def describe(self, key: str) -> str:
        """Write a value with its unit, for a message."""
        text = format_number(self.values[key])
        dimension = get_field_dimension(self.fields[key], self.experiment_answers)
        unit = get_canonical_unit(dimension).symbol if dimension else "-"
        return text if unit == "-" else f"{text} {unit}"

    def add_error(self, key: str, code: str, message: str, suggestion=None):
        """Report a problem that blocks the submission."""
        self._add(Severity.ERROR, key, code, message, suggestion)

    def add_warning(self, key: str, code: str, message: str, suggestion=None):
        """Report a problem that does not block the submission."""
        self._add(Severity.WARNING, key, code, message, suggestion)

    def _add(self, severity, key, code, message, suggestion):
        raw = self.get_raw(key)
        self.findings.append(
            make_finding(
                code,
                severity,
                message,
                raw_value=None if raw is None else str(raw),
                suggestion=suggestion,
                scope="specimen" if self.specimen_id else "experiment",
                specimen_id=self.specimen_id,
                field_key=key,
            )
        )

    def check_required(self, required_keys: set[str]) -> None:
        """Report the required fields that are empty."""
        for key, field in self.fields.items():
            if key in required_keys and self.get_raw(key) is None:
                self.add_error(key, FIELD_REQUIRED, f"'{field.label}' is required.")

    def check_hidden(self) -> None:
        """Tell the user that the answers of the hidden fields are not kept."""
        for key in self.hidden_keys:
            self.add_warning(
                key,
                FIELD_NOT_APPLICABLE,
                f"'{self.fields[key].label}' does not apply to this kind of test. "
                "Its value will not be kept.",
            )

    def check_answers(self) -> None:
        """Report the answers that we cannot read, and the wrong units."""
        for key, field in self.fields.items():
            if self.get_raw(key) is None:
                continue
            if field.value_type == "choice":
                self._check_choice(field)
            else:
                self._check_value_and_unit(field)

    def _check_choice(self, field: FieldDefinition) -> None:
        raw = self.get_raw(field.key)
        allowed = [option.value for option in field.options]
        if raw not in allowed:
            self.add_error(
                field.key,
                CHOICE_NOT_ALLOWED,
                f"'{raw}' is not an allowed value for '{field.label}'.",
                f"Allowed values: {', '.join(allowed)}.",
            )

    def _check_value_and_unit(self, field: FieldDefinition) -> None:
        answer = self.answers[field.key]
        dimension = get_field_dimension(field, self.experiment_answers)
        parsed = parse_field_value(field, answer, dimension)
        if parsed.is_value_invalid and field.value_type == "boolean":
            self.add_error(
                field.key, CHOICE_NOT_ALLOWED, f"'{field.label}' must be yes or no."
            )
        elif parsed.is_value_invalid and field.value_type == "point_list":
            self.add_error(
                field.key, NUMBER_INVALID, "Each point needs two numbers, x and y."
            )
        elif parsed.is_value_invalid:
            self.add_error(
                field.key,
                NUMBER_INVALID,
                f"'{self.get_raw(field.key)}' is not a valid number for "
                f"'{field.label}'.",
                "Use digits, with a dot or a comma as decimal mark.",
            )
        elif field.value_type in ("number", "integer"):
            self._check_comma(field.key)
        if parsed.is_unit_invalid:
            units = [unit.symbol for unit in UNITS_BY_DIMENSION.get(dimension, [])]
            self.add_error(
                field.key,
                UNIT_INVALID_FOR_FIELD,
                f"The unit '{answer.unit}' cannot be used for '{field.label}'.",
                f"Allowed units: {', '.join(units)}."
                if units
                else "This field has no unit.",
            )

    def _check_comma(self, key: str) -> None:
        """Ask the user to look again at a number as "1,500"."""
        raw = str(self.get_raw(key))
        if is_ambiguous_number(raw):
            self.add_warning(
                key,
                NUMBER_AMBIGUOUS,
                f"We read '{raw}' as {parse_form_number(raw)}. Is this correct?",
                f"If you mean {raw.replace(',', '')}, write it without a comma.",
            )

    def check_positive(self, *keys: str) -> None:
        """Report the values that are zero or negative."""
        for key in keys:
            if self.values.get(key, 1) <= 0:
                self.add_error(
                    key,
                    VALUE_NOT_POSITIVE,
                    f"'{self.fields[key].label}' must be greater than 0 "
                    f"(got {self.describe(key)}).",
                )

    def check_not_negative(self, *keys: str) -> None:
        """Report the values that are negative. Zero is accepted."""
        for key in keys:
            if self.values.get(key, 0) < 0:
                self.add_error(
                    key,
                    VALUE_NEGATIVE,
                    f"'{self.fields[key].label}' cannot be negative "
                    f"(got {self.describe(key)}).",
                )

    def check_usual_range(self, minimum: float, maximum: float, *keys: str) -> None:
        """Report the values that are possible, but very unusual."""
        for key in keys:
            if key in self.values and not minimum <= self.values[key] <= maximum:
                self.add_warning(
                    key,
                    VALUE_OUT_OF_PLAUSIBLE_RANGE,
                    f"'{self.fields[key].label}' is {self.describe(key)}. It is "
                    f"usually between {format_number(minimum)} and "
                    f"{format_number(maximum)}.",
                    "Check the value and its unit.",
                )

    def check_usual_maximum(self, maximum: float, *keys: str) -> None:
        """Report the values that are possible, but unusually large."""
        for key in keys:
            if self.values.get(key, maximum) > maximum:
                self.add_warning(
                    key,
                    VALUE_OUT_OF_PLAUSIBLE_RANGE,
                    f"'{self.fields[key].label}' is {self.describe(key)}. It is "
                    f"usually less than {format_number(maximum)}.",
                    "Check the value and its unit.",
                )
