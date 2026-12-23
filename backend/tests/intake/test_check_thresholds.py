"""Tests of ccfatigue/intake/vocabulary/check_thresholds.py."""
from ccfatigue.intake.vocabulary import check_thresholds


def test_ranges_are_ordered():
    """Every (minimum, maximum) range has its minimum below its maximum."""
    # All the range constants of the module
    ranges = [
        check_thresholds.HUMIDITY_RANGE_PERCENT,
        check_thresholds.TEST_TEMPERATURE_PLAUSIBLE_RANGE_C,
        check_thresholds.CURING_TEMPERATURE_PLAUSIBLE_RANGE_C,
        check_thresholds.YOUNG_MODULUS_PLAUSIBLE_RANGE_GPA,
    ]
    # Each range must be a real interval
    for minimum, maximum in ranges:
        assert minimum < maximum
    # The two stress limits form an interval too
    assert (
        check_thresholds.STRESS_PLAUSIBLE_MIN_MPA
        < check_thresholds.STRESS_PLAUSIBLE_MAX_MPA
    )


def test_tolerances_and_counts_are_sensible():
    """Tolerances are fractions; counts and windows are positive."""
    # Relative tolerances are between 0 and 1
    for tolerance in (
        check_thresholds.CYCLES_TOLERANCE,
        check_thresholds.FREQUENCY_TOLERANCE,
        check_thresholds.YOUNG_MODULUS_FIT_FRACTION,
    ):
        assert 0 < tolerance < 1
    # Counts must allow at least one item
    assert check_thresholds.MAX_CELL_FINDINGS_PER_CHECK > 0
    # A rolling window needs at least 3 rows to have neighbours on both sides
    assert check_thresholds.SPIKE_WINDOW >= 3
    # The median needs some values, but never more than the window holds
    assert 1 <= check_thresholds.SPIKE_MIN_VALUES <= check_thresholds.SPIKE_WINDOW
