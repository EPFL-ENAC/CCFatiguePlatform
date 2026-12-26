"""
Limits used by the checks.

They are first guesses, to be adjusted with an expert in materials.
"""

# Most cell findings one check may report for one column; beyond that the
# check adds one summary finding, so a bad file does not flood the report
MAX_CELL_FINDINGS_PER_CHECK = 200

# Relative humidity in %: physically impossible outside this range
HUMIDITY_RANGE_PERCENT = (0.0, 100.0)

# Test temperature in °C: outside this range it is probably a typing mistake
TEST_TEMPERATURE_PLAUSIBLE_RANGE_C = (-100.0, 400.0)

# Curing temperatures in °C: outside this range it is probably a unit mistake
CURING_TEMPERATURE_PLAUSIBLE_RANGE_C = (-50.0, 500.0)

# Curing pressures in bar: above this it is probably given in another unit
PRESSURE_PLAUSIBLE_MAX_BAR = 100.0

# Fatigue frequency in Hz: composites are rarely tested faster than this
FREQUENCY_PLAUSIBLE_MAX_HZ = 50.0

# Peak stress in MPa: above, probably a unit mistake (e.g. kN read as N)
STRESS_PLAUSIBLE_MAX_MPA = 3500.0

# Peak stress in MPa: below, probably a unit mistake (e.g. N read as kN)
STRESS_PLAUSIBLE_MIN_MPA = 0.1

# Absolute strain (ratio): above 50 % the column was probably given in % with [-]
STRAIN_PLAUSIBLE_MAX_ABS = 0.5

# Young's modulus in GPa estimated from the data: outside, probably a unit mistake
YOUNG_MODULUS_PLAUSIBLE_RANGE_GPA = (0.05, 500.0)

# Relative tolerance between the form's number of cycles and the data
CYCLES_TOLERANCE = 0.01

# Absolute tolerance between the form's R ratio and the R ratio of the data
R_RATIO_TOLERANCE = 0.05

# Relative tolerance between the form's frequency and the data's frequency
FREQUENCY_TOLERANCE = 0.20

# Tolerance in mm between the form's initial crack length and the data
INITIAL_CRACK_LENGTH_TOLERANCE_MM = 1.0

# A crack may not shrink by more than this, in mm (0: any decrease is reported)
CRACK_LENGTH_DECREASE_TOLERANCE_MM = 0.0

# A value larger than this many times the median of its neighbours is a spike
SPIKE_FACTOR = 10.0

# Number of rows (centered on the value) used to compute that median
SPIKE_WINDOW = 5

# Fewest values in that window for its median to be used (fewer: no spike check)
SPIKE_MIN_VALUES = 3

# Earliest accepted experiment year
MIN_YEAR = 1950

# Largest ply angle of a stacking sequence, in degrees (the smallest is its negative)
MAX_PLY_ANGLE_DEGREES = 90.0

# Fraction of the loading curve (up to the peak load) used to fit the modulus
YOUNG_MODULUS_FIT_FRACTION = 0.2

# Strain and displacement/length may differ by up to this factor (wide on
# purpose: the displacement is often the crosshead, not an extensometer)
STRAIN_VS_DISPLACEMENT_MAX_FACTOR = 5.0

# Average points per cycle needed to estimate an R ratio from the data
MIN_POINTS_PER_CYCLE_FOR_R_RATIO = 3

# How many "did you mean" names to suggest for an unknown column name
COLUMN_NAME_SUGGESTION_COUNT = 3

# How similar (0 to 1) a known name must be to be suggested
COLUMN_NAME_SUGGESTION_CUTOFF = 0.6
