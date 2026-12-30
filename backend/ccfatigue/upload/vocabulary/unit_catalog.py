"""
Units that a user can write, and how to convert them to the unit that we store.
"""
from dataclasses import dataclass

# Two characters that look the same. We use the first one everywhere.
MICRO_SIGN = "µ"
GREEK_MU = "μ"


@dataclass(frozen=True)
class UnitDefinition:
    """One unit. The value that we store is value * factor + offset."""

    symbol: str
    dimension: str  # kind of quantity, for example "force"
    factor: float
    offset: float = 0.0  # only for the temperatures
    aliases: tuple[str, ...] = ()  # other ways to write it

    @property
    def spellings(self) -> tuple[str, ...]:
        """Every way to write this unit."""
        return (self.symbol, *self.aliases)


# For each dimension, the first unit is the one that we store.
UNITS: tuple[UnitDefinition, ...] = (
    # Force, stored in newtons
    UnitDefinition("N", "force", 1.0, aliases=("newton",)),
    UnitDefinition("kN", "force", 1000.0),
    UnitDefinition("lbf", "force", 4.4482216),
    UnitDefinition("kip", "force", 4448.2216),
    # Length, stored in millimetres
    UnitDefinition("mm", "length", 1.0),
    UnitDefinition(f"{MICRO_SIGN}m", "length", 0.001, aliases=("um", "micron")),
    UnitDefinition("cm", "length", 10.0),
    UnitDefinition("m", "length", 1000.0),
    UnitDefinition("in", "length", 25.4, aliases=("inch",)),
    # Strain, stored as a plain ratio (mm/mm)
    UnitDefinition("-", "strain", 1.0, aliases=("", "1", "mm/mm", "m/m", "ratio")),
    UnitDefinition("%", "strain", 0.01),
    UnitDefinition(
        f"{MICRO_SIGN}ε",
        "strain",
        1e-6,
        aliases=("ue", "microstrain", f"{MICRO_SIGN}strain"),
    ),
    # Counts (number of cycles), dimensionless
    UnitDefinition("-", "count", 1.0, aliases=("", "1", "cycles", "cycle", "#")),
    # Time, stored in seconds
    UnitDefinition("s", "time", 1.0, aliases=("sec",)),
    UnitDefinition("ms", "time", 0.001),
    UnitDefinition("min", "time", 60.0),
    UnitDefinition("h", "time", 3600.0, aliases=("hr",)),
    # Durations given in the form (curing times), stored in minutes
    UnitDefinition("min", "duration_minutes", 1.0),
    UnitDefinition("s", "duration_minutes", 1.0 / 60.0),
    UnitDefinition("h", "duration_minutes", 60.0),
    # Temperature, stored in degrees Celsius (the only dimension with offsets)
    UnitDefinition("°C", "temperature", 1.0, aliases=("C", "degC", "celsius")),
    UnitDefinition("K", "temperature", 1.0, offset=-273.15),
    UnitDefinition(
        "°F", "temperature", 5.0 / 9.0, offset=-160.0 / 9.0, aliases=("F", "degF")
    ),
    # Pressure, stored in bar
    UnitDefinition("bar", "pressure", 1.0),
    UnitDefinition("MPa", "pressure", 10.0),
    UnitDefinition("kPa", "pressure", 0.01),
    UnitDefinition("Pa", "pressure", 1e-5),
    UnitDefinition("psi", "pressure", 0.0689476),
    UnitDefinition("atm", "pressure", 1.01325),
    # Stress, stored in megapascals
    UnitDefinition("MPa", "stress", 1.0, aliases=("N/mm²", "N/mm2")),
    UnitDefinition("GPa", "stress", 1000.0),
    UnitDefinition("kPa", "stress", 0.001),
    UnitDefinition("Pa", "stress", 1e-6),
    UnitDefinition("ksi", "stress", 6.894757),
    UnitDefinition("psi", "stress", 0.006894757),
    # Young's modulus, stored in gigapascals like the one that we calculate
    UnitDefinition("GPa", "modulus", 1.0, aliases=("kN/mm²", "kN/mm2")),
    UnitDefinition("MPa", "modulus", 0.001, aliases=("N/mm²", "N/mm2")),
    UnitDefinition("Pa", "modulus", 1e-9),
    UnitDefinition("Msi", "modulus", 6.894757),
    UnitDefinition("ksi", "modulus", 0.006894757),
    UnitDefinition("psi", "modulus", 6.894757e-6),
    # Energy per volume (toughness): 1 MPa is 1 MJ/m³
    UnitDefinition(
        "MPa",
        "energy_density",
        1.0,
        aliases=("MJ/m³", "MJ/m3", "N/mm²", "N/mm2", "J/cm³", "J/cm3"),
    ),
    UnitDefinition("kJ/m³", "energy_density", 0.001, aliases=("kJ/m3", "kPa")),
    UnitDefinition("J/m³", "energy_density", 1e-6, aliases=("J/m3", "Pa")),
    # Frequency, stored in hertz
    UnitDefinition("Hz", "frequency", 1.0),
    UnitDefinition("kHz", "frequency", 1000.0),
    # Values that never have a unit
    UnitDefinition("-", "no_unit", 1.0, aliases=("", "1")),
    # Ratios (fiber volume ratio), stored between 0 and 1
    UnitDefinition("-", "ratio", 1.0, aliases=("", "1")),
    UnitDefinition("%", "ratio", 0.01),
    # Percentages kept as percentages (only humidity)
    UnitDefinition("%", "percent", 1.0),
    # Area density of fabrics, stored in grams per square metre
    UnitDefinition("g/m²", "area_density", 1.0, aliases=("g/m2", "gsm")),
    UnitDefinition("kg/m²", "area_density", 1000.0, aliases=("kg/m2",)),
    # DIC subset and step sizes, in pixels
    UnitDefinition("px", "pixel", 1.0, aliases=("pixel", "pixels")),
    # Loading rate of a load-controlled test, stored in kN/s
    UnitDefinition("kN/s", "force_rate", 1.0),
    UnitDefinition("N/s", "force_rate", 0.001),
    UnitDefinition("kN/min", "force_rate", 1.0 / 60.0),
    UnitDefinition("N/min", "force_rate", 1.0 / 60000.0),
    # Loading rate of a displacement-controlled test, stored in mm/min
    UnitDefinition("mm/min", "displacement_rate", 1.0),
    UnitDefinition("mm/s", "displacement_rate", 60.0),
    UnitDefinition("m/s", "displacement_rate", 60000.0),
    # Loading rate of a strain-controlled test, stored in 1/min
    UnitDefinition("1/min", "strain_rate", 1.0, aliases=("-/min",)),
    UnitDefinition("1/s", "strain_rate", 60.0, aliases=("-/s",)),
    UnitDefinition("%/min", "strain_rate", 0.01),
    UnitDefinition("%/s", "strain_rate", 0.6),
)

UNITS_BY_DIMENSION: dict[str, list[UnitDefinition]] = {}
for _unit in UNITS:
    UNITS_BY_DIMENSION.setdefault(_unit.dimension, []).append(_unit)


def get_canonical_unit(dimension: str) -> UnitDefinition:
    """Return the unit that we store for a dimension."""
    return UNITS_BY_DIMENSION[dimension][0]


def find_matching_units(
    raw_unit: str, dimension: str | None = None
) -> list[UnitDefinition]:
    """
    Return every unit that a text can mean.

    An exact spelling is better than "u" written for "µ" ("um"), which is better
    than a difference of capital letters ("KN"). Several units mean that the
    text is ambiguous: "%" can be a strain or a ratio.
    """
    text = "".join(raw_unit.split()).replace(GREEK_MU, MICRO_SIGN)
    units = UNITS if dimension is None else UNITS_BY_DIMENSION.get(dimension, [])
    exact = [unit for unit in units if text in unit.spellings]
    if exact:
        return exact
    if text.startswith("u"):
        micro_text = MICRO_SIGN + text[1:]
        micro = [unit for unit in units if micro_text in unit.spellings]
        if micro:
            return micro
    return [
        unit
        for unit in units
        if text.lower() in [spelling.lower() for spelling in unit.spellings]
    ]


def find_unit(raw_unit: str, dimension: str | None = None) -> UnitDefinition | None:
    """Return the unit that a text means, or None if it is unknown or ambiguous."""
    matches = find_matching_units(raw_unit, dimension)
    return matches[0] if len(matches) == 1 else None


def convert_to_canonical(values, unit: UnitDefinition):
    """Convert a number, or a whole column, to the unit that we store."""
    return values * unit.factor + unit.offset
