"""
Tests of aggregated data: one row of the table test for each point, no measurements.

"""
import pytest

from ccfatigue.experiment.processing import process_experiment
from ccfatigue.models.database import Experiment, Submission, Test, TestResult

POINTS = [(0.1, 300.5, 1200, False), (-1, 100.0, 10_000_000, True)]


# Strength, failure strain, modulus, Poisson's ratio and toughness of each specimen.
QUASI_STATIC_NAMES = (
    "strength",
    "failure_strain",
    "young_modulus",
    "poisson_ratio",
    "toughness",
)
QUASI_STATIC_VALUES = [
    (812.5, 0.021, 38.2, 0.28, 8.5),
    (None, None, 37.9, None, None),
]


@pytest.fixture
def add(session):
    """Give a function that adds an aggregated experiment, and returns its id."""

    def add(status, experiment_type="FA", tests=None):
        experiment = Experiment(
            researcher="Ada",
            experiment_type=experiment_type,
            data_level="aggregated",
            # The last one first: the routes must put them in order.
            tests=tests
            or [
                Test(
                    sequential_number=number,
                    stress_ratio=ratio,
                    maximum_stress=stress,
                    number_of_cycles=cycles,
                    run_out=run_out,
                )
                for number, (ratio, stress, cycles, run_out) in reversed(
                    list(enumerate(POINTS, start=1))
                )
            ],
        )
        session.add(experiment)
        session.flush()
        session.add(Submission(status=status, experiment_id=experiment.id))
        session.commit()
        return experiment.id

    return add


def test_the_points_are_public_after_the_approval(add, get):
    shown, hidden = add("approved"), add("waiting for approval")
    status, points = get(f"/experiments/{shown}/sn-points")
    names = "stress_ratio", "maximum_stress", "number_of_cycles", "run_out"
    assert status == 200
    assert [point["sequential_number"] for point in points] == [1, 2]
    assert [tuple(point[name] for name in names) for point in points] == POINTS
    assert get(f"/experiments/{hidden}/sn-points") == (200, [])
    assert get("/experiments")[1]["items"][0]["data_level"] == "aggregated"


def test_quasi_static_values(add, get, call):
    """A missing value stays empty. There is no S-N graph."""

    def add_values(status):
        tests = [
            Test(sequential_number=number, **dict(zip(QUASI_STATIC_NAMES, values)))
            for number, values in enumerate(QUASI_STATIC_VALUES, start=1)
        ]
        return add(status, "QS", tests)

    def read(tests):
        return [tuple(test[name] for name in QUASI_STATIC_NAMES) for test in tests]

    shown, hidden = add_values("approved"), add_values("waiting for approval")
    assert read(get("/tests", f"experiment_id={shown}")[1]["items"]) == (
        QUASI_STATIC_VALUES
    )
    assert get("/tests", f"experiment_id={hidden}")[1]["items"] == []
    assert get(f"/experiments/{shown}/sn-points") == (200, [])
    # The admin sees them before the approval.
    submission = call("GET", "/admin/submissions/2")[1]
    assert read(submission["tests"]) == QUASI_STATIC_VALUES


def test_measurements_have_no_points(session, get):
    """By default, an experiment has measurements."""
    experiment = Experiment(researcher="Ada", experiment_type="FA", tests=[Test()])
    session.add(experiment)
    session.flush()
    session.add(Submission(status="approved", experiment_id=experiment.id))
    session.commit()
    assert experiment.data_level == "measurements"
    assert get(f"/experiments/{experiment.id}/sn-points") == (200, [])


def test_the_tests_are_in_order(add, get):
    """Each specimen is on one page, and only one."""
    query = f"experiment_id={add('approved')}&size=1&page="
    pages = [get("/tests", f"{query}{page}")[1]["items"] for page in (1, 2)]
    assert [[test["sequential_number"] for test in page] for page in pages] == [
        [1],
        [2],
    ]


def test_nothing_is_calculated(session, add):
    process_experiment(session, session.get(Experiment, add("approved")))
    assert session.query(TestResult).count() == 0


def test_an_admin_can_manage_them(session, add, call):
    path = f"/admin/experiments/{add('approved')}"
    [experiment] = call("GET", "/admin/experiments")[1]
    assert experiment["data_level"] == "aggregated"
    assert experiment["calculated_at"] is None
    for action in ("hide", "show", "recalculate"):
        assert call("POST", f"{path}/{action}")[0] == 204
    submission = call("GET", "/admin/submissions/1")[1]
    assert [test["maximum_stress"] for test in submission["tests"]] == [300.5, 100]
    assert call("DELETE", path)[0] == 204
    assert session.query(Test).count() == 0
