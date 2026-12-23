"""
Tests of the results shown by the test pages.

The real datasets are imported in a temporary database and folder. Then each
page is compared with reference_results.json.

"""
from test_calculations import REFERENCES, assert_same, summarize

from ccfatigue.import_datasets import import_datasets
from ccfatigue.models.database import DataFile, Experiment, Submission, Test

PAGES = {"FA": "fatigue", "QS": "quasi-static"}


def test_the_pages_show_the_reference_results(session, get):
    """Each page gives the same values as before the results were stored."""
    import_datasets(session)
    files = session.query(DataFile).filter_by(kind="measurements").all()
    assert len(files) == len(REFERENCES)
    for file in files:
        test = session.query(Test).filter_by(id=file.test_id).one()
        page = PAGES[test.experiment.experiment_type]
        status, content = get(f"/experiments/{test.experiment_id}/{page}/{test.id}")
        assert status == 200
        specimen = file.original_name.replace(".csv", "")
        assert_same(summarize(content), REFERENCES[specimen], specimen)


def test_a_test_without_results_is_not_found(session, get):
    """For example, an "OT" test: it has no page."""
    experiment = Experiment(researcher="A", experiment_type="OT", tests=[Test()])
    session.add(experiment)
    session.flush()
    session.add(Submission(status="approved", experiment_id=experiment.id))
    session.commit()
    path = f"/experiments/{experiment.id}/fatigue/{experiment.tests[0].id}"
    assert get(path) == (404, {"detail": "No results for this test"})
