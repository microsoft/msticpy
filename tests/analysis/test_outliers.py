# -------------------------------------------------------------------------
# Copyright (c) Microsoft Corporation. All rights reserved.
# Licensed under the MIT License. See License.txt in the project root for
# license information.
# --------------------------------------------------------------------------
"""Unit tests for msticpy.analysis.outliers."""

import numpy as np
import pytest

pytest.importorskip("sklearn")
pytest.importorskip("rrcf")
joblib = pytest.importorskip("joblib")

# pylint: disable=wrong-import-position
from msticpy.analysis.outliers import identify_outliers_rrcf  # noqa: E402

_OUTLIER_ROW = 3


@pytest.fixture(autouse=True)
def _seeded_in_process_scoring():
    """Score in this process, so that the seed also covers rrcf's random cuts."""
    np.random.seed(0)
    with joblib.parallel_config(backend="sequential"):
        yield


def _data(rows: int, seed: int) -> np.ndarray:
    """Return clustered data with one obvious outlier at _OUTLIER_ROW."""
    data = np.random.RandomState(seed).normal(0, 1, (rows, 2))
    data[_OUTLIER_ROW] = [50.0, 50.0]
    return data


@pytest.mark.parametrize(
    "train_rows, predict_rows",
    [
        pytest.param(60, None, id="predict-the-input-data"),
        pytest.param(300, 100, id="new-data-same-size-as-train-sample"),
    ],
)
def test_rrcf_labels_match_input_rows(train_rows, predict_rows):
    """Labels refer to the rows passed in, not to the shuffled training sample."""
    train = _data(train_rows, seed=1)
    new = train if predict_rows is None else _data(predict_rows, seed=2)

    _, outliers, labels = identify_outliers_rrcf(train, new, contamination=0.01, num_trees=20)

    assert np.flatnonzero(labels == -1).tolist() == [_OUTLIER_ROW]
    np.testing.assert_array_equal(outliers, new[[_OUTLIER_ROW]])


def test_rrcf_predict_train_samples_uses_training_scores(monkeypatch):
    """Passing the training sample back reuses the scores computed by fit()."""
    train = _data(300, seed=1)
    clf, _, _ = identify_outliers_rrcf(train, train, num_trees=20)
    expected = clf.predict(None)
    monkeypatch.setattr(
        clf, "decision_function", lambda _: pytest.fail("scores were recomputed")
    )

    np.testing.assert_array_equal(clf.predict(clf.get_train_samples()), expected)


def test_rrcf_training_scores_cover_first_inserted_point():
    """Training scores come from the finished trees, not the partly built ones."""
    train = np.random.RandomState(1).normal(0, 1, (60, 2))
    train[0] = [50.0, 50.0]  # row 0 is drawn first, so it is inserted first

    clf, _, _ = identify_outliers_rrcf(train, train, contamination=0.01, num_trees=20)
    np.testing.assert_array_equal(clf.get_train_samples()[0], [50.0, 50.0])

    assert np.flatnonzero(clf.predict(None) == -1).tolist() == [0]
