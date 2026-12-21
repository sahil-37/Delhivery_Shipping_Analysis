from pathlib import Path

import pytest

from lastmile import data

ROOT = Path(__file__).resolve().parents[1]


@pytest.fixture(scope="session")
def panel():
    return data.load_panel()


@pytest.fixture(scope="session")
def root():
    return ROOT
