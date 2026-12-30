"""Simulated networks with known effects. No test needs the internet."""

import pytest

from partner_network.data import load
from partner_network.simulate import simulate


@pytest.fixture(scope="session")
def sim():
    return simulate(seed=7, n=6000)


@pytest.fixture(scope="session")
def case():
    return load()
