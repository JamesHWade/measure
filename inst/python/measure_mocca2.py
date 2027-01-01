"""Small bridge between the R package measure and MOCCA2.

Every numerical step is a call to a public MOCCA2 function. This file adds only
what MOCCA2 leaves out of its return values: warnings raised while fitting, and
a fixed seed for the spectral clustering that picks starting spectra.

Arrays arrive as [time, wavelength] and are turned to MOCCA2's
[wavelength, time] order here.
"""

import contextlib
import warnings
from importlib import metadata

import numpy as np

from mocca2 import estimate_baseline, find_peaks
from mocca2.deconvolution import peak_models
from mocca2.deconvolution.deconvolve import deconvolve_fixed
from mocca2.deconvolution.fit_peak_model import fit_peak_model

MODELS = {
    "bigaussian": peak_models.BiGaussian,
    "bigaussian_tailing": peak_models.BiGaussianTailing,
    "fraser_suzuki": peak_models.FraserSuzuki,
    "bemg": peak_models.Bemg,
}


def versions():
    """Versions of the packages that decide the numbers."""
    return {
        name: metadata.version(name)
        for name in ("mocca2", "numpy", "scipy", "scikit-learn")
    }


@contextlib.contextmanager
def _seeded(seed):
    state = np.random.get_state()
    np.random.seed(int(seed))
    try:
        yield
    finally:
        np.random.set_state(state)


def _fit_result(concs, spectra, caught):
    messages = list(dict.fromkeys(str(w.message) for w in caught))
    return {
        "profiles": np.asarray(concs).T,
        "spectra": np.asarray(spectra),
        "converged": not any("failed to converge" in m for m in messages),
        "messages": messages,
    }


def deconvolve(data, n_components, shape, relax, seed):
    """Fit a fixed number of components with mocca2's deconvolve_fixed()."""
    y = np.array(data, dtype=float).T
    with _seeded(seed), warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        concs, spectra, _ = deconvolve_fixed(
            y, int(n_components), MODELS[shape](), bool(relax)
        )
    return _fit_result(concs, spectra, caught)


def refit(data, spectra, profiles, shape):
    """Refit profiles with the spectra held fixed, as refine_peaks() does."""
    y = np.array(data, dtype=float).T
    fixed = np.array(spectra, dtype=float, ndmin=2)
    start = np.array(profiles, dtype=float, ndmin=2).T
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        concs, _, _ = fit_peak_model(
            y, MODELS[shape](), fixed, adjust_spectra=False, initial_concs=start
        )
    return _fit_result(concs, fixed, caught)


def baseline(data, method, smoothness, p):
    """Baseline at each wavelength from mocca2's estimate_baseline()."""
    y = np.array(data, dtype=float).T
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        out = estimate_baseline(y, method=method, smoothness=smoothness, p=p)
    return {
        "baseline": out.T,
        "messages": list(dict.fromkeys(str(w.message) for w in caught)),
    }


def peaks(trace, settings):
    """Peak windows from mocca2's find_peaks(), with zero-based positions.

    In 0.1.18 merging can drop the leftmost peak, so the maxima found without
    merging are returned too.
    """
    y = np.array(trace, dtype=float)
    found = find_peaks(y, **settings)
    unmerged = find_peaks(
        y, **{**settings, "merge_overlapping": False, "split_threshold": None}
    )
    return {
        "left": [int(p.left) for p in found],
        "right": [int(p.right) for p in found],
        "maxima": [[int(m) for m in p.all_maxima] for p in found],
        "detected": [int(p.maximum) for p in unmerged],
    }
