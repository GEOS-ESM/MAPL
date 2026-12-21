"""pytest for device='gpu' in MAPL_PythonCall._bridge (no Fortran needed)."""

import importlib.util

import numpy as np
import pytest

from MAPL_PythonCall._bridge import to_device, to_host

HAVE_CUPY = importlib.util.find_spec("cupy") is not None


def _cupy_with_gpu():
    cp = pytest.importorskip("cupy")
    try:
        if cp.cuda.runtime.getDeviceCount() < 1:
            pytest.skip("no GPU")
    except cp.cuda.runtime.CUDARuntimeError:
        pytest.skip("no GPU")
    return cp


@pytest.mark.skipif(HAVE_CUPY, reason="cupy is installed")
def test_gpu_without_cupy_is_error():
    with pytest.raises(ImportError, match="device='gpu' needs cupy"):
        to_device({"x": np.zeros(2, dtype=np.float32)})


def _host():
    x = np.zeros((3, 4), dtype=np.float32, order="F")
    y = np.ones((3, 4), dtype=np.float64, order="F")
    y.flags.writeable = False
    return {"x": x, "y": y, "n": 3, "s": "abc"}


def test_to_device_copies_arrays_only():
    cp = _cupy_with_gpu()
    host = _host()
    dev = to_device(host)
    assert isinstance(dev["x"], cp.ndarray)
    assert isinstance(dev["y"], cp.ndarray)
    assert dev["x"].flags.f_contiguous
    assert dev["x"].dtype == np.float32
    assert dev["y"].dtype == np.float64
    assert dev["x"].shape == (3, 4)
    assert dev["n"] == 3
    assert dev["s"] == "abc"


def test_to_host_copies_only_named_arrays():
    _cupy_with_gpu()
    host = _host()
    dev = to_device(host)
    dev["x"] += 1
    dev["y"] += 1
    to_host(dev, host, ["x", "n", "s"])
    assert np.all(host["x"] == 1)
    assert np.all(host["y"] == 1)


def test_fortran_index_order_is_kept():
    cp = _cupy_with_gpu()
    host = {"x": np.zeros((2, 3), dtype=np.int32, order="F")}
    dev = to_device(host)
    i, j = cp.indices(dev["x"].shape)
    dev["x"][...] = 10 * i + j
    to_host(dev, host, ["x"])
    i, j = np.indices(host["x"].shape)
    assert np.array_equal(host["x"], 10 * i + j)
