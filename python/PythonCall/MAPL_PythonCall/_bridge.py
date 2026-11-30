"""Implementation of the C functions in mapl_python_call.h.

Called only from the cffi embedding library (mapl_python_call_build.py).
Every function returns 0 on success; on failure it prints the traceback,
writes a one-line message into ``errmsg`` and returns non-zero. Nothing here
calls ``exit()``.
"""

import importlib
import numbers
import sys
import traceback

import numpy as np

from . import dtypes
from .signature import ArgInfo, signature_of

_INT_RANGE = {
    dtypes.INT32: (-(2**31), 2**31 - 1),
    dtypes.INT64: (-(2**63), 2**63 - 1),
}

_modules = {}

# If the cffi init code fails, cffi returns 0 without running initialize, so
# success is a value that cannot be confused with that (PythonCall.F90 INIT_OK).
INIT_OK = 0x4D41504C


def initialize(ffi, errmsg, errmsg_len):
    # The first call into the library starts the interpreter and imports this
    # module (and numpy); the Fortran caller makes this call with FPE halting
    # off, because numpy can raise floating-point exceptions while importing.
    return INIT_OK


def call(ffi, module, func, nargs, args, has_comm, fcomm, result, check_only,
         device, errmsg, errmsg_len):
    where = "MAPL_PythonCall"
    try:
        module_name = ffi.string(module).decode()
        func_name = ffi.string(func).decode()
        where = f"{module_name}.{func_name}"
        function = _get_function(module_name, func_name)
        descs = [args[i] for i in range(nargs)]
        infos = [_info(ffi, d) for d in descs]

        signature = signature_of(function)
        if signature is not None:
            signature.check(func_name, infos)
        if check_only:
            return 0

        kwargs = {}
        writable_names = []
        for d, info in zip(descs, infos):
            writable = signature is None or signature.writable(info.name)
            kwargs[info.name] = _value(ffi, d, info, writable)
            if writable:
                writable_names.append(info.name)

        if device == dtypes.DEVICE_GPU:
            host = kwargs
            kwargs = to_device(host)
        elif device != dtypes.DEVICE_CPU:
            raise ValueError(f"unknown device code {device}")

        if has_comm:
            kwargs["comm"] = _comm(fcomm)

        value = function(**kwargs)

        if device == dtypes.DEVICE_GPU:
            to_host(kwargs, host, writable_names)

        if result.dtype != dtypes.NONE:
            _store_result(result, value, func_name)
        return 0
    except Exception as err:
        return _fail(ffi, where, err, errmsg, errmsg_len)


def _get_function(module_name, func_name):
    module = _modules.get(module_name)
    if module is None:
        module = importlib.import_module(module_name)
        _modules[module_name] = module
    function = getattr(module, func_name)
    if not callable(function):
        raise TypeError(f"{module_name}.{func_name} is not callable")
    return function


def _info(ffi, d):
    name = ffi.string(d.name).decode()
    shape = tuple(int(d.shape[k]) for k in range(d.rank))
    return ArgInfo(name, int(d.dtype), shape)


def _value(ffi, d, info, writable):
    dtype = info.dtype
    if dtype == dtypes.STRING:
        if d.nbytes == 0:
            return ""
        return ffi.unpack(ffi.cast("char *", d.data), d.nbytes).decode()
    if not info.shape:
        if dtype in (dtypes.REAL32, dtypes.REAL64):
            return float(d.rval)
        if dtype == dtypes.LOGICAL:
            return bool(d.ival)
        return int(d.ival)

    np_dtype = dtypes.NUMPY[dtype]
    if d.data == ffi.NULL:
        array = np.zeros(info.shape, dtype=np_dtype, order="F")
    else:
        nbytes = int(np.prod(info.shape)) * np.dtype(np_dtype).itemsize
        buffer = ffi.buffer(d.data, nbytes)
        array = np.frombuffer(buffer, dtype=np_dtype).reshape(info.shape, order="F")
    if not writable:
        array.flags.writeable = False
    return array


def _comm(fcomm):
    from mpi4py import MPI

    return MPI.Comm.f2py(fcomm)


def _cupy():
    try:
        import cupy
    except ImportError as err:
        raise ImportError(f"device='gpu' needs cupy: {err}") from err
    return cupy


def to_device(host):
    """Copy every numpy array in host (name -> value) to the GPU, keeping Fortran order.

    Scalars and strings are returned unchanged. Read-only inputs become
    writable cupy arrays; writes to them are not copied back.
    """
    cp = _cupy()
    return {
        name: cp.array(value, order="F") if isinstance(value, np.ndarray) else value
        for name, value in host.items()
    }


def to_host(device_args, host, names):
    """Copy the arrays called names from device_args back into the numpy arrays in host."""
    cp = _cupy()
    for name in names:
        target = host[name]
        if isinstance(target, np.ndarray):
            target[...] = cp.asnumpy(device_args[name])


def _store_result(result, value, func_name):
    kind = result.dtype
    if value is None:
        raise TypeError(f"{func_name} returned None, but result= was given")
    if kind in (dtypes.REAL32, dtypes.REAL64):
        if isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Real):
            raise TypeError(f"{func_name} returned {type(value).__name__}, expected a real")
        result.rval = float(value)
    elif kind in (dtypes.INT32, dtypes.INT64):
        if isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Integral):
            raise TypeError(f"{func_name} returned {type(value).__name__}, expected an int")
        low, high = _INT_RANGE[kind]
        if not low <= int(value) <= high:
            raise OverflowError(f"{func_name} returned {value}, out of range for {dtypes.NAMES[kind]}")
        result.ival = int(value)
    elif kind == dtypes.LOGICAL:
        if not isinstance(value, (bool, np.bool_)):
            raise TypeError(f"{func_name} returned {type(value).__name__}, expected a bool")
        result.ival = 1 if value else 0
    else:
        raise ValueError(f"unknown result dtype {kind}")


def _rank():
    try:
        from mpi4py import MPI

        return MPI.COMM_WORLD.Get_rank()
    except Exception:
        return "?"


def _fail(ffi, where, err, errmsg, errmsg_len):
    print(
        f"\n == == (rank {_rank()}) Error in Python ({where}): == ==\n{traceback.format_exc()}",
        file=sys.stderr,
        flush=True,
    )
    message = f"{where}: {type(err).__name__}: {err}".encode(errors="replace")
    n = max(0, min(len(message), errmsg_len - 1))
    if errmsg_len > 0:
        ffi.memmove(errmsg, message[:n], n)
        errmsg[n] = b"\0"
    return 1
