# `MAPL_PythonCall`: calling Python from Fortran (design and implementation)

**Status:** implemented in `python/PythonCall/` on branch `feature/pchakrab/python-call`, not yet compiled, built or tested (see "Implementation"). `mapl_install_python_package` and `args%add_from_state` are not implemented.

## Motivation

`MAPL_PythonCall` is one MAPL call that science developers can use to run a plain Python function.

## Usage

```fortran
use mapl
type(MAPL_PythonArgs) :: args
call args%add('u', u, _RC)
call args%add('dtdt', dtdt, _RC)
call MAPL_PythonCall('pyMLINC.core', 'run', args, comm=comm, _RC)
```

```python
def run(u, dtdt, comm=None):
    dtdt[...] = model(u)
```

## Design

- `MAPL_PythonArgs%add` takes real32, real64, int32, int64 and logical values, from scalars up to rank 4. It records name, dtype, rank, shape and address. Arrays are shared with Python, not copied, and a non-contiguous array is an error. An array must stay allocated, at the same address, until the last call that uses `args`; the array dummy is `intent(inout)`, so an expression (whose temporary would not outlive `add`) is rejected at compile time. Python sees index 1 as 0 whatever the Fortran lower bounds are. A scalar is copied in and arrives as a plain Python `float`, `int` or `bool`, so Python cannot change the Fortran variable; values come back through arrays or `result=`. Logicals are passed as `int32`, because `c_bool` behaves differently across compilers; Fortran compilers also disagree on the value of `.true.`, so Python tests for non-zero and writes 1 or 0. The names `comm` and duplicate names are rejected.
- `MAPL_PythonArgs%add` also takes a `character(*)` value, which Python receives as a `str` (a copy, with trailing blanks removed), e.g. for a configuration path or a scheme name.
- `MAPL_PythonCall` has an optional `result=` argument: an int32, int64, real32, real64 or logical scalar that receives the function's return value. If `result=` is given and the function returns `None` or a value that cannot be converted to the type of `result`, `rc` is non-zero. Without `result=`, the return value is ignored.
- MAPL builds one C entry point, `mapl_python_call` (declared in `mapl_python_call.h`; it also takes the result, a check-only flag and an error-message buffer), and one cffi `.so`, `libmapl_python_call_cffi`, whose Python side is `MAPL_PythonCall/_bridge.py`. These import the user module and cache it, pass the arguments as numpy views in Fortran order, and call the function by keyword. A module that needs state between calls keeps it at module level.
- A Python exception prints its traceback with the rank and comes back to Fortran as a non-zero `rc`. Nothing calls `exit()`.
- `comm=` takes a Fortran communicator; Python receives it as an mpi4py communicator through `MPI.Comm.f2py`. mpi4py is imported only when `comm=` is given. *Unverified:* that `MPI.Comm.f2py` exists in the mpi4py version in use. The GEOSpyD environment loaded by `ifx-stack` (GEOSpyD 26.7.2-0, Python 3.14) has no mpi4py, so `comm=` fails there.
- FPE trapping (IEEE halting) is turned off while the interpreter starts and numpy is imported. The optional argument `fpe_off=.true.` turns it off for one call.
- `device=` (optional, `'cpu'` by default, or `'gpu'`, lower case) says where Python receives the arrays. With `'gpu'`, every array is copied to the GPU with `cupy.array(..., order="F")` before the call, the function receives cupy arrays, and after it returns the arrays it may write (all of them for an undeclared function, those declared `intent="out"` or `"inout"` otherwise) are copied back into the Fortran arrays with `cupy.asnumpy`. Scalars and strings are passed as on the CPU. cupy is imported only when `'gpu'` is given; without it, `rc` is non-zero. Inputs are not read-only on the GPU (cupy arrays have no `writeable` flag); a write to one is lost, not an error. Nothing is copied back if the function raises. Another value of `device` is an error. `MAPL_PythonCheck` has no `device=`. Fortran arrays already on the GPU (OpenACC, OpenMP offload) are not supported: the arrays are always copied from host memory.
- The CMake option `MAPL_ENABLE_PYTHON` (default OFF) turns the feature on. When it is off, `MAPL_PythonCall` is not built at all and the `MAPL` module does not provide it, so a component that calls it needs its own guard (see Build). An earlier version always built `MAPL.python_call` and returned an error from `MAPL_PythonCall` when the option was off, so that components needed no `#ifdef`; that was dropped so that a MAPL without Python carries none of it. Not implemented: a `mapl_install_python_package(...)` helper that installs a component's Python package. The package `MAPL_PythonCall` is installed to `lib/Python`, which must be on `PYTHONPATH`.
- Later, optionally: `args%add_from_state(state, names, rc)`, which fetches fields with `MAPL_StateGetPointer`.

## Argument checking

The generic `MAPL_PythonArgs%add` rejects an unsupported dtype or rank at compile time. Nothing at compile time checks the arguments against the Python function, so the following checks are made at run time.

- A Python function can declare its arguments with a decorator from the package `MAPL_PythonCall` installed with MAPL, e.g. `from MAPL_PythonCall import arg, mapl_function` and `@mapl_function(u=arg("f32", ("x", "y", "z")), dtdt=arg("f32", ("x", "y", "z"), intent="out"), path=arg(str))`. `numpy.typing.NDArray` is not used because it carries the dtype but not the rank or shape.
- Before calling a declared function, `mapl_python_call` checks that every declared name was passed and no undeclared name was passed, the dtype and rank of each array, and that each symbolic size (`x`, `y`, `z`) has the same value in every argument where it appears. A failure returns a non-zero `rc` with a message naming the function, the argument, and the expected and actual values, e.g. `run: dtdt has shape (360,181,72), expected (x,y,z) = (360,181,71)`. The check runs on the first call and the result is cached for that function and argument list.
- Arrays not declared `intent="out"` or `intent="inout"` are passed as read-only numpy views (`flags.writeable = False`), so a write to an input raises an error in Python and returns a non-zero `rc`.
- An undeclared function is called without these checks, as before.
- `MAPL_PythonCheck(module, func, args, rc)` imports the module and checks the declaration without calling the function (for an undeclared function, it checks only that the function exists), so a component can catch a mismatch during initialization rather than at the first call.

## Location

A new directory `python/PythonCall/` with target `MAPL.python_call`, added from `python/CMakeLists.txt` and exported through the `MAPL` module (`mapl/MAPL.F90`). `MAPL_Public_API.md` and `docs/ARCHITECTURE.md` are updated with it.

## Testing

`python/PythonCall/tests/Test_PythonCall.pf` (pFUnit, up to 2 processes) calls the functions in `tests/pycall_testpkg/funcs.py`, covering:

- a Python change to an array showing up in Fortran;
- each dtype and rank;
- scalars;
- a string argument;
- `result=` for each type, and the error when the function returns `None`;
- an exception reaching `rc`;
- the rank seen through `comm`;
- `device='cpu'`, and an unknown `device` being an error;
- each declaration check failing: a missing or undeclared name, a wrong dtype, a wrong rank, an inconsistent symbolic size;
- a write to a read-only input;
- `MAPL_PythonCheck` passing and failing without calling the function.

`tests/test_signature.py` tests the declaration checks with pytest, without Fortran. `tests/test_device.py` tests the copies to and from the GPU (`to_device`, `to_host` in `_bridge.py`); its tests skip without cupy or a GPU, except one that checks the error without cupy and skips when cupy is installed. Both tests exist only when `MAPL_ENABLE_PYTHON` is on. A component tests its Python functions on their own with pytest, using small arrays of the declared dtypes and shapes.

## Implementation

### Files

All paths are relative to the MAPL repository.

| File | Contents |
|---|---|
| `python/PythonCall/PythonCall.F90` | Module `mapl_PythonCall_mod`: `MAPL_PythonArgs` (`add`, `clear`), `MAPL_PythonCall`, `MAPL_PythonCheck`; the `bind(c)` types `PythonArgC` and `PythonResultC`; the `bind(c)` interfaces. |
| `python/PythonCall/PythonArgs_add_array.H` | Template for the 20 array specifics of `add` (5 dtypes, ranks 1 to 4), included once per specific with the macros `_SUB`, `_TYPE`, `_DTYPE`, `_RANK`, `_DIMS`, `_FIRST`, `_BITS`. The 5 scalar specifics and the string specific are written out. |
| `python/PythonCall/mapl_python_call.h` | C declarations: `mapl_python_arg_t`, `mapl_python_result_t`, `mapl_python_initialize`, `mapl_python_call`, the dtype codes. |
| `python/PythonCall/mapl_python_call_build.py` | cffi build script: `python mapl_python_call_build.py <header> <output_dir>` writes `libmapl_python_call_cffi.so` (`.dylib` on macOS) with a soname and an rpath to `libpython`. |
| `python/PythonCall/MAPL_PythonCall/` | Python package: `_bridge.py` (implementation of the two C functions), `signature.py` (`mapl_function`, `arg`, `ArgumentError`, the checks), `dtypes.py` (dtype codes). |
| `python/PythonCall/CMakeLists.txt` | Added only with `MAPL_ENABLE_PYTHON`. Target `MAPL.python_call` (shared, depends on `MAPL.utils`), the custom command that runs the build script, installation of the cffi library to `lib` and of the package to `lib/Python`. |
| `python/PythonCall/tests/` | `Test_PythonCall.pf`, `pycall_testpkg/funcs.py`, `test_signature.py`, `test_device.py`, `CMakeLists.txt` (ctests `MAPL.python_call.tests` and `MAPL.python_call.pytest`, both labelled `ESSENTIAL`). |

Changed files: the top `CMakeLists.txt` (option `MAPL_ENABLE_PYTHON` and, when it is ON, `add_definitions(-DMAPL_ENABLE_PYTHON)`), `python/CMakeLists.txt` (`add_subdirectory(PythonCall)` when the option is ON), `mapl/CMakeLists.txt` (`MAPL` depends on `MAPL.python_call` when the option is ON), `mapl/MAPL.F90` (`use mapl_PythonCall_mod` under `#ifdef MAPL_ENABLE_PYTHON`), `MAPL_Public_API.md`, `docs/ARCHITECTURE.md`, `CHANGELOG.md`. The existing `MAPL_PythonBridge` is not changed.

### Build

`MAPL_ENABLE_PYTHON` (default OFF) is defined in the top `CMakeLists.txt`, not in `python/PythonCall/CMakeLists.txt`, because `mapl/` is added before `python/` and must see it on the first configure. When it is OFF nothing of `MAPL_PythonCall` is built or installed: no `MAPL.python_call`, no cffi library, no tests, no `MAPL_PythonCall` Python package, and the `MAPL` module has no `MAPL_PythonArgs`, `MAPL_PythonCall` or `MAPL_PythonCheck`. A component that calls them therefore fails to compile against a MAPL built without the option, and needs its own guard (for example its own CMake option, or a test of `MAPL_ENABLE_PYTHON` in its CMake). The preprocessor macro `MAPL_ENABLE_PYTHON` is set with `add_definitions` in MAPL's top directory, so it is defined for MAPL sources only, not for components outside the MAPL tree. *Unverified:* whether the CMake variable `MAPL_ENABLE_PYTHON` is visible to a component built against an installed (external) MAPL; it is a cache variable of the same build when MAPL is built in the GEOSgcm tree.

`MAPL_ENABLE_PYTHON` and `BUILD_PYTHONBRIDGE` are independent: neither turns the other on, and `MAPL.python_call` uses only `MAPL.utils`, not `MAPL_PythonBridge`.

When the option is ON:

- `MAPL.python_call` is built and linked into `MAPL`. It links `libmapl_python_call_cffi` by soname, with `BUILD_RPATH` to the build directory, so every program that links `MAPL` needs `libmapl_python_call_cffi.so` and, through it, `libpython` at load time, even if it never calls `MAPL_PythonCall`.
- The cffi library (target `MAPL.python_call.cffi`) is built before `MAPL.python_call` by running `mapl_python_call_build.py` with `${Python3_EXECUTABLE}`.
- Build-time needs: Python3 (`find_package(Python3 COMPONENTS Interpreter REQUIRED)`) with cffi and numpy, `Python.h` and `libpython`, and the C compiler that cffi takes from Python's `sysconfig`.
- Run-time needs: `libpython`, numpy, the `MAPL_PythonCall` package on `PYTHONPATH`; mpi4py for `comm=`; cupy and a GPU for `device='gpu'`.
- Tests (with `PFUNIT_FOUND`): `MAPL.python_call.tests` (all of `Test_PythonCall.pf`, with `PYTHONPATH` set to the source tree) and `MAPL.python_call.pytest` (runs `test_signature.py` and `test_device.py`; nothing compiled).
- `MAPL_ENABLE_PYTHON` is also defined for every MAPL source; only `mapl/MAPL.F90` tests it.

#### Build artifacts

All of these exist only with `MAPL_ENABLE_PYTHON=ON`.

Build tree (`<bin>` is the binary directory of `python/PythonCall`):

| Artifact | When | Notes |
|---|---|---|
| `libMAPL.python_call.so` | always | *Inferred:* name and location from `esma_add_library` (`TYPE SHARED`). |
| `mapl_pythoncall_mod.mod` in `${esma_include}/MAPL.python_call` | always | `Fortran_MODULE_DIRECTORY` set by `esma_add_library`. *Inferred:* lower-case file name, as with ifx and gfortran. |
| `<bin>/cffi/libmapl_python_call_cffi.so` (`.dylib` on macOS) | always | Plus the generated C source and object files that cffi leaves in `<bin>/cffi`. |
| `MAPL.python_call.tests` executable and the Fortran generated from `Test_PythonCall.pf` in `<bin>/tests` | `PFUNIT_FOUND`, built by `build-tests` (the directory is `EXCLUDE_FROM_ALL`) | *Inferred:* names from `add_pfunit_ctest`. Test modules go to `${esma_include}/MAPL.python_call/tests`. |
| `__pycache__/` and `.pytest_cache/` in the source tree | when the tests run | By-products of importing from the source tree and of pytest, whose rootdir follows the path of `test_signature.py`, not the working directory (*Unverified:* the exact directory, which depends on any `pytest.ini`, `pyproject.toml`, `tox.ini` or `setup.cfg` above it). Both are gitignored. |

Install tree:

| Artifact | Notes |
|---|---|
| `lib/libMAPL.python_call.so`, `include/MAPL.python_call/mapl_pythoncall_mod.mod` | *Inferred:* installed by `esma_add_library`. |
| `lib/libmapl_python_call_cffi.so` | |
| `lib/Python/MAPL_PythonCall/` (`__init__.py`, `_bridge.py`, `dtypes.py`, `signature.py`) | Without `__pycache__`. |

Tests are not installed. *Unverified:* that the installed `libMAPL.python_call.so` has an rpath covering `lib`; if not, `LD_LIBRARY_PATH` must include `<install>/lib`.

### C interface

- `mapl_python_arg_t` holds the name (64 characters with the terminating null), dtype code, rank, shape (4 entries), data address, byte count (strings), and the value of a scalar (`ival` for integers and logicals, `rval` for reals). `PythonArgC` in `PythonCall.F90` has the same layout. Dtype codes: 0 none, 1 real32, 2 real64, 3 int32, 4 int64, 5 logical, 6 string; they are repeated in `mapl_python_call.h`, `PythonCall.F90` and `MAPL_PythonCall/dtypes.py`.
- `mapl_python_call(module, func, nargs, args, has_comm, fcomm, result, check_only, device, errmsg, errmsg_len)` (`device`: 0 CPU, 1 GPU, repeated in `mapl_python_call.h`, `PythonCall.F90` and `MAPL_PythonCall/dtypes.py`) returns 0 on success. On failure it prints the traceback with the rank to stderr, writes a one-line message into `errmsg`, which `MAPL_PythonCall` puts in its `_ASSERT` message, and returns non-zero.
- `mapl_python_initialize(errmsg, errmsg_len)` is called once, with FPE halting off, before the first call. It returns `0x4D41504C` on success instead of 0, because when the cffi init code fails (for example numpy cannot be imported), cffi prints "failed.  Returning 0." and returns 0 without running the function (checked in cffi 2.1.1, `_embedding.h`). Both functions are declared with `@ffi.def_extern(error=-1)`.

### Decisions made while implementing

- Lower bounds are not recorded, because an assumed-shape dummy has lower bounds 1. Python index 0 is always the first element.
- The array dummy of `add` is `intent(inout), target`, so an expression is rejected at compile time. A consequence is that an `intent(in)` array cannot be passed.
- A non-contiguous array (checked with `is_contiguous`) and a logical whose storage size is not 32 bits are errors in `add`. A zero-size array is passed with a null address and arrives as an empty array.
- A string is copied into the item and its address is taken only at call time, because growing the item list copies the items.
- `MAPL_PythonCall` and `MAPL_PythonCheck` take `module` and `func` as `character(*)`; the arguments after `args` need keywords (`KeywordEnforcer`). `result=` is `class(*)`, so an unsupported type is a run-time error, not a compile-time one.
- `result=` is strict: an integer result needs a Python integer (not `bool`, not `float`) within range, a real result needs a real or integer (not `bool`), a logical result needs a `bool`.
- `MAPL_PythonCheck` on a function without a declaration succeeds if the module and function exist.
- The cffi library is built with `${Python3_EXECUTABLE}` directly. The existing bridge runs its build script under `mpiexec -np 1`; *Unverified:* whether that is needed on NCCS login nodes.
- The cffi library is linked by name (`-lmapl_python_call_cffi` with a soname) so the build path is not recorded in `MAPL.python_call`; the build directory is added to the `BUILD_RPATH` of `MAPL.python_call`.

### Checks made without building

- The cffi installed in GEOSpyD 26.7.2-0 (Python 3.14) is 2.1.1: `recompile` changes into `tmpdir` and a `.*` target becomes `.so` or `.dylib`, so the library is written to `${CMAKE_CURRENT_BINARY_DIR}/cffi`. The embedded interpreter is started with `Py_InitializeEx(0)`, as in the pyMLINC and gtFV3 interfaces. setuptools, numpy and pytest are installed there; mpi4py is not.
- pFUnit 4.22 (Baselibs 8.34.0, ifx): `MpiTestMethod` has `getMpiCommunicator`, `getProcessRank` and `getNumProcesses`; the parser recognises `@assert...` only at the start of a line (`re.match(r'\s*@assert...')`), so every assertion in `Test_PythonCall.pf` is on its own line.
- No other MAPL code defines `MAPL_PythonCall`, `MAPL_PythonArgs`, `MAPL_PythonCheck` or `MAPL_ENABLE_PYTHON`, and `PythonArgs_add_array.H`'s macro names are not defined in `include/`.

### Not done

- Nothing has been compiled, built or run, including the Python files.
- `mapl_install_python_package`, `args%add_from_state`.
- `MAPL.python_call.tests` with `MAPL_ENABLE_PYTHON` needs mpi4py for `test_comm`; in the GEOSpyD environment above it will fail.
- pyMLINC and gtFV3 are not changed to use `MAPL_PythonCall`.

## First users

- pyMLINC (GEOSgcm_GridComp, `GEOSmkiau_GridComp/pyMLINC`): replaces `interface/*` and the `.so` part of `pyMLINC.cmake`.
- gtFV3 (FVdycoreCubed_GridComp, `geos-gtfv3/`): `args` is built once at init and reused every timestep; this replaces the `BUILD_GEOS_GTFV3_INTERFACE` `.so` block.
