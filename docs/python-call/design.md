# `MAPL_PythonCall`: calling Python from Fortran (design and implementation)

**Status:** implemented in `python/PythonCall/`. Built with ifx (Debug) in the GEOSgcm tree, where `MAPL.python_call.tests` and `MAPL.python_call.pytest` passed, before `API.F90` and the opaque `MAPL_PythonArgs` were added; those later changes have not been built or tested.

Not done, or to look into:

- Build and test `API.F90` and the opaque `MAPL_PythonArgs` (`MAPL_PythonAddArg`, `MAPL_PythonClearArgs`).
- A `mapl_install_python_package(...)` helper that installs a component's Python package.
- Optionally, a procedure that adds the fields named in a list from a state, fetched with `MAPL_StateGetPointer`.
- Change pyMLINC and gtFV3 to use `MAPL_PythonCall` (see "First users").
- Adding several arguments in one call (a list form of `MAPL_PythonAddArg`), e.g. a generic `py_arg(name, x)` function that builds one argument and a `MAPL_PythonAddArg` specific that takes an array of them.

## Motivation

`MAPL_PythonCall` is one MAPL call that science developers can use to run a plain Python function.

## Usage

```fortran
use mapl
type(MAPL_PythonArgs) :: args
call MAPL_PythonAddArg(args, 'u', u, _RC)
call MAPL_PythonAddArg(args, 'dtdt', dtdt, _RC)
call MAPL_PythonCall('pyMLINC.core', 'run', args, comm=comm, _RC)
```

```python
def run(u, dtdt, comm=None):
    dtdt[...] = model(u)
```

## API

`use mapl` provides these names only when MAPL is built with `MAPL_ENABLE_PYTHON=ON` (see "Build").

| Name | Kind | What it does |
|---|---|---|
| `MAPL_PythonArgs` | type | Opaque list of named arguments: they are added only with `MAPL_PythonAddArg` and removed only with `MAPL_PythonClearArgs`. |
| `MAPL_PythonAddArg(args, name, x, rc)` | generic | Adds one argument (see "Adding arguments"). |
| `MAPL_PythonClearArgs(args)` | generic | Removes all arguments, so `args` can be reused. |
| `MAPL_PythonCall(module, func, args, comm=, result=, fpe_off=, device=, rc=)` | subroutine | Imports `module` (once; it is cached) and calls `func` with the arguments by keyword. |
| `MAPL_PythonCheck(module, func, args, rc)` | subroutine | Checks `args` against the function without calling it (see "Argument checking"). |

`module` and `func` are `character(*)`. The arguments after `args` of `MAPL_PythonCall` need keywords (`KeywordEnforcer`). A Python module that needs state between calls keeps it at module level.

### Adding arguments

- Types: real32, real64, int32, int64 and logical, from scalars up to rank 4, and `character(*)`. An unsupported dtype or rank is rejected at compile time.
- Arrays are shared with Python, not copied: `MAPL_PythonAddArg` records name, dtype, rank, shape and address, and Python gets a numpy view in Fortran order.
  - The array must stay allocated, at the same address, until the last call that uses `args`.
  - The array dummy is `intent(inout), target`, so an expression (whose temporary would not outlive `MAPL_PythonAddArg`) is rejected at compile time. A consequence is that an `intent(in)` array cannot be passed.
  - A non-contiguous array (checked with `is_contiguous`) is an error.
  - Lower bounds are not recorded, because an assumed-shape dummy has lower bounds 1: Python index 0 is always the first element, whatever the Fortran lower bounds are.
  - A zero-size array is passed with a null address and arrives as an empty array.
- A scalar is copied in and arrives as a plain Python `float`, `int` or `bool`, so Python cannot change the Fortran variable; values come back through arrays or `result=`.
- Logicals are passed as `int32`, because `c_bool` behaves differently across compilers. Fortran compilers also disagree on the value of `.true.`, so Python tests for non-zero and writes 1 or 0. A logical whose storage size is not 32 bits is an error.
- A string arrives as a Python `str` (a copy, with trailing blanks removed), e.g. for a configuration path or a scheme name. It is copied into the item, and its address is taken only at call time, because growing the item list copies the items.
- The name `comm` and duplicate names are rejected.

### Why only intrinsic types

Derived types are not passed; a Python object such as a dataclass of inputs is built on the Python side, in a small wrapper that takes the named arrays and calls the package.

- Simpler: one generic `MAPL_PythonAddArg` covers every function, because each argument is a name, a dtype, a shape and an address. Fortran has no reflection, so a derived type would need its own add routine or a `bind(c)` mirror with a matching struct in C and Python, and a `bind(c)` type cannot have `allocatable` or `pointer` components, which model fields usually are.
- Less fragile: mirroring a Python class in a Fortran type means keeping two definitions in step by hand, and a mismatch in field order or kind would go unnoticed. Named arguments are matched by name and checked against the `@mapl_function` declaration (see "Argument checking"), and a change to the Python class touches only the wrapper, not Fortran.

### Optional arguments of `MAPL_PythonCall`

`MAPL_PythonCheck` takes none of these.

| Argument | Meaning |
|---|---|
| `comm=` | A Fortran communicator; Python receives it as an mpi4py communicator through `MPI.Comm.f2py`. mpi4py is imported only when `comm=` is given. *Unverified:* that `MPI.Comm.f2py` exists in the mpi4py version in use. The GEOSpyD environment loaded by `ifx-stack` (GEOSpyD 26.7.2-0, Python 3.14) has no mpi4py, so `comm=` fails there. |
| `result=` | An int32, int64, real32, real64 or logical scalar that receives the function's return value. It is `class(*)`, so an unsupported type is a run-time error, not a compile-time one. The conversion is strict: an integer needs a Python integer (not `bool`, not `float`) within range, a real needs a real or integer (not `bool`), a logical needs a `bool`. `None` or a value that cannot be converted gives a non-zero `rc`. Without `result=`, the return value is ignored. |
| `fpe_off=.true.` | Turns FPE trapping (IEEE halting) off for this call. It is always off while the interpreter starts and numpy is imported. |
| `device=` | Where Python receives the arrays: `'cpu'` (default) or `'gpu'`, lower case; another value is an error. With `'gpu'`, every array is copied to the GPU with `cupy.array(..., order="F")` before the call and the function receives cupy arrays; after it returns, the arrays it may write (all of them for an undeclared function, those declared `intent="out"` or `"inout"` otherwise) are copied back into the Fortran arrays with `cupy.asnumpy`. Nothing is copied back if the function raises. Scalars and strings are passed as on the CPU. cupy is imported only for `'gpu'`; without it, `rc` is non-zero. Inputs are not read-only on the GPU (cupy arrays have no `writeable` flag), so a write to one is lost, not an error. Fortran arrays already on the GPU (OpenACC, OpenMP offload) are not supported: the arrays are always copied from host memory. |

### Errors

A Python exception prints its traceback with the rank to stderr and comes back to Fortran as a non-zero `rc`, with a one-line message in the `_ASSERT` message. Nothing calls `exit()`.

## Argument checking

The generic `MAPL_PythonAddArg` rejects an unsupported dtype or rank at compile time. Nothing at compile time checks the arguments against the Python function, so the following checks are made at run time.

- A Python function can declare its arguments with a decorator from the package `MAPL_PythonCall` installed with MAPL, e.g. `from MAPL_PythonCall import arg, mapl_function` and `@mapl_function(u=arg("f32", ("x", "y", "z")), dtdt=arg("f32", ("x", "y", "z"), intent="out"), path=arg(str))`. `numpy.typing.NDArray` is not used because it carries the dtype but not the rank or shape.
- Before calling a declared function, `mapl_python_call` checks that every declared name was passed and no undeclared name was passed, the dtype and rank of each array, and that each symbolic size (`x`, `y`, `z`) has the same value in every argument where it appears. A failure returns a non-zero `rc` with a message naming the function, the argument, and the expected and actual values, e.g. `run: dtdt has shape (360,181,72), expected (x,y,z) = (360,181,71)`. The check runs on the first call and the result is cached for that function and argument list.
- Arrays not declared `intent="out"` or `intent="inout"` are passed as read-only numpy views (`flags.writeable = False`), so a write to an input raises an error in Python and returns a non-zero `rc`.
- An undeclared function is called without these checks, as before.
- `MAPL_PythonCheck(module, func, args, rc)` imports the module and checks the declaration without calling the function (for an undeclared function, it checks only that the function exists), so a component can catch a mismatch during initialization rather than at the first call.

## How it works

- MAPL builds one C entry point, `mapl_python_call`, declared in `mapl_python_call.h`, and one cffi library, `libmapl_python_call_cffi`, whose Python side is `MAPL_PythonCall/_bridge.py`. These import the user module and cache it, pass the arguments as numpy views in Fortran order, and call the function by keyword.
- `mapl_python_arg_t` holds the name (64 characters with the terminating null), dtype code, rank, shape (4 entries), data address, byte count (strings), and the value of a scalar (`ival` for integers and logicals, `rval` for reals). `PythonArgC` in `PythonCall.F90` has the same layout.
- Codes, repeated in `mapl_python_call.h`, `PythonCall.F90` and `MAPL_PythonCall/dtypes.py`: dtype 0 none, 1 real32, 2 real64, 3 int32, 4 int64, 5 logical, 6 string; device 0 CPU, 1 GPU.
- `mapl_python_call(module, func, nargs, args, has_comm, fcomm, result, check_only, device, errmsg, errmsg_len)` returns 0 on success. On failure it prints the traceback with the rank to stderr, writes a one-line message into `errmsg`, which `MAPL_PythonCall` puts in its `_ASSERT` message, and returns non-zero.
- `mapl_python_initialize(errmsg, errmsg_len)` is called once, with FPE halting off, before the first call. It returns `0x4D41504C` on success instead of 0, because when the cffi init code fails (for example numpy cannot be imported), cffi prints "failed.  Returning 0." and returns 0 without running the function (checked in cffi 2.1.1, `_embedding.h`). Both functions are declared with `@ffi.def_extern(error=-1)`.

## Interpreter lifetime

- There is one interpreter per process (so one per MPI rank that calls Python). It starts at the first `MAPL_PythonCall` or `MAPL_PythonCheck` in the process, not at program start, and lives until the process exits. The `save`d flag `python_initialized` in `PythonCall.F90` makes the start-up run once.
- Nothing finalizes it: neither `MAPL_PythonCall` nor cffi (`_embedding.h` calls `Py_InitializeEx(0)` and never `Py_Finalize`) calls `Py_Finalize`. This is deliberate: numpy, torch and most C extensions do not support finalizing and restarting the interpreter in one process, and finalizing while torch or CUDA threads run can hang or crash. The operating system frees the memory, files and GPU contexts at exit.
- Each module is imported once and cached in `_bridge._modules`, so the module and everything it imports stay loaded, and module-level state (globals, caches, a loaded model, memory held by torch's allocator) persists from one call to the next for the life of the process. A function that is expensive to set up can therefore do it once and keep it at module level.
- The array arguments are views of the Fortran memory, valid only during the call. Python must not keep a reference to one after the function returns; it copies (`np.array(x)`) what it needs to keep.
- Because the interpreter is not finalized, Python `atexit` handlers and `__del__` methods do not run at exit, and output left in `sys.stdout` or `sys.stderr` buffers can be lost (in a batch job stdout is usually block-buffered); print with `flush=True` where it matters.
- If a user needs those, a `MAPL_PythonFinalize` could flush `sys.stdout` and `sys.stderr` and run `atexit._run_exitfuncs()`, without `Py_Finalize`, and do nothing if the interpreter was never started. It would be called once per process by whatever owns the process lifetime: `MaplFramework`'s `finalize` (`mapl/MaplFramework.F90`, reached from `MAPL_Finalize`) in the model, and the program itself in a standalone executable. A component's Finalize is the wrong place, because components share the interpreter. It is not implemented; no current user needs it.

## Build

The CMake option `MAPL_ENABLE_PYTHON` (default OFF) turns the feature on. It is defined in the top `CMakeLists.txt`, not in `python/PythonCall/CMakeLists.txt`, because `mapl/` is added before `python/` and must see it on the first configure. It is independent of `BUILD_PYTHONBRIDGE`: neither turns the other on, and `MAPL.python_call` uses only `MAPL.utils`, not `MAPL_PythonBridge`.

When it is OFF, nothing of `MAPL_PythonCall` is built or installed: no `MAPL.python_call`, no cffi library, no tests, no `MAPL_PythonCall` Python package, and the `MAPL` module has no `MAPL_PythonArgs`, `MAPL_PythonAddArg`, `MAPL_PythonClearArgs`, `MAPL_PythonCall` or `MAPL_PythonCheck`. A component that calls them therefore fails to compile against a MAPL built without the option, and needs its own guard (for example its own CMake option, or a test of `MAPL_ENABLE_PYTHON` in its CMake). The preprocessor macro `MAPL_ENABLE_PYTHON` is set with `add_definitions` in MAPL's top directory, so it is defined for every MAPL source (only `mapl/MAPL.F90` tests it) and not for components outside the MAPL tree. *Unverified:* whether the CMake variable `MAPL_ENABLE_PYTHON` is visible to a component built against an installed (external) MAPL; it is a cache variable of the same build when MAPL is built in the GEOSgcm tree.

When it is ON:

- `MAPL.python_call` is built and linked into `MAPL`. It links `libmapl_python_call_cffi` by name (`-lmapl_python_call_cffi`, with a soname), so the build path is not recorded in it; the build directory is in its `BUILD_RPATH`. Every program that links `MAPL` therefore needs `libmapl_python_call_cffi.so` and, through it, `libpython` at load time, even if it never calls `MAPL_PythonCall`.
- The cffi library (target `MAPL.python_call.cffi`) is built before `MAPL.python_call` by running `mapl_python_call_build.py` with `${Python3_EXECUTABLE}` directly. The existing bridge runs its build script under `mpiexec -np 1`; *Unverified:* whether that is needed on NCCS login nodes.
- Build-time needs: Python3 (`find_package(Python3 COMPONENTS Interpreter REQUIRED)`) with cffi and numpy, `Python.h` and `libpython`, and the C compiler that cffi takes from Python's `sysconfig`.
- Run-time needs: `libpython`, numpy, the `MAPL_PythonCall` package (installed to `lib/Python`) on `PYTHONPATH`; mpi4py for `comm=`; cupy and a GPU for `device='gpu'`.

### Build artifacts

All of these exist only with `MAPL_ENABLE_PYTHON=ON`.

Build tree (`<bin>` is the binary directory of `python/PythonCall`):

| Artifact | When | Notes |
|---|---|---|
| `libMAPL.python_call.so` in the build's `lib` directory | always | From `esma_add_library` (`TYPE SHARED`); seen in the ifx build. |
| `mapl_pythoncall_mod.mod` and `mapl_pythoncall_api.mod` in `${esma_include}/MAPL.python_call` | always | `Fortran_MODULE_DIRECTORY` set by `esma_add_library`. Lower-case `mapl_pythoncall_mod.mod` seen in the ifx build; *Inferred:* `mapl_pythoncall_api.mod`, which has not been built yet. |
| `<bin>/cffi/libmapl_python_call_cffi.so` (`.dylib` on macOS) | always | Plus the generated C source and object files that cffi leaves in `<bin>/cffi`. |
| `MAPL.python_call.tests` executable and the Fortran generated from `Test_PythonCall.pf` in `<bin>/tests` | `PFUNIT_FOUND`, built by `build-tests` (the directory is `EXCLUDE_FROM_ALL`) | Names from `add_pfunit_ctest`; seen in the ifx build. Test modules (`test_pythoncall.mod`, `wraptest_pythoncall.mod`, `loader.mod`) go to `${esma_include}/MAPL.python_call/tests`. |
| `__pycache__/` in the source tree | when the tests run | By-product of importing from the source tree; gitignored by `python/.gitignore`. |
| `.pytest_cache/` | when `MAPL.python_call.pytest` runs | Placed in pytest's rootdir, not the working directory. In the GEOSgcm tree it was found at the fixture root, outside the MAPL repository (*Unverified:* why pytest chose that rootdir). pytest writes a `.gitignore` into it, so git ignores it. |

Install tree:

| Artifact | Notes |
|---|---|
| `lib/libMAPL.python_call.so`, `include/MAPL.python_call/mapl_pythoncall_mod.mod` and `mapl_pythoncall_api.mod` | Installed by `esma_add_library`; seen in the ifx install except `mapl_pythoncall_api.mod` (not built yet). |
| `lib/libmapl_python_call_cffi.so` | |
| `lib/Python/MAPL_PythonCall/` (`__init__.py`, `_bridge.py`, `dtypes.py`, `signature.py`) | Without `__pycache__`. |

Tests are not installed; only an empty `include/MAPL.python_call/tests` directory is. The installed `libMAPL.python_call.so` needs `libmapl_python_call_cffi.so` and has `$ORIGIN/../lib` in its `RUNPATH` (`readelf -d` of the ifx install), so it finds the cffi library in `lib` without `LD_LIBRARY_PATH`.

## Testing

The tests exist only with `MAPL_ENABLE_PYTHON=ON` and `PFUNIT_FOUND`. Both ctests are labelled `ESSENTIAL` and run with `PYTHONPATH` set to the source tree.

`MAPL.python_call.tests` runs all of `python/PythonCall/tests/Test_PythonCall.pf` (pFUnit, serial, run without `mpirun`, without MPI or mpi4py, so `comm=` itself is not tested). It calls the functions in `tests/pycall_testpkg/funcs.py`, covering:

- a Python change to an array showing up in Fortran;
- each dtype and rank;
- scalars;
- a string argument;
- `result=` for each type, and the error when the function returns `None`;
- an exception reaching `rc`;
- `comm` rejected as an argument name;
- `device='cpu'`, and an unknown `device` being an error;
- each declaration check failing: a missing or undeclared name, a wrong dtype, a wrong rank, an inconsistent symbolic size;
- a write to a read-only input;
- `MAPL_PythonCheck` passing and failing without calling the function.

`MAPL.python_call.pytest` runs two pytest files; nothing is compiled. `tests/test_signature.py` tests the declaration checks without Fortran. `tests/test_device.py` tests the copies to and from the GPU (`to_device`, `to_host` in `_bridge.py`); its tests skip without cupy or a GPU, except one that checks the error without cupy and skips when cupy is installed.

A component tests its Python functions on their own with pytest, using small arrays of the declared dtypes and shapes.

## Files

All paths are relative to the MAPL repository.

| File | Contents |
|---|---|
| `python/PythonCall/PythonCall.F90` | Module `mapl_PythonCall_mod`: `PythonArgs` (opaque), `PythonAddArg`, `PythonClearArgs`, `PythonCall`, `PythonCheck`; the `bind(c)` types `PythonArgC` and `PythonResultC`; the `bind(c)` interfaces. |
| `python/PythonCall/API.F90` | Module `mapl_PythonCall_api`: re-exports those five names with the `MAPL_` prefix. |
| `python/PythonCall/PythonArgs_add_array.H` | Template for the 20 array specifics of `PythonAddArg` (5 dtypes, ranks 1 to 4), included once per specific with the macros `_SUB`, `_TYPE`, `_DTYPE`, `_RANK`, `_DIMS`, `_FIRST`, `_BITS`. The 5 scalar specifics and the string specific are written out. |
| `python/PythonCall/mapl_python_call.h` | C declarations: `mapl_python_arg_t`, `mapl_python_result_t`, `mapl_python_initialize`, `mapl_python_call`, the dtype codes. |
| `python/PythonCall/mapl_python_call_build.py` | cffi build script: `python mapl_python_call_build.py <header> <output_dir>` writes `libmapl_python_call_cffi.so` (`.dylib` on macOS) with a soname and an rpath to `libpython`. |
| `python/PythonCall/MAPL_PythonCall/` | Python package: `_bridge.py` (implementation of the two C functions), `signature.py` (`mapl_function`, `arg`, `ArgumentError`, the checks), `dtypes.py` (dtype codes). |
| `python/PythonCall/CMakeLists.txt` | Added only with `MAPL_ENABLE_PYTHON`. Target `MAPL.python_call` (shared, depends on `MAPL.utils`), the custom command that runs the build script, installation of the cffi library to `lib` and of the package to `lib/Python`. |
| `python/PythonCall/tests/` | `Test_PythonCall.pf`, `pycall_testpkg/funcs.py`, `test_signature.py`, `test_device.py`, `CMakeLists.txt` (ctests `MAPL.python_call.tests` and `MAPL.python_call.pytest`, both labelled `ESSENTIAL`). |

Changed files: the top `CMakeLists.txt` (option `MAPL_ENABLE_PYTHON` and, when it is ON, `add_definitions(-DMAPL_ENABLE_PYTHON)`), `python/CMakeLists.txt` (`add_subdirectory(PythonCall)` when the option is ON), `mapl/CMakeLists.txt` (`MAPL` depends on `MAPL.python_call` when the option is ON), `mapl/MAPL.F90` (`use mapl_PythonCall_api` under `#ifdef MAPL_ENABLE_PYTHON`), `MAPL_Public_API.md`, `docs/ARCHITECTURE.md`, `mapl/ARCHITECTURE.md`, `CHANGELOG.md`. The existing `MAPL_PythonBridge` is not changed.

## Implementation notes

- An earlier version always built `MAPL.python_call` and returned an error from `MAPL_PythonCall` when the option was off, so that components needed no `#ifdef`. That was dropped so that a MAPL without Python carries none of it.
- The cffi installed in GEOSpyD 26.7.2-0 (Python 3.14) is 2.1.1: `recompile` changes into `tmpdir` and a `.*` target becomes `.so` or `.dylib`, so the library is written to `${CMAKE_CURRENT_BINARY_DIR}/cffi`. The embedded interpreter is started with `Py_InitializeEx(0)`, as in the pyMLINC and gtFV3 interfaces. setuptools, numpy and pytest are installed there; mpi4py is not.
- pFUnit 4.22 (Baselibs 8.34.0, ifx): without `MAX_PES`, `add_pfunit_ctest` links `PFUNIT_SERIAL_LIBRARIES` and runs the test without `mpirun`; the parser recognises `@assert...` only at the start of a line (`re.match(r'\s*@assert...')`), so every assertion in `Test_PythonCall.pf` is on its own line.
- No other MAPL code defines `MAPL_PythonCall`, `MAPL_PythonArgs`, `MAPL_PythonAddArg`, `MAPL_PythonClearArgs`, `MAPL_PythonCheck` or `MAPL_ENABLE_PYTHON`, and `PythonArgs_add_array.H`'s macro names are not defined in `include/`.

## First users

- pyMLINC (GEOSgcm_GridComp, `GEOSmkiau_GridComp/pyMLINC`): replaces `interface/*` and the `.so` part of `pyMLINC.cmake`.
- gtFV3 (FVdycoreCubed_GridComp, `geos-gtfv3/`): `args` is built once at init and reused every timestep; this replaces the `BUILD_GEOS_GTFV3_INTERFACE` `.so` block.
