# Calling Python functions from Fortran with `MAPL_PythonCall`

`MAPL_PythonCall` lets Fortran code call a plain Python function inline, for example once per time step. Fortran arrays are shared with Python as numpy arrays without being copied, and a Python error comes back to Fortran as a non-zero `rc`. No C glue or hand-written interface library is needed.

This document introduces it through an example: a small Python package, first used from Python, then called from Fortran. The example is meant to be read, not built and run; [Appendix C](#appendix-c-a-real-case-pymlinc) shows the same pattern in a GEOS component. Its files are:

```text
.
├── driver.F90        Fortran program that calls the package
└── some_pkg/
    ├── __init__.py
    ├── coeffs.npz
    ├── model.py
    └── wrapper.py
```

## The example package: `some_pkg`

`some_pkg` stands in for an ML model. `some_pkg/model.py` is ordinary Python:

```python
import os
from dataclasses import dataclass

import numpy as np

COEFFS_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)), "coeffs.npz")


@dataclass(frozen=True)
class Inputs:
    u: np.ndarray  # (x, y, z)
    t: np.ndarray  # (x, y, z)
    ps: np.ndarray  # (x, y)


@dataclass(frozen=True)
class Model:
    a: float
    b: float
    c: float

    @classmethod
    def load(cls, path: str = COEFFS_PATH) -> "Model":
        with np.load(path) as f:
            model = cls(a=f["a"].item(), b=f["b"].item(), c=f["c"].item())
        print("[some_pkg] loaded coeffs from", path, flush=True)
        return model

    def run(self, inputs: Inputs) -> np.ndarray:
        """Return the temperature tendency dtdt, shape (x, y, z)."""
        return self.a * inputs.t + self.b * inputs.u + self.c * inputs.ps[:, :, np.newaxis]
```

`Model.load` reads the coefficients `a`, `b` and `c` from `some_pkg/coeffs.npz`, and `Model.run` returns `dtdt = a*t + b*u + c*ps`. The file holds float32 scalars `a = 1`, `b = -1`, `c = 1`, and can be created with:

```python
import numpy as np

np.savez("some_pkg/coeffs.npz", a=np.float32(1), b=np.float32(-1), c=np.float32(1))
```

`some_pkg/__init__.py` only holds a docstring.

## Using it from Python

From Python, the package is used like any other:

```python
import numpy as np
from some_pkg import model

u = np.random.rand(4, 3, 5).astype(np.float32)
t = 200.0 + 100.0 * np.random.rand(4, 3, 5).astype(np.float32)
ps = 1000.0 * np.random.rand(4, 3).astype(np.float32)

m = model.Model.load()
dtdt = m.run(model.Inputs(u=u, t=t, ps=ps))
```

Nothing here knows about Fortran or MAPL. **The goal is to call this same `Model.run`, unchanged, from a Fortran model**.

## Calling it from Fortran

Two small pieces connect the package to Fortran: a Python wrapper that MAPL can call, and a few calls on the Fortran side.

### The Python side: a wrapper

`MAPL_PythonCall` calls a Python function with each array passed **by name**, and results come back by being written **into** output arrays that Fortran owns.

`Model.run` doesn't fit this directly: it is a method of an object that must be loaded first, it takes an `Inputs` object, and it returns a new array that Fortran cannot receive.

`MAPL_PythonCall` passes only named scalars, strings and arrays, never derived types. That keeps it generic, and it is less fragile than mirroring `Inputs` in Fortran, where the two definitions would have to match field for field and a mismatch would go unnoticed.

`some_pkg/wrapper.py` adapts `Model.run` to that convention:

```python
from MAPL_PythonCall import arg, mapl_function

from some_pkg import model

# Kept between calls: this module is imported only once.
_model = model.Model.load()


# Arrays are Fortran-ordered views of Fortran memory.
@mapl_function(
    u=arg("f32", ("x", "y", "z"), intent="in"),
    t=arg("f32", ("x", "y", "z"), intent="in"),
    ps=arg("f32", ("x", "y"), intent="in"),
    dtdt=arg("f32", ("x", "y", "z"), intent="out"),
)
def some_run(u, t, ps, dtdt):
    dtdt[...] = _model.run(model.Inputs(u=u, t=t, ps=ps))
```

The model code does not cache a `Model` instance. The wrapper keeps one in `_model`, so it loads the coefficients only once per calling process (see [State between calls](#state-between-calls)). `some_run` packs the inputs into `model.Inputs` and writes the array returned by `_model.run` into `dtdt`. `dtdt[...] = ...` fills the existing array; `dtdt = ...` would only rebind the local name, and Fortran would see nothing.

The `@mapl_function` declarations are optional but recommended. Before the call, they check that every declared argument is passed and nothing extra, that dtypes and ranks match, and that named sizes (`x`, `y`, `z`) agree across arguments. A mismatch gives a clear message, for example:

```text
some_run: dtdt has shape (4,3,4), expected (x,y,z) = (4,3,5)
```

The decorator returns the function unchanged, so Python code (and tests) can still call `some_run` directly. A direct call skips the argument checks, and the inputs can be written.

### The Fortran side: add, call, clear

`driver.F90` fills synthetic fields, calls `some_run` 3 times with `t` perturbed into a new array each time, and checks `dtdt` after each call:

On each iteration, the loop registers the arrays by name, calls Python, and clears the registrations before the next iteration.

```fortran
! Fills synthetic fields, calls some_pkg.wrapper.some_run NSTEPS times through
! MAPL_PythonCall with a perturbed t, and checks the dtdt it writes each step.

#define I_AM_MAIN
#include "MAPL.h"

program driver

   use, intrinsic :: iso_fortran_env, only: REAL32
   use MAPL, only: MAPL_PythonCall, MAPL_PythonArgs, MAPL_PythonAddArg, MAPL_PythonClearArgs
   use MAPL, only: MAPL_Verify, MAPL_abort

   implicit none

   integer, parameter :: NX = 4, NY = 3, NZ = 5
   integer, parameter :: NSTEPS = 3
   real(REAL32), allocatable, target :: u(:,:,:), t(:,:,:)
   real(REAL32), allocatable, target :: ps(:,:), dtdt(:,:,:), t_step(:,:,:)
   real(REAL32), allocatable :: expected(:,:,:)
   real(REAL32) :: max_err, tol
   type(MAPL_PythonArgs) :: py_args
   integer :: status
   integer :: step

   allocate(u(NX, NY, NZ))
   allocate(t, dtdt, mold=u)
   allocate(ps(NX, NY))
   call random_number(u)
   call random_number(t)
   call random_number(ps)
   t = 200.0 + 100.0*t
   ps = 1000.0*ps

   do step = 1, NSTEPS
      ! A new array each step: its address can change, so the args are rebuilt.
      if (allocated(t_step)) deallocate(t_step)
      allocate(t_step, source=t + real(step, REAL32))
      dtdt = 0.0

      ! What Fortran does to call Python ──────────────────────────────
      call MAPL_PythonAddArg(py_args, 'u', u, _RC)
      call MAPL_PythonAddArg(py_args, 't', t_step, _RC)
      call MAPL_PythonAddArg(py_args, 'ps', ps, _RC)
      call MAPL_PythonAddArg(py_args, 'dtdt', dtdt, _RC)

      call MAPL_PythonCall('some_pkg.wrapper', 'some_run', py_args, _RC)

      call MAPL_PythonClearArgs(py_args)
      !─────────────────────────────────────────────────────────────────

      ! a = 1, b = -1, c = 1 in some_pkg/coeffs.npz
      expected = t_step - u + spread(ps, dim=3, ncopies=NZ)
      tol = 1.0e-6*maxval(abs(expected))
      max_err = maxval(abs(dtdt - expected))
      if (max_err > tol) error stop '[Fortran driver] FAIL'
   end do

end program driver
```

`MAPL_PythonCall` imports `some_pkg.wrapper` (once), calls `some_run(u=..., t=..., ps=..., dtdt=...)`, and returns when it is done. When it returns, `dtdt` holds the result: Python wrote straight into Fortran's memory. The call runs inline, in the same process, with no files, subprocesses or copies in between.

## What you need to know

### Arrays

- `MAPL_PythonAddArg` stores the array's **address**, not a copy. Arrays must stay allocated, at the same address, from `MAPL_PythonAddArg` until the last `MAPL_PythonCall` that uses them.
- Declare them with the `target` attribute, as in the example: `real(REAL32), allocatable, target :: u(:,:,:)`. A `pointer` array or a fixed-size array with `target` also works.
- They must also be contiguous. Whole allocatable arrays are; an array section such as `a(:,2,:)` may not be, and a non-contiguous argument gives an error.
- An array that is reallocated (like `t_step` above) can move, so clear the arguments and add them again.
- A Fortran array `u(im, jm, lm)` arrives in Python as a numpy array of shape `(im, jm, lm)` **in Fortran order**. Index 0 in Python is always the first element, whatever the Fortran lower bounds, so Fortran `u(2,3,4)` is Python `u[1, 2, 3]`.
- A model that wants another axis order can transpose; a transpose is a view, not a copy.
- Arrays declared `intent="in"` are read-only in Python; writing one is an error (with two exceptions, see [Appendix B](#appendix-b-when-inputs-can-be-written)).
- Arrays are valid only during the call. Copy anything you want to keep.
- Scalars and strings are passed as copies.

### Errors and checks

- A Python exception prints its traceback to stderr, and Fortran gets a non-zero `rc` with a one-line message. Nothing calls `exit()`, so the Fortran code handles the error like any other `rc`.
- `MAPL_PythonCheck(module, func, args, rc)` checks the arguments against the declarations **without** calling the function, so a mismatch can be caught at initialization.
- Print with `flush=True`; buffered output can be lost at exit.

### State between calls

- There is one Python interpreter per process, started on the first call and never finalized.
- The first `MAPL_PythonCall` or `MAPL_PythonCheck` that names a module imports it. Later calls reuse the module, so its state persists between calls.
- That state is shared by every caller in the process. If two gridcomps on the same process call `some_pkg.wrapper`, they share one `_model`.
- To keep a separate state per caller, the easiest way is to give each caller its own wrapper module (e.g. `some_pkg/wrapper_a.py` and `some_pkg/wrapper_b.py`), each holding its own globals and importing the same `model.py`.
- Editing a `.py` file during a run has no effect.

### Optional arguments

`MAPL_PythonCall` in MAPL accepts these optional keyword arguments:

| Argument | Use |
|---|---|
| `comm=` | Pass a Fortran communicator; Python gets an mpi4py communicator |
| `result=` | Receive a scalar return value |
| `device='gpu'` | Python receives cupy arrays; outputs are copied back |
| `fpe_off=.true.` | Turn off FPE halting for the call |

The example uses none of them.

### Setup in MAPL

- Build MAPL with `-DMAPL_ENABLE_PYTHON=ON`. The `MAPL_PythonCall` Python package is installed in `lib/Python` of the MAPL install.
- At run time, that directory and the directory holding your package must be on `PYTHONPATH`, and the Python environment needs numpy and cffi.

## Appendix A: Under the hood

```mermaid
flowchart TB
    subgraph FTN["Fortran"]
        direction TB
        F["<b>driver.F90</b><br/>your code"]
        PC["<b>PythonCall.F90</b><br/>MAPL_PythonAddArg<br/>MAPL_PythonCall<br/>MAPL_PythonClearArgs"]
        F --> PC
    end

    subgraph CL["C, generated by cffi"]
        C["<b>libmapl_python_call_cffi.so</b><br/>starts the embedded interpreter (libpython)<br/>forwards each call to _bridge.py"]
    end

    subgraph PY["Python"]
        direction TB
        B["<b>MAPL_PythonCall/_bridge.py</b><br/>import · check · wrap · call"]
        W["<b>some_pkg.wrapper.some_run</b><br/>your code"]
        B --> W
    end

    FTN --> CL --> PY

    MEM[("<b>Fortran arrays</b><br/>passed by name")]
    F -- allocates --- MEM
    B -. "wraps as numpy views<br/>(CPU: no copy; GPU: copied to cupy)" .-> MEM
    W <-. "reads inputs, writes outputs<br/>(CPU: in place; GPU: on the cupy copies,<br/>writable ones copied back after the call)" .-> MEM

    classDef user fill:#d5f5e3,stroke:#1e8449,color:#000
    classDef mapl fill:#d6eaf8,stroke:#2471a3,color:#000
    classDef mem fill:#fdebd0,stroke:#ca6f1e,color:#000
    class F,W user
    class PC,C,B mapl
    class MEM mem
    style FTN fill:#fbfcfc,stroke:#7f8c8d
    style CL fill:#fbfcfc,stroke:#7f8c8d
    style PY fill:#fbfcfc,stroke:#7f8c8d
```

1. The Python interpreter is embedded with cffi in `libmapl_python_call_cffi.so`, generated by `mapl_python_call_build.py`. The first `MAPL_PythonCall` or `MAPL_PythonCheck` in the process starts it and runs `_bridge.initialize`, with FPE halting off, because importing numpy can raise floating-point exceptions.
2. `_bridge.call` imports the module once and caches it, then checks the arguments against the `@mapl_function` declarations. The check is cached per set of names, dtypes and shapes.
3. Each array becomes a numpy view of the address Fortran passed:

   ```python
   # MAPL_PythonCall/_bridge.py
   buffer = ffi.buffer(d.data, nbytes)
   array = np.frombuffer(buffer, dtype=np_dtype).reshape(info.shape, order="F")
   ```

   `intent="in"` views are then marked read-only (with exceptions, see [Appendix B](#appendix-b-when-inputs-can-be-written)).
4. The function is called by keyword, and its return value is ignored unless `result=` is given.

## Appendix B: When inputs can be written

Inputs are read-only when the function is declared with `@mapl_function` and runs on the CPU. Otherwise Python can write to them:

- **Without `@mapl_function`**, there is no intent, so every array is writable, inputs included. A write goes straight into Fortran's memory.
- **With `device='gpu'`**, inputs are copied to writable cupy arrays. Writing one is not an error, but the change is not copied back to Fortran.

## Appendix C: A real case, pyMLINC

pyMLINC computes a machine-learned temperature increment, the `DTDT_ML` export of `GEOS_mkiauGridComp`, with a PyTorch model (`geos_state_bias.processor.Processor`). It lives in `GEOSmkiau_GridComp/pyMLINC` of GEOSgcm_GridComp and follows the same pattern as `some_pkg`:

| `some_pkg` | pyMLINC |
|---|---|
| `model.Model.run` | `Processor.predict` |
| `wrapper.some_run` | `pyMLINC.core.run` |
| `driver.F90` | `compute_ml_inc` in `GEOS_mkiauGridComp.F90` |
| `u`, `t`, `ps` | `u`, `v`, `t`, `qv`, `ql`, `qi`, `qr`, `qs`, `qg`, `ps` |

On the Fortran side, `compute_ml_inc`:

1. Regrids `U`, `V`, `TV`, `QV`, `QLTOT`, `QITOT`, `QRTOT`, `QSTOT`, `QGTOT` and `PS` from the native grid to a 360x181 lat-lon grid with 181 levels.
2. Gathers them on the root process into `target` arrays, and allocates the output `dtdt` there too.
3. On root only, calls Python:

   ```fortran
   call MAPL_PythonAddArg(args, 'u', u_global, _RC)
   ! ... v, t, qv, ql, qi, qr, qs, qg, ps in the same way
   call MAPL_PythonAddArg(args, 'dtdt', dtdt_global, _RC)
   call MAPL_PythonCall('pyMLINC.core', 'run', args, _RC)
   call MAPL_PythonClearArgs(args)
   ```

4. Scatters `dtdt` back, regrids it to the native grid and fills `DTDT_ML`.

On the Python side, `pyMLINC.core.run` is the wrapper. Condensed here; the real function also prints diagnostics and times the prediction:

```python
ckpt_root_path = "..."  # model checkpoints
_F32_3D_IN = arg("f32", ("x", "y", "z"), intent="in")


@mapl_function(
    u=_F32_3D_IN,
    # ... v, t, qv, ql, qi, qr, qs, qg in the same way
    ps=arg("f32", ("x", "y"), intent="in"),
    dtdt=arg("f32", ("x", "y", "z"), intent="out"),
)
def run(u, v, t, qv, ql, qi, qr, qs, qg, ps, dtdt):
    # Processor expects (level, lat, lon); transposes are views, not copies.
    # The fields follow Processor's constructor order, not run's parameter order.
    arrays = [a.transpose() for a in (u, v, t, qv, qi, ql, qg, qr, qs, ps)]
    processor = Processor(ckpt_root_path, *arrays)
    dtdt[...] = processor.predict().transpose()
```

Before `MAPL_PythonCall`, pyMLINC had its own interface: a cffi build script, C and Fortran bindings, a header, a module that converted Fortran pointers to numpy arrays, and CMake code that built and installed the resulting `.so`. All of that is replaced by the calls above. The build now only needs MAPL with `-DMAPL_ENABLE_PYTHON=ON` (pyMLINC is enabled with `-DBUILD_WITH_PYMLINC=ON`) and installs `pyMLINC` and `geos_state_bias` to `lib/Python`, next to `MAPL_PythonCall`.
