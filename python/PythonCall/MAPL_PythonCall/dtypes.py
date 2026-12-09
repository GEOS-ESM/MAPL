"""dtype codes shared with mapl_python_call.h and PythonCall.F90."""

import numpy as np

NONE = 0
REAL32 = 1
REAL64 = 2
INT32 = 3
INT64 = 4
LOGICAL = 5
STRING = 6

# device codes (MAPL_PythonCall device=)
DEVICE_CPU = 0
DEVICE_GPU = 1

NAMES = {
    REAL32: "f32",
    REAL64: "f64",
    INT32: "i32",
    INT64: "i64",
    LOGICAL: "bool",
    STRING: "str",
}

CODES = {name: code for code, name in NAMES.items()}

# Fortran logicals are shared as int32; Fortran compilers disagree on the
# value of .true., so Python should test for non-zero and write 1.
NUMPY = {
    REAL32: np.float32,
    REAL64: np.float64,
    INT32: np.int32,
    INT64: np.int64,
    LOGICAL: np.int32,
}
