"""Functions called from Test_PythonCall.pf."""

import numpy as np

from MAPL_PythonCall import arg, mapl_function


# Arrays

def add_one(x):
    x[...] += 1


def negate(x):
    # Fortran logicals arrive as int32: test for non-zero, write 1 or 0.
    x[...] = np.where(x != 0, 0, 1)


def fill_index(x):
    # x[i, j] = 10*i + j (0-based) shows that axis 0 is the first Fortran index.
    i, j = np.indices(x.shape)
    x[...] = 10 * i + j


def check_dtype_and_order(x, expected_dtype):
    if x.dtype != np.dtype(expected_dtype):
        raise TypeError(f"x has dtype {x.dtype}, expected {expected_dtype}")
    if not x.flags.f_contiguous:
        raise TypeError("x is not Fortran-ordered")


# Scalars and strings

def scalars(a, b, c, d, flag, out):
    for name, value, kind in (("a", a, float), ("b", b, float), ("c", c, int), ("d", d, int), ("flag", flag, bool)):
        if type(value) is not kind:
            raise TypeError(f"{name} is {type(value).__name__}, expected {kind.__name__}")
    out[0] = a
    out[1] = b
    out[2] = c
    out[3] = d
    out[4] = 1.0 if flag else 0.0


def string_length(s):
    return len(s)


def string_is(s, expected):
    return s == expected


# result=

def return_int():
    return 42


def return_real():
    return 2.5


def return_true():
    return True


def return_none():
    return None


def return_string():
    return "not a number"


def return_huge():
    return 2**40


# Errors

def raise_error():
    raise RuntimeError("raised on purpose")


# comm=

def comm_rank(comm):
    return comm.Get_rank()


def comm_size(comm):
    return comm.Get_size()


# Declared functions

@mapl_function(
    u=arg("f32", ("x", "y")),
    v=arg("f32", ("x", "y"), intent="out"),
    n=arg(int),
)
def declared(u, v, n):
    v[...] = u * n


@mapl_function(u=arg("f32", ("x",)))
def write_input(u):
    u[0] = -1.0


_calls = 0


@mapl_function(u=arg("f64", ("x",)))
def counted(u):
    global _calls
    _calls += 1


def calls():
    return _calls
