"""Argument declarations for functions called with MAPL_PythonCall.

Example::

    from MAPL_PythonCall import arg, mapl_function

    @mapl_function(
        u=arg("f32", ("x", "y", "z")),
        dtdt=arg("f32", ("x", "y", "z"), intent="out"),
        path=arg(str),
    )
    def run(u, dtdt, path, comm=None):
        ...

A size is a name (the same name must have the same value in every argument
where it appears) or an int. ``comm`` is never declared; it is passed when
the Fortran caller gives ``comm=``.
"""

import inspect
from collections import namedtuple

from . import dtypes

ArgInfo = namedtuple("ArgInfo", ["name", "dtype", "shape"])
"""What the Fortran caller passed: name, dtype code and shape (``()`` for a scalar)."""

_INTENTS = ("in", "out", "inout")

_SCALAR_TYPES = {
    float: (dtypes.REAL32, dtypes.REAL64),
    int: (dtypes.INT32, dtypes.INT64),
    bool: (dtypes.LOGICAL,),
    str: (dtypes.STRING,),
}


class ArgumentError(TypeError):
    """The arguments passed from Fortran do not match the declaration."""


class arg:
    """Declaration of one argument.

    ``dtype`` is one of ``"f32"``, ``"f64"``, ``"i32"``, ``"i64"``, ``"bool"``
    (a Fortran logical), or, for a scalar, one of the Python types ``float``,
    ``int``, ``bool``, ``str`` (which accept either Fortran kind).
    ``shape`` is a tuple with one entry per dimension; ``()`` is a scalar.
    """

    def __init__(self, dtype, shape=(), intent="in"):
        shape = tuple(shape)
        if dtype in _SCALAR_TYPES:
            if shape:
                raise ValueError(f"arg({dtype.__name__}) is a scalar and takes no shape")
            self.codes = _SCALAR_TYPES[dtype]
        elif dtype in dtypes.CODES and dtype != "str":
            self.codes = (dtypes.CODES[dtype],)
        else:
            raise ValueError(f"unknown dtype {dtype!r}")
        for size in shape:
            if not isinstance(size, (str, int)) or isinstance(size, bool):
                raise ValueError(f"size {size!r} is not a name or an int")
        if len(shape) > 4:
            raise ValueError(f"rank {len(shape)} is larger than 4")
        if intent not in _INTENTS:
            raise ValueError(f"intent {intent!r} is not one of {_INTENTS}")
        if not shape and intent != "in":
            raise ValueError("a scalar is a copy and can only have intent='in'")
        self.dtype = dtype
        self.shape = shape
        self.intent = intent

    @property
    def writable(self):
        return self.intent in ("out", "inout")

    def describe_dtype(self):
        return " or ".join(dtypes.NAMES[c] for c in self.codes)


class Signature:
    def __init__(self, args):
        if "comm" in args:
            raise ValueError("'comm' is passed by MAPL_PythonCall and is not declared")
        for name, a in args.items():
            if not isinstance(a, arg):
                raise ValueError(f"{name} must be declared with arg(...)")
        self.args = dict(args)
        self._checked = set()

    def writable(self, name):
        return self.args[name].writable

    def check(self, func_name, infos):
        """Raise ArgumentError if ``infos`` (a list of ArgInfo) does not match."""
        key = tuple(infos)
        if key in self._checked:
            return
        self._check(func_name, infos)
        self._checked.add(key)

    def _check(self, func_name, infos):
        passed = {i.name: i for i in infos}

        missing = [n for n in self.args if n not in passed]
        if missing:
            raise ArgumentError(f"{func_name}: missing argument(s) {', '.join(missing)}")
        extra = [n for n in passed if n not in self.args]
        if extra:
            raise ArgumentError(f"{func_name}: undeclared argument(s) {', '.join(extra)}")

        for name, a in self.args.items():
            info = passed[name]
            if info.dtype not in a.codes:
                raise ArgumentError(
                    f"{func_name}: {name} has dtype {dtypes.NAMES.get(info.dtype, info.dtype)}, "
                    f"expected {a.describe_dtype()}"
                )
            if len(info.shape) != len(a.shape):
                raise ArgumentError(
                    f"{func_name}: {name} has rank {len(info.shape)}, expected {len(a.shape)}"
                )

        # Each size name takes its value from the first argument (in declaration
        # order) where it appears, so the message can show a full expected shape.
        sizes = {}
        for name, a in self.args.items():
            for size, actual in zip(a.shape, passed[name].shape):
                if isinstance(size, str):
                    sizes.setdefault(size, actual)

        for name, a in self.args.items():
            actual = tuple(passed[name].shape)
            expected = tuple(sizes[s] if isinstance(s, str) else s for s in a.shape)
            if actual != expected:
                labels = ",".join(str(s) for s in a.shape)
                raise ArgumentError(
                    f"{func_name}: {name} has shape {_fmt(actual)}, "
                    f"expected ({labels}) = {_fmt(expected)}"
                )


def _fmt(shape):
    return "(" + ",".join(str(s) for s in shape) + ")"


def mapl_function(**args):
    """Declare the arguments of a function called with MAPL_PythonCall.

    The function itself is returned unchanged, so it can still be called
    directly from Python (for example from pytest).
    """
    signature = Signature(args)

    def decorate(func):
        params = inspect.signature(func).parameters
        takes_kwargs = any(p.kind == p.VAR_KEYWORD for p in params.values())
        if not takes_kwargs:
            unknown = [n for n in signature.args if n not in params]
            if unknown:
                raise ValueError(
                    f"{func.__name__}: declared argument(s) {', '.join(unknown)} "
                    "are not parameters of the function"
                )
        func.__mapl_signature__ = signature
        return func

    return decorate


def signature_of(func):
    """The Signature declared with mapl_function, or None."""
    return getattr(func, "__mapl_signature__", None)
