"""Python side of MAPL_PythonCall.

A function called with MAPL_PythonCall is a plain Python function. It can
declare its arguments with ``mapl_function`` so that MAPL checks them before
the call; see ``signature.py``.
"""

from .signature import ArgumentError, arg, mapl_function

__all__ = ["ArgumentError", "arg", "mapl_function"]
