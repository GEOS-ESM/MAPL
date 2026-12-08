"""Build the cffi embedding library behind MAPL_PythonCall.

Usage: python mapl_python_call_build.py <header> <output_dir>
"""

import os
import sys
from sysconfig import get_config_var

import cffi

LIBNAME = "mapl_python_call_cffi"

INIT_CODE = f"""
from {LIBNAME} import ffi
import MAPL_PythonCall._bridge as _bridge


@ffi.def_extern(error=-1)
def mapl_python_initialize(errmsg, errmsg_len):
    return _bridge.initialize(ffi, errmsg, errmsg_len)


@ffi.def_extern(error=-1)
def mapl_python_call(module, func, nargs, args, has_comm, fcomm, result,
                     check_only, device, errmsg, errmsg_len):
    return _bridge.call(ffi, module, func, nargs, args, has_comm, fcomm,
                        result, check_only, device, errmsg, errmsg_len)
"""


def main(header, output_dir):
    with open(header) as f:
        # cffi's parser takes plain declarations, not preprocessor lines.
        lines = [line for line in f if not line.lstrip().startswith("#")]
    decls = "".join(lines)
    decls = decls.replace("MAPL_PYTHON_NAME_LEN", "64")
    decls = decls.replace("MAPL_PYTHON_MAX_RANK", "4")

    ffi = cffi.FFI()
    ffi.embedding_api(decls)
    ffi.set_source(
        LIBNAME,
        f'#include "{os.path.basename(header)}"',
        include_dirs=[os.path.dirname(os.path.abspath(header))],
        library_dirs=[get_config_var("LIBDIR")],
        # So libpython is found without LD_LIBRARY_PATH.
        runtime_library_dirs=[get_config_var("LIBDIR")],
        extra_link_args=_soname_args(),
    )
    ffi.embedding_init_code(INIT_CODE)
    ffi.compile(tmpdir=output_dir, target=f"lib{LIBNAME}.*", verbose=True)


def _soname_args():
    # A soname lets MAPL.python_call link by name instead of by build path.
    if sys.platform == "darwin":
        return [f"-Wl,-install_name,@rpath/lib{LIBNAME}.dylib"]
    return [f"-Wl,-soname,lib{LIBNAME}.so"]


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
