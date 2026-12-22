import cffi
import os
from MAPL_PythonBridge.types import CVoidPointer, FFI
from typing import Any, no_type_check
import numpy as np
import numpy.typing as npt
import platform

ESMF_MAXSTR = 256


class MAPLPythonFortranBridge:
    """Pure C bridge to Fortran forwarded MAPL API. See `backward_bridge_to_MAPL.F90`
    for Fortran exposure.

    This should remain as close to the metal as possible. User-facing API to be (re)define
    int `maplpy`
    """

    def __init__(self, ffi: cffi.FFI) -> None:
        # We leverage an environment variable to know where to look for the bridge
        # library
        geos_dir = os.getenv("GEOSDIR", "Not found")
        if geos_dir == "Not found":
            raise RuntimeError(
                "[MAPLPyish] Library loads require a GEOSDIR environment variable"
                "pointing to the install directory of GEOS."
            )

        # FFI & C library setup
        # TODO: we should be using the out-of-line API system and link to .a
        # that way we don't have to rely on a shady .so load
        self.ffi = ffi
        if platform.system() == "Linux":
            ext = "so"
        elif platform.system() == "Darwin":
            ext = "dylib"
        else:
            raise SystemError(f"MAPLPyish unavailable on {platform.system()}")
        self.mapl_c_bridge = self.ffi.dlopen(f"{geos_dir}/lib/libMAPL.python_bridge.{ext}")

        # We use CFFI ABI mode, so we need to describe each function cdef
        # to the system

        # ESMF_AttributeGet
        self.ffi.cdef(
            "int MAPLPy_ESMF_AttributeGet_1D_int(void* esmf_state_c_ptr, char* name_c_ptr, int name_len);"
        )

        # MAPLPy_ESMF_MethodExecute
        self.ffi.cdef(
            "void MAPLPy_ESMF_MethodExecute(void* esmf_state_c_ptr, char* label_c_ptr, int label_len);"
        )

        # MAPLpy_GetPointer_via_ESMFAttr
        self.ffi.cdef(
            "void* MAPLpy_GetPointer_via_ESMFAttr(void* esmf_state_c_ptr, char* name_c_ptr, int name_len);"
        )

        # MAPLpy_GetPointer
        self.ffi.cdef(
            "void* MAPLpy_GetPointer_2D(void* esmf_state_c_ptr, char* name_c_ptr, int name_len, bool alloc);"
        )
        self.ffi.cdef(
            "void* MAPLpy_GetPointer_3D(void* esmf_state_c_ptr, char* name_c_ptr, int name_len, bool alloc);"
        )

        # MAPL_GetResource
        self.ffi.cdef(
            "bool MAPLpy_GetResource_Bool"
            "(void* esmf_state_c_ptr, char* name_c_ptr, int name_len, bool default_value"
            ");"
        )
        self.ffi.cdef(
            "int32_t MAPLpy_GetResource_Int32"
            "(void* esmf_state_c_ptr, char* name_c_ptr, int name_len, int32_t default_value"
            ");"
        )
        self.ffi.cdef(
            "int64_t MAPLpy_GetResource_Int64"
            "(void* esmf_state_c_ptr, char* name_c_ptr, int name_len, int64_t default_value"
            ");"
        )
        self.ffi.cdef(
            "float MAPLpy_GetResource_Float"
            "(void* esmf_state_c_ptr, char* name_c_ptr, int name_len, float default_value"
            ");"
        )
        self.ffi.cdef(
            "double MAPLpy_GetResource_Double"
            "(void* esmf_state_c_ptr, char* name_c_ptr, int name_len, double default_value"
            ");"
        )

        # MAPLPy_MAPL_X
        self.ffi.cdef("int MAPLPy_MAPL_GetIM(void* esmf_state_c_ptr);")
        self.ffi.cdef("int MAPLPy_MAPL_GetJM(void* esmf_state_c_ptr);")
        self.ffi.cdef("int MAPLPy_MAPL_GetLM(void* esmf_state_c_ptr);")
        self.ffi.cdef("int MAPLPy_MAPL_GetNX(void* esmf_state_c_ptr);")
        self.ffi.cdef("int MAPLPy_MAPL_GetNY(void* esmf_state_c_ptr);")
        self.ffi.cdef("int MAPLPy_Get_Comm();")

        self.ffi.cdef("void* MAPLpy_ESMF_TimeIntervalGet(void* esmf_time_state_c_ptr);")

        # Associated checks
        # Dev NOTE: we use `int` here because passing boolean from Fortran
        #           down to Python is an issue with certain compilers not aggreing
        #           on the Fortran/C definition of boolean, resulting in CFFI
        #           ValueError. Integer remains the most portable.
        self.ffi.cdef(
            "int MAPLpy_GetPointer_2D_associated"
            "(void* esmf_state_c_ptr, char* name_c_ptr, int name_len, bool alloc"
            ");"
        )

        self.ffi.cdef(
            "int MAPLpy_GetPointer_3D_associated"
            "(void* esmf_state_c_ptr, char* name_c_ptr, int name_len, bool alloc"
            ");"
        )

        self.ffi.cdef("char* MAPLpy_ESMF_GridCompGetName(void* c_grid_comp);")

    def __del__(self):
        self.ffi.dlclose(self.mapl_c_bridge)

    def ESMF_AttributeGet(self, state: CVoidPointer, name: str) -> Any:
        # TODO: depending on value type, redirect to correct bridge function
        return self.mapl_c_bridge.MAPLPy_ESMF_AttributeGet_1D_int(  # type: ignore
            state, self.ffi.new("char[]", name.encode()), len(name)
        )

    def ESMF_MethodExecute(self, state: CVoidPointer, label: str) -> Any:
        self.mapl_c_bridge.MAPLPy_ESMF_MethodExecute(  # type: ignore
            state, self.ffi.new("char[]", label.encode()), len(label)
        )

    def MAPL_GetPointer_via_ESMFAttr(
        self,
        state: CVoidPointer,
        name: str,
    ) -> CVoidPointer:
        return self.mapl_c_bridge.MAPLpy_GetPointer_via_ESMFAttr(  # type: ignore
            state, self.ffi.new("char[]", name.encode()), len(name)
        )

    def MAPL_GetPointer_2D(self, state: CVoidPointer, name: str, alloc: bool = False) -> CVoidPointer:
        return self.mapl_c_bridge.MAPLpy_GetPointer_2D(  # type: ignore
            state, self.ffi.new("char[]", name.encode()), len(name), alloc
        )

    def MAPL_GetPointer_3D(self, state: CVoidPointer, name: str, alloc: bool = False) -> CVoidPointer:
        return self.mapl_c_bridge.MAPLpy_GetPointer_3D(  # type: ignore
            state, self.ffi.new("char[]", name.encode()), len(name), alloc
        )

    @no_type_check
    def MAPL_GetResource(
        self,
        state: CVoidPointer,
        name: str,
        default: npt.DTypeLike | bool,
    ) -> Any:
        dtype = type(default)
        if dtype in [int, np.int64]:
            return self.mapl_c_bridge.MAPLpy_GetResource_Int64(
                state, self.ffi.new("char[]", name.encode()), len(name), default
            )
        elif dtype in [np.int32]:
            return self.mapl_c_bridge.MAPLpy_GetResource_Int32(
                state, self.ffi.new("char[]", name.encode()), len(name), default
            )
        elif dtype in [np.float32]:
            return self.mapl_c_bridge.MAPLpy_GetResource_Float(
                state, self.ffi.new("char[]", name.encode()), len(name), default
            )
        elif dtype in [float, np.float64]:
            return self.mapl_c_bridge.MAPLpy_GetResource_Double(
                state, self.ffi.new("char[]", name.encode()), len(name), default
            )
        elif dtype in [bool]:
            return self.mapl_c_bridge.MAPLpy_GetResource_Bool(
                state, self.ffi.new("char[]", name.encode()), len(name), default
            )
        raise NotImplementedError(f"MAPL_GetResource for type {dtype} not implemented.")

    def MAPL_GetIM(self, state: CVoidPointer) -> int:
        return self.mapl_c_bridge.MAPLPy_MAPL_GetIM(state)

    def MAPL_GetJM(self, state: CVoidPointer) -> int:
        return self.mapl_c_bridge.MAPLPy_MAPL_GetJM(state)

    def MAPL_GetLM(self, state: CVoidPointer) -> int:
        return self.mapl_c_bridge.MAPLPy_MAPL_GetLM(state)

    def MAPL_GetNX(self, state: CVoidPointer) -> int:
        return self.mapl_c_bridge.MAPLPy_MAPL_GetNX(state)

    def MAPL_GetNY(self, state: CVoidPointer) -> int:
        return self.mapl_c_bridge.MAPLPy_MAPL_GetNY(state)

    def ESMF_TimeIntervalGet(self, time_state: CVoidPointer) -> np.float64:
        return self.mapl_c_bridge.MAPLpy_ESMF_TimeIntervalGet(time_state)

    def ESMF_GridCompGetName(self, state: CVoidPointer) -> str:
        cdata_string = self.mapl_c_bridge.MAPLpy_ESMF_GridCompGetName(state)
        byte_string = self.ffi.string(cdata_string)
        return byte_string.decode("utf-8").rstrip()

    @no_type_check
    def associated_2d(self, state: CVoidPointer, name: str, alloc: bool = False) -> bool:
        associated_as_int = self.mapl_c_bridge.MAPLpy_GetPointer_2D_associated(
            state,
            self.ffi.new("char[]", name.encode()),
            len(name),
            alloc,
        )
        return associated_as_int != 0

    @no_type_check
    def associated_3d(self, state: CVoidPointer, name: str, alloc: bool = False) -> bool:
        associated_as_int = self.mapl_c_bridge.MAPLpy_GetPointer_3D_associated(
            state,
            self.ffi.new("char[]", name.encode()),
            len(name),
            alloc,
        )
        return associated_as_int != 0

    def get_fortran_comm(self) -> int:
        return self.mapl_c_bridge.MAPLPy_Get_Comm()


MAPL_PYHTON_FORTRAN_BRIDGE = MAPLPythonFortranBridge(FFI)
