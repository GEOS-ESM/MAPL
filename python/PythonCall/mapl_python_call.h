#pragma once

/*
   C interface of MAPL_PythonCall. The functions are implemented in Python
   (cffi embedding, mapl_python_call_build.py) and called from PythonCall.F90.
   The struct layouts must match the bind(c) types in PythonCall.F90.
*/

#include <stdint.h>

#define MAPL_PYTHON_NAME_LEN 64
#define MAPL_PYTHON_MAX_RANK 4

/* dtype codes */
#define MAPL_PYTHON_NONE    0
#define MAPL_PYTHON_REAL32  1
#define MAPL_PYTHON_REAL64  2
#define MAPL_PYTHON_INT32   3
#define MAPL_PYTHON_INT64   4
#define MAPL_PYTHON_LOGICAL 5
#define MAPL_PYTHON_STRING  6

/* device codes */
#define MAPL_PYTHON_DEVICE_CPU 0
#define MAPL_PYTHON_DEVICE_GPU 1

typedef struct {
   char name[MAPL_PYTHON_NAME_LEN];
   int32_t dtype;
   int32_t rank;
   int64_t shape[MAPL_PYTHON_MAX_RANK];
   void *data;
   int64_t nbytes;
   int64_t ival;
   double rval;
} mapl_python_arg_t;

typedef struct {
   int32_t dtype;
   int32_t pad;
   int64_t ival;
   double rval;
} mapl_python_result_t;

/* Returns 0x4D41504C on success. */
extern int32_t mapl_python_initialize(char *errmsg, int32_t errmsg_len);

extern int32_t mapl_python_call(
   char *module, char *func,
   int32_t nargs, mapl_python_arg_t *args,
   int32_t has_comm, int32_t fcomm,
   mapl_python_result_t *result,
   int32_t check_only,
   int32_t device,
   char *errmsg, int32_t errmsg_len);
