#
# Copyright by The HDF Group.
# All rights reserved.
#
# This file is part of HDF5.  The full HDF5 copyright notice, including
# terms governing use, modification, and redistribution, is contained in
# the LICENSE file, which can be found at the root of the source code
# distribution tree, or in https://www.hdfgroup.org/licenses.
# If you do not have access to either file, you may request a copy from
# help@hdfgroup.org.
#
# Runs "h5fuse -p -v" (FUSE_CMD) on NPROCS ranks and checks that it succeeded
# and that every rank found its MPI rank and size. If h5fuse's helper program
# starts its own one-rank job instead of joining the launched one, each rank
# reports "rank 0 of 1" and combines every subfile, which still produces a
# correct file.

execute_process (
    COMMAND ${FUSE_CMD}
    RESULT_VARIABLE result
    OUTPUT_VARIABLE output
    ERROR_VARIABLE output
)
message (STATUS "${output}")

if (NOT result EQUAL 0)
  message (FATAL_ERROR "h5fuse -p failed: ${result}")
endif ()

math (EXPR last_rank "${NPROCS} - 1")
foreach (rank RANGE ${last_rank})
  if (NOT output MATCHES "h5fuse: rank ${rank} of ${NPROCS} combines")
    message (FATAL_ERROR "h5fuse -p did not report rank ${rank} of ${NPROCS}")
  endif ()
endforeach ()
