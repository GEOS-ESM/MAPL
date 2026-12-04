#!/bin/bash
# Usage: run_pfio_ctest_io_2node.sh MPIEXEC EXE NC NSI NSO [EXE options...]
#
# Runs pfio_ctest_io.x on two real nodes of a Slurm allocation: the NC clients and the
# NSI input-server ranks on the first node, and the NSO output-server ranks split evenly,
# half on each node (MultiLayerServer needs the same number of server ranks per node).
# Exits 77, which ctest reports as skipped, outside a Slurm allocation of at least two
# nodes or when mpiexec is not Hydra (Intel MPI, MPICH), whose machinefile is used here.

set -u

mpiexec=$1
exe=$2
nc=$3
nsi=$4
nso=$5
shift 5

if [ -z "${SLURM_JOB_NODELIST:-}" ]; then
   echo "skipped: not in a Slurm allocation"
   exit 77
fi
hosts=($(scontrol show hostnames "$SLURM_JOB_NODELIST"))
if [ ${#hosts[@]} -lt 2 ]; then
   echo "skipped: needs an allocation of at least 2 nodes"
   exit 77
fi
if ! "$mpiexec" --version 2>&1 | grep -q -i -E "hydra|intel"; then
   echo "skipped: needs a Hydra mpiexec (Intel MPI or MPICH)"
   exit 77
fi
if [ $((nso % 2)) -ne 0 ]; then
   echo "NSO must be even"
   exit 1
fi

half=$((nso / 2))
machines=$(mktemp machines.XXXXXX)
# Hydra places ranks in the order of the lines, so a host may appear twice.
printf "%s:%d\n%s:%d\n%s:%d\n" "${hosts[0]}" $((nc + nsi)) "${hosts[1]}" $half "${hosts[0]}" $half > "$machines"

"$mpiexec" -n $((nc + nsi + nso)) -machinefile "$machines" "$exe" -nc "$nc" -nsi "$nsi" -nso "$nso" "$@"
status=$?
rm -f "$machines"
exit $status
