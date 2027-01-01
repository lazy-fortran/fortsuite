#!/bin/bash
# levels.sh FFC IMAGE: lines of bench/results for all compilers and levels on a node of a cluster, with 16 programs at a time:
#   srun -n1 -c16 bench/levels.sh FOLDER compilers.sqfs > bench/results/levels.txt
# FFC: the folder build/ffc of ffc. IMAGE: compilers.sqfs of compare/image_job.sh
set -eu
cd "$(dirname "$0")/.."
place=$(mktemp -d /dev/shm/levels-XXXX); trap 'rm -rf "$place"' EXIT
cp -r "$1" "$place/ffc"; cp -r bench app src "$place"; mkdir "$place/tmp"
echo "# $(grep -m1 'model name' /proc/cpuinfo | sed 's/.*: *//'), ${SLURM_CPUS_PER_TASK:-16} programs at a time, $(date +%F)"
# ffc needs the library of gfortran from the image, if gfortran has built it
singularity exec --containall --no-home --cleanenv --bind "$place:/work,$place/tmp:/tmp" --env 'TMPDIR=/tmp,LC_ALL=C,OMP_NUM_THREADS=1' \
  --env 'FFC=env LD_LIBRARY_PATH=/lib64 /work/ffc/bin' --pwd /work "$2" bash -c '
  gfortran16 -O2 src/bench_tools.f90 app/levels.f90 -o levels >&2
  for c in gfortran16 flang23 ifx nvfortran lfortran; do echo "# $($c --version 2>&1 | grep -m1 .)"; done
  grep -v "^#" bench/programs.txt | cut -d" " -f1 | xargs -P '"${SLURM_CPUS_PER_TASK:-16}"' -n 1 ./levels' < /dev/null
