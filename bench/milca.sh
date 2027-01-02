#!/bin/bash
# milca.sh FFC MILCA: builds all of MILCA (github.com/itpplasma/MILCA) with each line of bench/milca.txt, one after the other, and runs
# the tests of bench/milca_tests.txt, which take gfortran 1 to 5 s, each with all builds in turn on one core. Prints for pareto
#   TEST COMPILER LEVEL BUILD_MS RUN_MS VERDICT, BUILD_MS: all of MILCA on 16 cores, RUN_MS: processor time of the test, the least of 3
# FFC: the command ffc. MILCA: a folder with src and deps (fortfem, fortnum, ...). gfortran, gcc, cmake, ninja and OpenBLAS: from
# $FC, $CC and the path, all on the node's own disk or in memory, because a build starts them thousands of times
set -eu
here=$(cd "$(dirname "$0")" && pwd)
export place=$(mktemp -d /dev/shm/fortsuite-XXXX); trap 'rm -rf "$place"' EXIT
cp -r "$2/src" "$2/deps" "$place"; cd "$place"; mkdir tmp; export TMPDIR=$place/tmp
deps=(); for d in deps/*; do deps+=("-DFETCHCONTENT_SOURCE_DIR_$(basename "$d" | tr a-z- A-Z_)=$place/$d"); done
grep -v '^#' "$here/milca.txt" > levels
compiler_of() { [ "$1" = ffc ] && echo "$2" || echo "$FC"; }
# a build type of its own, because MILCA and its libraries add flags to those they know
while read -r name level flags; do
  cmake -S src -B "$name-$level" -G Ninja -DCMAKE_BUILD_TYPE=Level -DMILCA_BUILD_OPERATIONS=OFF \
    "-DCMAKE_Fortran_COMPILER=$(compiler_of "$name" "$1")" "-DCMAKE_Fortran_FLAGS_LEVEL=$flags" -DCMAKE_C_FLAGS_LEVEL=-O2 \
    "${deps[@]}" > "$name-$level.log" 2>&1 < /dev/null || tail -20 "$name-$level.log" >&2 &
done < levels
wait
echo "# $(grep -m1 'model name' /proc/cpuinfo | sed 's/.*: *//'), $("$FC" --version | head -1), $(date +%F)"
while read -r name level flags; do
  build=$name-$level; start=$(date +%s%3N)
  TIMEFORMAT='%U %S'; spent=$( { time ninja -j 16 -k 0 -C "$build" > "$build.log" 2>&1 < /dev/null || true; } 2>&1 )
  echo $(($(date +%s%3N) - start)) > "$build.ms"
  echo "# $name $level: built in $(cat "$build.ms") ms, processor seconds (user, system) $spent, $(grep -c '^FAILED' "$build.log") failed"
  grep -A4 '^FAILED' "$build.log" | head -20 >&2 || true
done < levels
one() {
  for round in 1 2 3; do while read -r name level flags; do
    t=$(mktemp -p .)
    spent=$( { TIMEFORMAT=%U; time OMP_NUM_THREADS=1 ctest --test-dir "$name-$level" -R "^$1\$" --timeout 120 > "$t" 2>&1; } 2>&1 ) || true
    verdict=wrong; grep -q '^100% tests passed' "$t" && verdict=right
    grep -q 'Timeout' "$t" && verdict=late
    echo "$1 $name $level $(cat "$name-$level.ms") $(awk -v s="$spent" 'BEGIN { printf "%d", 1000*s }') $verdict"
  done < levels; done | sort -t' ' -k2,3 -k6,6r -k5,5n | sort -u -s -t' ' -k2,3                 # the least of three, or a failure
}
export -f one
xargs -P $((${SLURM_CPUS_PER_TASK:-8}/2)) -I{} bash -c 'one {}' < "$here/milca_tests.txt"
