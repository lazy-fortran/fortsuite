#!/bin/sh
# Runs the suites and projects with the ffc in FFC, the folder with its commands.
#   sh run.sh fetch                   the sources
#   sh run.sh open                    only what is in results/
#   sh run.sh all                     everything that has not passed with this ffc
#   sh run.sh projects                builds and tests the projects
#   sh run.sh results                 the table, and what is not right into results/
#   sh run.sh groups                  the most frequent reasons for what is not right
# SUITE=gcc chooses one suite: gcc, libgomp, lfortran, fortfront or fujitsu
set -eu
cd "$(dirname "$0")"
FFC=$(cd "${FFC:-../ffc/build/ffc/bin}" 2> /dev/null && pwd) || FFC=
export FFC
suite=${SUITE:-*}

# Changes only when ffc does, because a pass holds until then
note_compiler() {
  [ -n "$FFC" ] || { echo "no ffc: build it as its README says, or name its folder bin in FFC" >&2; exit 1; }
  cat "$FFC/../ffc" "$FFC/../fortran_to_a2" "$FFC"/../library.* | sha256sum > compiler.txt.new
  if cmp -s compiler.txt.new compiler.txt; then rm compiler.txt.new; else mv compiler.txt.new compiler.txt; fi
  mkdir -p build
  cat "$FFC"/../library.* "$FFC"/../libffc.a | sha256sum > build/library.txt
}

case ${1:-} in
  fetch)                                             # stdlib and fastGPT need fypp
    ./fetch.sh
    [ -x build/python/bin/fypp ] || { python3 -m venv build/python && build/python/bin/pip install -q fypp==3.2; } ;;
  open) note_compiler
    for file in results/$suite.txt; do
      name=${file#results/}
      cut -f 1 "$file" | sed "s/^/test_${name%.txt}::/"
    done | tr '\n' '\0' | xargs -0 fo test ;;
  all) note_compiler; fo test "test_$suite" ;;
  projects) note_compiler; fo test --all test_projects_slow ;;
  results) fo run summary gcc libgomp lfortran fortfront fujitsu ;;
  groups)
    # shellcheck disable=SC2086
    grep -arhv "^right$(printf '\t')" build/verdicts/$suite | sed -E 's/line [0-9]+: //; s/, gfortran: .*//; s/[0-9]+/N/g' |
      sed -E "s/'[^']*'/'...'/g; s|/[^ ]*/||g" | cut -c1-100 | sort | uniq -c | sort -rn | head -40 ;;
  *) sed -n '/^#   /s/^# *//p' "$0"; exit 1 ;;
esac
