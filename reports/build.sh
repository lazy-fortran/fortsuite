#!/bin/sh
# The report build/report/history.pdf. It needs typst, and fortplot beside fortsuite.
set -eu
cd "$(dirname "$0")"
mkdir -p build/report
fpm run --profile release history -- history.txt build/report
fpm run --profile release bayes -- ../bench/results/opened_versions.txt ../bench/results/round4_versions.txt ../bench/results/round4_first.txt build/report
fpm run --profile release pareto -- ../bench/results/levels.txt build/report/pareto.pdf
fpm run --profile release pareto -- ../bench/results/milca.txt build/report/milca.pdf 'tests of MILCA'
fpm run --profile release ratios -- ../bench/results/milca.txt build/report/ratios.pdf
cp ../bench/results/milca.txt ../bench/results/levels.txt compilers.txt issues.txt history.typ build/report/
typst compile build/report/history.typ
