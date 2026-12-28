# Runs the suites and projects with the ffc in FFC. T: seconds. SUITE: gcc, libgomp, lfortran or fortfront
FFC ?= $(abspath ../ffc/build/ffc/bin)
T ?= 60
SUITES := gcc libgomp lfortran fortfront
SUITE ?= *
export FFC

quick: compiler.txt              # what failed last and random others, for T seconds
	fo test 'test_$(SUITE)' --time $(T) --summary
open: compiler.txt               # only what failed last
	fo test 'test_$(SUITE)' -E 'failed()' --summary
all: compiler.txt                # everything that has not passed with this ffc
	fo test 'test_$(SUITE)' --summary
projects: compiler.txt           # builds and tests well-known projects
	fo test --all test_projects_slow --summary
results:                         # the table, and what is not right into results/
	@fo exec summary $(SUITES)
groups:                          # the most frequent reasons for what is not right
	@grep -arhvP '^right\t' build/verdicts/$(SUITE) | sed -E 's/line [0-9]+: //; s/, gfortran: .*//; s/[0-9]+/N/g' | \
	  sed -E "s/'[^']*'/'...'/g; s|/[^ ]*/||g" | cut -c1-100 | sort | uniq -c | sort -rn | head -40
fetch:                           # stdlib and fastGPT need fypp
	./fetch.sh
	[ -x build/python/bin/fypp ] || { python3 -m venv build/python && build/python/bin/pip install -q fypp==3.2; }
# Changes only when ffc does, because a pass holds until then
compiler.txt: FORCE
	@cat $(FFC)/../ffc $(FFC)/../driver $(FFC)/../fortran_to_a2 $(FFC)/../library.x86_64 | sha256sum > $@.new
	@cmp -s $@.new $@ && rm $@.new || mv $@.new $@
FORCE:
.PHONY: quick open all projects results groups fetch FORCE
