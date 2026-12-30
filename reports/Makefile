# usage: make -C reports, with typst and fortplot beside fortsuite: build/report/history.pdf
report:
	mkdir -p build/report
	fpm run --profile release history -- history.txt build/report
	fpm run --profile release bayes -- ../bench/results/opened_versions.txt ../bench/results/round4_versions.txt ../bench/results/round4_first.txt build/report
	cp ../bench/results/processors.typ ../bench/results/round4_first.txt build/report/
	cp history.typ build/report/ && typst compile build/report/history.typ
.PHONY: report
