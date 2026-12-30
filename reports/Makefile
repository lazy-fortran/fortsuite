# usage: make -C reports, with typst and fortplot beside fortsuite: build/report/history.pdf
report:
	mkdir -p build/report
	fpm run --profile release history -- history.txt build/report
	fpm run --profile release speed -- ../bench/results/round1_first.txt ../bench/results/round1_versions.txt build/report
	cp history.typ build/report/ && typst compile build/report/history.typ
.PHONY: report
