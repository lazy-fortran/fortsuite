# usage: make -C reports, with typst and fortplot beside fortsuite: build/report/history.pdf
report:
	mkdir -p build/report
	fpm run --profile release history -- history.txt build/report
	fpm run --profile release speed -- ../bench/results/round1_first.txt ../bench/results/round1_versions.txt build/report
	cat ../bench/results/round1_five_versions.txt ../bench/results/round2_five_versions.txt > build/report/seen.txt
	fpm run --profile release bayes -- build/report/seen.txt ../bench/results/round3_versions.txt ../bench/results/round3_first.txt build/report
	cp ../bench/results/processors.typ ../bench/results/round3_first.txt build/report/
	cp history.typ build/report/ && typst compile build/report/history.typ
.PHONY: report
