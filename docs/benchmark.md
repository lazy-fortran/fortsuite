# Benchmark of ffc against other compilers

Question: how fast are the programs of ffc on code that nobody has tuned it for, and when does it pass the other compilers?

## Procedure

Tuning and testing alternate on programs drawn by lot, so each program is a test once and belongs to the tuning set afterwards. Statistics calls this prequential evaluation (test, then train).

1. A round is opened. All compilers build and run its programs with a fixed ffc. This first look is recorded in `bench/results/` and is the only evidence for other code.
2. ffc is improved on all opened programs. A change stays only if no opened program gets clearly slower and no program of the suites that was right fails.
3. The next round is opened with the improved ffc.

| Set | Programs | Use |
|---|---|---|
| Round 1 | 8 of `bench/programs.txt` | opened with ffc 88545ba |
| Round 2 | 8 of `bench/programs.txt` | opened with ffc e993012 |
| Round 3 | 8 of `bench/programs.txt` | opened with ffc 2655353 |
| Round 4 | 8 of `bench/programs.txt` | opened with ffc 9b02862 |
| Final set | programs of the pinned projects in `projects.txt` | only at milestones |

The order of the lot is that of the SHA-256 sums of `NAME 2026-12-30`. The first eight are round 1, the others round 2. The programs of rounds 3 and 4 were written later, checked with gfortran and flang only, and stored before any ffc ran them.

## Measurement

`benchmark ROUND RUNS` prints processor cycles in user mode (least of all runs), build time (least of three) and the verdict. A time counts only if the output agrees with that of gfortran within the tolerance in `bench/programs.txt`. The options in `bench/compilers.txt` allow no change of the order of real operations beyond the default of the compiler.

## Compile time against speed

`levels PROGRAM...` measures all optimisation levels in `bench/levels.txt`, and `bench/levels.sh` runs it for all programs on a node of a cluster. `bench/results/levels.txt` has the result. The times are those of the clock, without that of an empty command: the least of 3 for compiling and linking, the least of 5 for running.

`bench/milca.sh` does the same with [MILCA](https://github.com/itpplasma/MILCA) and the levels in `bench/milca.txt`: the build is that of the whole application with its libraries, about 2,000 Fortran files, on 16 cores. The programs are the 176 tests in `bench/milca_tests.txt`, each with one thread. All builds are on one node, one after the other, and each test runs with all of them in turn on one core, three times, of which the least counts. The level `conventional` of ffc leaves out what gfortran does only with further options. Compilers, sources and temporary files are in memory. `bench/results/milca.txt` has the result.

`reports/build.sh` draws the figures `pareto.pdf`, `milca.pdf` and `ratios.pdf` from these results with fortplot. `ratios.pdf` has the time of ffc divided by that of gfortran for each test of MILCA. In the other two, each point is one compiler at one level, with geometric means over the programs that all of them get right. lfortran is compared with gfortran `-O2` on those that it gets right. A level is on the Pareto front if no other one is at least as good in both measures and better in one.

## Model

The ratio of two compilers for program $p$ is $r_p = t_{\mathrm{ffc},p}/t_{\mathrm{other},p}$, with

$$\ln r_p \sim N(\mu, \sigma^2), \qquad p(\mu, \ln\sigma) = \mathrm{const}.$$

$e^\mu$ is the mean ratio. Its range follows from Student's distribution with $n-1$ degrees of freedom, and the range for one further program from the same distribution, wider by $\sqrt{n+1}$.

The gain of a piece of work is $g = t_\mathrm{before}/t_\mathrm{after}$ for each program, with the same model for $\ln g$. On the opened rounds it shows what the tuning did to its own programs, on the newest round what carries over.

For the forecast, $\mu$ on unseen programs is a random walk with a drift. In an interval of $h$ hours of work it falls by

$$\Delta \sim N(d h, s^2 h), \qquad p(d, \ln s) = \mathrm{const},$$

with $d$ and $s$ from the intervals between the versions of ffc. The model has no slower gains later on, although easy defects are repaired first.

## Reports

`reports/` makes the figures and the PDF from `history.txt` and `bench/results/`. Figures and PDF are not stored here.
