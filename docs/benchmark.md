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
| Round 2 | 8 of `bench/programs.txt` | closed |
| Final set | programs of the pinned projects in `projects.txt` | only at milestones |

The order of the lot is that of the SHA-256 sums of `NAME 2026-12-30`. The first eight are round 1.

## Measurement

`benchmark ROUND RUNS` prints processor cycles in user mode (least of all runs), build time (least of three) and the verdict. A time counts only if the output agrees with that of gfortran within the tolerance in `bench/programs.txt`. The options in `bench/compilers.txt` allow no change of the order of real operations beyond the default of the compiler.

## Model

The ratio of two compilers for program $p$ is $r_p = t_{\mathrm{ffc},p}/t_{\mathrm{other},p}$, with

$$\ln r_p \sim N(\mu, \sigma^2), \qquad p(\mu, \ln\sigma) = \mathrm{const}.$$

$e^\mu$ is the mean ratio. Its range follows from Student's distribution with $n-1$ degrees of freedom, and the range for one further program from the same distribution, wider by $\sqrt{n+1}$.

## Reports

`reports/` makes the figures and the PDF from `history.txt` and `bench/results/`. Figures and PDF are not stored here.
