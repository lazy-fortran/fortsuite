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
| Round 4 | 8 of `bench/programs.txt` | opened with ffc 1331d41 |
| Final set | programs of the pinned projects in `projects.txt` | only at milestones |

The order of the lot is that of the SHA-256 sums of `NAME 2026-12-30`. The first eight are round 1, the others round 2. The programs of rounds 3 and 4 were written later, checked with gfortran and flang only, and stored before any ffc ran them.

## Measurement

`benchmark ROUND RUNS` prints processor cycles in user mode (least of all runs), build time (least of three) and the verdict. A time counts only if the output agrees with that of gfortran within the tolerance in `bench/programs.txt`. The options in `bench/compilers.txt` allow no change of the order of real operations beyond the default of the compiler.

## Model

The ratio of two compilers for program $p$ is $r_p = t_{\mathrm{ffc},p}/t_{\mathrm{other},p}$, with

$$\ln r_p \sim N(\mu, \sigma^2), \qquad p(\mu, \ln\sigma) = \mathrm{const}.$$

$e^\mu$ is the mean ratio. Its range follows from Student's distribution with $n-1$ degrees of freedom, and the range for one further program from the same distribution, wider by $\sqrt{n+1}$.

The gain of a piece of work is $g = t_\mathrm{before}/t_\mathrm{after}$ for each program, with the same model for $\ln g$. On the opened rounds it shows what the tuning did to its own programs, on the newest round what carries over.

For the forecast, $\mu$ on unseen programs falls by a rate $r$ for each hour,

$$\mu(h) = \mu_\mathrm{now} - r h, \qquad r \sim N(\bar r, \sigma_r^2),$$

with $\bar r$ and $\sigma_r$ from the intervals between the versions of ffc. A few rates say little about $\sigma_r$, so it has the prior of one more observation that is off by $\bar r/2$. Equal gains without end are too hopeful, because easy defects are repaired first.

## Reports

`reports/` makes the figures and the PDF from `history.txt` and `bench/results/`. Figures and PDF are not stored here.
