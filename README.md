# fortsuite

Runs the test suites of other Fortran compilers, and well-known projects, with [ffc](https://github.com/lazy-fortran/ffc). The verdicts of gfortran decide what is right.

| Suite | Programs | Source |
|---|---|---|
| `gcc` | 8,636 | `gfortran.dg` of GCC |
| `libgomp` | 594 | `libgomp.fortran` of GCC |
| `lfortran` | 8,450 | `integration_tests` of LFortran |
| `fortfront` | 1,840 | collection of [FortFront](https://github.com/lazy-fortran/fortfront) |
| `fujitsu` | 78,897 | Fortran part of the [compiler test suite](https://github.com/fujitsu/compiler-test-suite) of Fujitsu |
| projects | 23 | LAPACK, stdlib, fpm and others, in [projects.txt](projects.txt) |

## Use

ffc, built with its command `make_command`, and FortFront stand beside this folder. The tests run with [fo](https://github.com/lazy-fortran/fo).

| Command | Runs |
|---|---|
| `sh run.sh fetch` | downloads the sources |
| `sh run.sh open` | only what is in `results/`, 1 minute |
| `sh run.sh all` | everything that has not passed with this ffc, 7 minutes on 32 cores |
| `sh run.sh projects` | builds and tests the projects, up to 5 minutes |
| `sh run.sh results` | prints the table and writes `results/` |
| `sh run.sh groups` | counts the reasons for what is not right |

`SUITE=gcc` chooses one suite, `FFC=FOLDER` another ffc. A program runs alone with `fo test test_gcc::abstract_type_1.f90`.

A pass holds until ffc changes. Then each program is translated again, but it is linked and run only if its object files, the runtime library or
the answer of gfortran have changed. Programs with threads always run. Without the folder `build/right` everything runs.

## Verdicts

| Verdict | Meaning |
|---|---|
| right | same output and status as with gfortran. For an invalid program: rejected at a line where gfortran reports an error |
| other output, wrong | the output or the status differs |
| rejected, broken | a valid program is not translated, with a message that names the line or without one |
| accepts invalid | ffc translates a program that gfortran rejects |
| other line | an invalid program is rejected, but at a line where gfortran sees nothing wrong |
| no judge | gfortran itself crashes |

Programs with OpenMP run with four threads, those of gfortran too. Programs that LFortran does not test with gfortran are right if they end without an error. A program that has to stop with an error, such as one with `dg-shouldfail`, is right if it does.

[reproducers](reproducers) has small programs on which gfortran, flang, ifx, nvfortran and LFortran disagree, with the right answers and links to the issues.

[exceptions.txt](exceptions.txt) lists programs with which ffc shall not do what the suite expects, each with the reason. Such a case fails as soon as its entry is no longer needed. `varies: ` in front of the reason stands for cases that chance or the machine decides, such as the order of threads or the rounding on ARM64. Everything else that is not right is a defect of ffc and stands in [results](results), for macOS on ARM64 in [results/macos](results/macos).

[options.txt](options.txt) gives a program an option of its own, with the reason. The programs there print or check the last digits of a `sum`, which depend on the order of the additions. The standard leaves this order open, and `-fno-associative-math` takes that of the elements.

A line is also right if a program of GCC expects an error there with `dg-error`, or if the message of gfortran names it as its second place. An error of gfortran does not make a program invalid if it only says that gfortran cannot do something, or if gfortran crashes. Such a program counts as valid, and so does a program of GCC in which no error is expected.

Numbers may differ in their last two digits, and lines of several threads or of C and Fortran may come in another order. Where the output of gfortran itself changes when its variables get other first values, it does not count.

## All compilers

The folder [compare](compare) runs gfortran 13 to 16, flang 22 and 23, ifx, nvfortran, LFortran and ffc on all programs, on a cluster with Slurm and Singularity.

```sh
sbatch image_job.sh                                # compilers.sqfs from flake.nix, without Nix on the cluster
IMAGE=none sh compare/images.sh FOLDER FFC FORTFRONT      # cases.sqfs and cases.txt, on a machine with fortsuite built
PARTS=40 sbatch --array=0-39%8 job.sh              # answers in out/, one line for each program in tables/
```

ifx and nvfortran are under the licences of Intel and NVIDIA. [compilers.txt](reports/compilers.txt) has the counts for the suite of Fujitsu.

## Licences

This repository is under the [MIT licence](LICENSE) and contains no program of the suites and projects, only their names and verdicts. [sources.txt](sources.txt) has the address, commit and licence of each source. `sh run.sh fetch` downloads exactly this commit and stops if its licence file is missing. SNAP and fortran_mpi, which LFortran also tests, are left out because they state no licence.
