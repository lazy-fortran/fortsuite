#import "facts.typ": *
#import "speed.typ": *
#set page(paper: "a4", margin: 2.5cm, numbering: "1")
#set text(size: 11pt)
#set par(justify: true)
#show heading: set block(above: 1.2em, below: 0.7em)
#let f(x) = str(calc.round(x, digits: 2))
#align(center, text(16pt, weight: "bold")[Progress of the Fortran compiler ffc])
#align(center)[30 December 2026, 0:00 UTC. Second report, replaces the first one]

*Correctness.* ffc gives the right result for #new_gcc.to % of the gfortran test suite and #new_lfortran.to % of the LFortran suite. The version up to 3 December had reached #old_gcc.to % and #old_lfortran.to %.

*Speed of the programs.* On eight programs that were never used for tuning, ffc has become #calc.round(version_before / version_now, digits: 1) times faster in 7.6 hours. Its programs still need #f(compared.at(0).at(1)) times as long as those of gfortran.

*Speed of the compiler.* ffc translates one of these programs in #calc.round(build.ffc) ms, the fastest other compiler in #calc.round(calc.min(build.gfortran, build.flang, build.ifx, build.nvfortran)) ms.

== Speed on unseen programs

The eight programs were written for this test and drawn by lot from 16. They calculate particle orbits, averages over orbits, differential equations, heat conduction, eigenvalues and least squares, sort records and count words. All compilers optimise fully for AVX2, and none may change the order of real operations beyond its default. Every result agrees with that of gfortran.

#figure(image("versions.png", width: 100%), caption: [Time of the programs translated by four versions of ffc. Grey: single programs.])

The step to #version_vectors came from vectors. The work after it was tuned on ten cases of a drawing program and brought only from #version_vectors to #version_now here.

#figure(image("compilers.png", width: 100%), caption: [Processor time of each program. The numbers of the programs are those of the table.])

#figure(table(columns: 8, align: (right, left, right, right, right, right, right, right), stroke: none,
  table.hline(), [], [Program], [ffc], [gfortran], [flang], [ifx], [nvfortran], [ffc / fastest], table.hline(),
  ..programs.enumerate().map(((i, p)) => ([#(i + 1)], [#p.at(0).replace("_", " ")], ..p.slice(1, 6).map(x => [#calc.round(x)]), [#p.at(6)])).flatten(),
  table.hline()), caption: [Time in million processor cycles.])

The two largest gaps have known causes. ffc does not calculate several values at once in the loops of _boris push_ and _heat 3d_. In _sorted records_ and _token table_ most of the time goes into its run-time library for texts.

== Estimate for other programs

#figure(table(columns: 4, align: (left, right, right, right), stroke: none,
  table.hline(), [ffc compared with], [Mean ratio], [95 % range of the mean], [95 % range of one further program], table.hline(),
  ..compared.map(p => ([#p.at(0)], [#f(p.at(1))], [#f(p.at(2)) to #f(p.at(3))], [#f(p.at(4)) to #f(p.at(5))])).flatten(),
  table.hline()), caption: [Bayesian estimate from eight programs. The logarithm of the ratio is taken as normally distributed, with flat priors for the mean and the logarithm of the spread.])

A date for passing the other compilers needs the second round. ffc is now improved on these eight programs. The other eight stay closed until then, and their first result shows how much of the gain carries over to new code.

== Correctness

#figure(image("all.png", width: 100%), caption: [Right programs in the two suites. "Old" is the version up to 3 December, "new" the rewritten one.])

#figure(image("new.png", width: 100%), caption: [The new version. After hour 55 the work went into speed.])

- The old version gained #calc.round(old_gcc.gained / old_gcc.days, digits: 1) programs of the gfortran suite a day, the new one #new_gcc.gained in the first 32 hours. The suites and the rules for counting differ between the two versions.
- The work on speed had broken 21 LFortran programs. They are repaired, and a change that breaks a program is no longer accepted.
- 1373 programs of the gfortran suite are not right. In 917 ffc accepts an invalid program, in 134 it reports the error on another line, and about 320 are valid programs that fail.

*Correction.* The first report gave 7263 of 8636 programs for the gfortran suite. The count included 61 files for other machines. The right numbers are 7202 of 8575.
