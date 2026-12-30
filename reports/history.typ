#import "facts.typ": *
#import "speed.typ": *
#import "bayes.typ": *
#import "processors.typ": *
#set page(paper: "a4", margin: 2.5cm, numbering: "1")
#set text(size: 11pt)
#set par(justify: true)
#show heading: set block(above: 1.2em, below: 0.7em)
#let f(x) = str(calc.round(x, digits: 2))
#let percent(x) = str(calc.round(100 * x)) + " %"
#let lines = read("round3_first.txt").split("\n").filter(l => l.len() > 0 and not l.starts-with("#")).map(l => l.split(regex(" +")).filter(w => w.len() > 0))
#let build(c) = { let t = lines.filter(l => l.at(1) == c).map(l => float(l.at(5))).sorted(); (t.at(3) + t.at(4)) / 2 }
#align(center, text(16pt, weight: "bold")[Progress of the Fortran compiler ffc])
#align(center)[30 December 2026, 2:00 UTC. Fourth report]

*Speed on programs that ffc had never seen.* ffc needs #f(unseen_loops.mean) times as long as gfortran (95 % range #f(unseen_loops.low) to #f(unseen_loops.high)). The version of the third report needs #f(unseen_tuned.mean) on the same programs, the version without optimiser #f(unseen_before.mean).

*Generalisation.* The last changes were tuned on sixteen other programs, which became #f(gain_seen.median) times faster. The unseen programs became #f(gain_unseen.median) times faster. With a probability of #percent(more_than_nothing) this is a true gain.

*Speed of the compiler.* ffc builds one of these programs in #calc.round(build("ffc")) ms, gfortran in #calc.round(build("gfortran")) ms (medians).

*Correctness.* ffc gives the right result for #new_gcc.to % of the gfortran test suite and #new_lfortran.to % of the LFortran suite.

== Generalisation

Eight new programs form round 3: prime sieve, bodies that attract each other, conjugate gradients, linear systems with pivots, a search tree with pointers, particle transport with random numbers, Legendre functions, and packing of a text. They were checked with gfortran and flang only and stored before any version of ffc ran them.

#figure(image("generalisation.png", width: 100%), caption: [Mean time of ffc on opened programs and on the new ones. Grey: single programs of round 3.])

#figure(table(columns: 4, align: (left, right, right, right), stroke: none,
  table.hline(), [Version of ffc], [Rounds 1 and 2, tuned on], [Round 3, unseen], [95 % range of round 3], table.hline(),
  ..(("without optimiser", unseen_before), ("first optimiser", unseen_first), ("with vectors", unseen_vectors), ("before tuning on round 1", unseen_start), ("third report", unseen_tuned), ("now", unseen_loops)).map(p => ([#p.at(0)], [#f(p.at(1).seen)], [#f(p.at(1).mean)], [#f(p.at(1).low) to #f(p.at(1).high)])).flatten(),
  table.hline()), caption: [Mean time relative to gfortran.])

The gain $g = t_"before" \/ t_"now"$ of the last changes is #f(gain_seen.median) (#f(gain_seen.low) to #f(gain_seen.high)) on the opened programs and #f(gain_unseen.median) (#f(gain_unseen.low) to #f(gain_unseen.high)) on the unseen ones. Most of it comes from linear systems (2.1 times faster) and the search tree (1.7 times). Particle transport and the prime sieve became about 10 % slower.

The opened programs still have the higher ratio. Round 2 had two programs that hit serious defects, and both are repaired:

#figure(table(columns: 5, align: (left, right, right, right, left), stroke: none,
  table.hline(), [Program], [Third report], [Now], [gfortran], [Cause], table.hline(),
  [lattice flow], [4799], [662], [146], [old and new forms of instructions mixed],
  [fourier], [3272], [420], [148], [complex numbers copied through memory],
  [image filter], [866], [516], [144], [loops over array arguments without vectors],
  table.hline()), caption: [Time in million processor cycles.])

== All compilers on the unseen programs

#figure(table(columns: 7, align: (left, right, right, right, right, right, right), stroke: none,
  table.hline(), [Program], [ffc], [gfortran], [flang], [ifx], [nvfortran], [ffc / fastest], table.hline(),
  ..newest.map(p => ([#p.at(0).replace("_", " ")], ..p.slice(1, 6).map(x => if x > 0 [#calc.round(x)] else [wrong]), [#f(p.at(1) / calc.min(..p.slice(2, 6).filter(x => x > 0)))])).flatten(),
  table.hline(), [time to build in ms], ..("ffc", "gfortran", "flang", "ifx", "nvfortran").map(c => [#calc.round(build(c))]), [], table.hline()), caption: [First look at round 3. Time in million processor cycles, median time to build.])

#figure(table(columns: 3, align: (left, right, right), stroke: none,
  table.hline(), [ffc compared with], [Mean ratio], [95 % range], table.hline(),
  ..compared.map(p => ([#p.at(0)], [#f(p.at(1))], [#f(p.at(2)) to #f(p.at(3))])).flatten(),
  table.hline()), caption: [Bayesian estimate from the programs of round 3.])

ffc is the fastest compiler to build and the slowest result on average. It beats ifx on packing, nvfortran on linear systems, and flang on the search tree and conjugate gradients.

== Model and forecast

For program $p$ and version $v$ let $y_(p v) = ln(t_"ffc" \/ t_"gfortran")$. The model is $y_(p v) tilde N(mu_v, sigma_v^2)$ with flat priors for $mu_v$ and $ln sigma_v$. The mean ratio is $e^(mu_v)$. For the forecast, $mu$ falls by a rate $r$ for each hour:

$ mu(h) = mu_"now" - r h, quad r tilde N(macron(r), sigma_r^2). $

The four intervals since the first optimiser give $r$ = #f(rate_2), #f(rate_3), #f(rate_4) and #f(rate_5) per hour on the unseen programs.

#figure(image("forecast.png", width: 100%), caption: [Forecast of the mean ratio on unseen programs, if the work goes on at the rates so far.])

#figure(table(columns: 4, align: (right, right, right, right), stroke: none,
  table.hline(), [Further hours], [Median ratio], [80 % range], [Probability to have passed gfortran], table.hline(),
  ..((6, after_6), (12, after_12), (24, after_24)).map(p => ([#p.at(0)], [#f(p.at(1).mean)], [#f(p.at(1).low) to #f(p.at(1).high)], [#percent(p.at(1).passed)])).flatten(),
  table.hline()), caption: [Forecast.])

The model assumes equal gains without end, so it is too hopeful: the easy defects are repaired first. FMA instructions, which gfortran uses here and ffc does not, are one known reason for the remaining distance.

*Correction.* The third report gave the version tuned on round 1 a time one hour too late. Its rates were therefore too small. It also said that the tuning did not generalise. That rested on _lattice flow_ alone. On round 3 the same tuning changed nothing on average (#f(unseen_start.mean) before, #f(unseen_tuned.mean) after).

== Other processors

#figure(table(columns: 4, align: (left, right, right, right), stroke: none,
  table.hline(), [Processor], [Mean ratio], [Best program], [Worst program], table.hline(),
  ..processors.map(p => ([#p.at(0)], [#f(p.at(1))], [#f(p.at(2))], [#f(p.at(3))])).flatten(),
  table.hline()), caption: [Time of ffc relative to gfortran on round 1 with the version of the third report. The same program files ran on all machines.])

== Correctness

#figure(image("all.png", width: 100%), caption: [Right programs in the two suites. "Old" is the version up to 3 December, "new" the rewritten one.])

#figure(image("new.png", width: 100%), caption: [The new version.])

- Since the third report the gfortran suite has gained 27 right programs (now 7343 of 8575), the LFortran suite 9 (8216 of 8450) and the libgomp suite 1 (537 of 578).
- Of the gfortran suite 1232 programs are not right yet. Most of them are invalid programs that ffc accepts.
