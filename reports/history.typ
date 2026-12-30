#import "facts.typ": *
#import "bayes.typ": *
#import "processors.typ": *
#set page(paper: "a4", margin: 2.5cm, numbering: "1")
#set text(size: 11pt)
#set par(justify: true)
#show heading: set block(above: 1.2em, below: 0.7em)
#let f(x) = str(calc.round(x, digits: 2))
#let percent(x) = str(calc.round(100 * x)) + " %"
#let lines = read("round4_first.txt").split("\n").filter(l => l.len() > 0 and not l.starts-with("#")).map(l => l.split(regex(" +")).filter(w => w.len() > 0))
#let build(c) = { let t = lines.filter(l => l.at(1) == c).map(l => float(l.at(5))).sorted(); (t.at(3) + t.at(4)) / 2 }
#align(center, text(16pt, weight: "bold")[Progress of the Fortran compiler ffc])
#align(center)[30 December 2026, 4:10 UTC. Fifth report]

*Speed on programs that ffc had never seen.* ffc needs #f(compared.at(0).at(1)) times as long as gfortran (95 % range #f(compared.at(0).at(2)) to #f(compared.at(0).at(3))). The version of the fourth report needs #f(unseen_loops.mean) on the same programs, the version without optimiser #f(unseen_before.mean).

*Generalisation.* The 23 programs used for tuning became #f(gain_seen.median) times faster since the fourth report and now need #f(unseen_functions.seen) times as long as gfortran. The eight unseen programs became only #f(gain_unseen.median) times faster. With a probability of #percent(more_than_nothing) this is a true gain, but most of the work of this interval served the tuned programs alone.

*Correctness.* ffc gives the right result for #new_gcc.to % of the gfortran test suite and #new_lfortran.to % of the LFortran suite.

*Speed of the compiler.* ffc builds one of these programs in #calc.round(build("ffc")) ms, gfortran in #calc.round(build("gfortran")) ms (medians).

== Generalisation

Eight new programs form round 4: plasma waves on a grid, prediction from noisy points with a covariance matrix, a shock in a gas, alignment of genetic sequences, the magnetic field of coils, collision rates, the order of the nodes of a mesh, and light through thin layers. They were checked with gfortran and flang only and stored before any version of ffc built them.

#figure(image("generalisation.png", width: 100%), caption: [Mean time of ffc on tuned programs and on the new ones. Grey: single programs of round 4.])

#figure(table(columns: 4, align: (left, right, right, right), stroke: none,
  table.hline(), [Version of ffc], [Rounds 1 to 3, tuned on], [Round 4, unseen], [95 % range of round 4], table.hline(),
  ..(("without optimiser", unseen_before), ("first optimiser", unseen_first), ("with vectors", unseen_vectors), ("before tuning on round 1", unseen_start), ("third report", unseen_tuned), ("fourth report", unseen_loops), ("now", unseen_functions)).map(p => ([#p.at(0)], [#f(p.at(1).seen)], [#f(p.at(1).mean)], [#f(p.at(1).low) to #f(p.at(1).high)])).flatten(),
  table.hline()), caption: [Mean time relative to gfortran. The versions were measured together with 3 runs each, the first look at round 4 with 5.])

The gain $g = t_"before" \/ t_"now"$ is #f(gain_seen.median) (#f(gain_seen.low) to #f(gain_seen.high)) on the tuned programs and #f(gain_unseen.median) (#f(gain_unseen.low) to #f(gain_unseen.high)) on the unseen ones.

Two unseen programs stand out:

- The *covariance matrix* takes #f(newest.at(2).at(1) / newest.at(2).at(2)) times as long as with gfortran. Its loop reads one matrix element in every round that the loop might overwrite, and ffc gave up on vectors. This is repaired after the measurement: 158 million cycles in place of #calc.round(newest.at(2).at(1)), gfortran 121 on a quieter machine.
- *Collision rates* take #f(newest.at(1).at(1) / newest.at(1).at(2)) times as long. gfortran calculates powers, logarithms and roots of the temperature once in front of the loop, ffc in every round. This is next.

== All compilers on the unseen programs

#figure(table(columns: 7, align: (left, right, right, right, right, right, right), stroke: none,
  table.hline(), [Program], [ffc], [gfortran], [flang], [ifx], [nvfortran], [ffc / fastest], table.hline(),
  ..newest.map(p => ([#p.at(0).replace("_", " ")], ..p.slice(1, 6).map(x => if x > 0 [#calc.round(x)] else [wrong]), [#f(p.at(1) / calc.min(..p.slice(2, 6).filter(x => x > 0)))])).flatten(),
  table.hline(), [time to build in ms], ..("ffc", "gfortran", "flang", "ifx", "nvfortran").map(c => [#calc.round(build(c))]), [], table.hline()), caption: [First look at round 4. Time in million processor cycles, median time to build.])

#figure(table(columns: 3, align: (left, right, right), stroke: none,
  table.hline(), [ffc compared with], [Mean ratio], [95 % range], table.hline(),
  ..compared.map(p => ([#p.at(0)], [#f(p.at(1))], [#f(p.at(2)) to #f(p.at(3))])).flatten(),
  table.hline()), caption: [Bayesian estimate from the programs of round 4.])

ffc beats gfortran and flang on the mesh, flang and nvfortran on the shock, and nvfortran on the coils. On no program is it the fastest.

== Model and forecast

For program $p$ and version $v$ let $y_(p v) = ln(t_"ffc" \/ t_"gfortran")$. The model is $y_(p v) tilde N(mu_v, sigma_v^2)$ with flat priors for $mu_v$ and $ln sigma_v$. The mean ratio is $e^(mu_v)$. In $h$ hours of work, $mu$ on unseen programs falls by

$ Delta tilde N(d h, s^2 h) $

with flat priors for $d$ and $ln s$. The five intervals since the first optimiser give a mean fall of $d$ = #f(drift) per hour, that is #percent(1 - calc.exp(-drift)) less time.

#figure(image("forecast.png", width: 100%), caption: [Forecast of the mean ratio on unseen programs.])

#figure(table(columns: 4, align: (right, right, right, right), stroke: none,
  table.hline(), [Further hours], [Median ratio], [80 % range], [Probability to have passed gfortran], table.hline(),
  ..((6, after_6), (12, after_12)).map(p => ([#p.at(0)], [#f(p.at(1).mean)], [#f(p.at(1).low) to #f(p.at(1).high)], [#percent(p.at(1).passed)])).flatten(),
  table.hline()), caption: [Forecast.])

The ranges are wide because the gains came in jumps: #f(rate_5) per hour in the best interval, #f(rate_3) in the weakest. The model assumes equal gains without end, so the medians are rather too low.

*Correction of the forecast.* The fourth report gave 71 % for passing gfortran within 6 hours. Its model counted an interval of half an hour as much as one of five hours. The model above weights them by their length.

== Correctness

#figure(image("all.png", width: 100%), caption: [Right programs in the two suites. "Old" is the version up to 3 December, "new" the rewritten one.])

#figure(image("new.png", width: 100%), caption: [The new version.])

- Since the fourth report the gfortran suite has gained 99 right programs (now 7399 of 8575) and the LFortran suite 43 (8259 of 8450). The libgomp suite is at 536 of 578.
- *A wrong result in merged code.* With instructions that multiply and add at once, a loop with more numbers than registers could read the wrong memory. The benchmark program _boris push_ showed it, and no suite did. It is repaired. All 32 benchmark programs are now compared with gfortran at three option levels before each change is merged. _boris push_ is left out of the tables above.
- *Correction of the third and fourth report.* The counts of the gfortran suite contained 43 programs that are no longer in the list. The right numbers are 7273 in place of 7316 and 7300 in place of 7343.

== Other processors

#figure(table(columns: 4, align: (left, right, right, right), stroke: none,
  table.hline(), [Processor], [Mean ratio], [Best program], [Worst program], table.hline(),
  ..processors.map(p => ([#p.at(0)], [#f(p.at(1))], [#f(p.at(2))], [#f(p.at(3))])).flatten(),
  table.hline()), caption: [Time of ffc relative to gfortran on round 1 with the version of the third report. The other machines have not been measured again since.])
