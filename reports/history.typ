#set page(paper: "a4", margin: 2.5cm, numbering: "1")
#set text(size: 11pt)
#set par(justify: true)
#show heading: set block(above: 1.2em, below: 0.7em)
#show figure: set block(breakable: false)
#let f(x) = { let n = calc.round(x * 100); str(calc.quo(n, 100)) + "." + str(100 + calc.rem(n, 100)).slice(1) }
#let mean(values) = calc.exp(values.map(calc.ln).sum() / values.len())
// time of each program for each compiler and level, without programs that one of the compared ones gets wrong
#let read_levels(name) = {
  let all = (:)
  for l in read(name).split("\n").filter(l => l != "" and not l.starts-with("#")) {
    let (program, compiler, level, build, run, verdict) = l.split(" ").filter(w => w != "")
    if verdict == "right" {
      let of = all.at(program, default: (:))
      of.insert(compiler + " " + level, (float(build), float(run)))
      all.insert(program, of)
    }
  }
  all
}
#let compare(all, one, other, part: 1) = all.pairs().filter(p => one in p.at(1) and other in p.at(1)).map(p => (p.at(0).replace("_", " "), p.at(1).at(one).at(part) / p.at(1).at(other).at(part))).sorted(key: r => r.at(1))
#let total(all, one, other) = { let both = all.values().filter(p => one in p and other in p); both.map(p => p.at(one).at(1)).sum() / both.map(p => p.at(other).at(1)).sum() }
#let faster(rows) = rows.filter(r => r.at(1) < 1).len()
#let milca = read_levels("milca.txt")
#let levels = read_levels("levels.txt")
#let of_milca = compare(milca, "ffc O3-v3", "gfortran O3-v3")
#let fair_milca = compare(milca, "ffc conventional-v3", "gfortran O3-v3")
#let built(name) = milca.values().filter(p => name in p).first().at(name).at(0) / 1000
#align(center, text(16pt, weight: "bold")[Progress of the Fortran compiler ffc])
#align(center)[2 January 2027. Fifteenth report]

- *#link("https://github.com/lazy-fortran/ffc/releases/tag/v0.3.0")[ffc 0.3.0] is released.* No defect is known that is not repaired, except for the limits at the end.
- *MILCA runs faster than with gfortran 16.2:* the 176 tests need #f(mean(of_milca.map(r => r.at(1)))) times the time on average. ffc is faster on #faster(of_milca) of #of_milca.len().
- *Without the work across files* that gfortran does not do by default, the factor is #f(mean(fair_milca.map(r => r.at(1)))).
- *MILCA is built in #f(built("ffc O3-v3")) s,* with gfortran in #f(built("gfortran O3-v3")) s, on 16 cores.
- *The suites* have no open program. Every program is right or an exception with a stated reason in #link("https://github.com/lazy-fortran/fortsuite/blob/main/exceptions.txt")[`exceptions.txt`].

= Speed of MILCA

#let milca_levels = ("ffc O3-v3", "ffc conventional-v3", "ffc fast-v3", "gfortran O2", "gfortran O3", "gfortran O3-v3", "gfortran fast-v3")
#figure(table(columns: 5, align: (left, right, right, right, right), stroke: none, inset: (x: 8pt, y: 4pt),
  table.hline(),
  table.header([Compiler and level], [Mean time], [Sum of times], [Tests faster], [Build in s]),
  table.hline(stroke: 0.5pt),
  ..milca_levels.map(l => { let rows = compare(milca, l, "gfortran O3-v3")
    (l, f(mean(rows.map(r => r.at(1)))), f(total(milca, l, "gfortran O3-v3")), if l == "gfortran O3-v3" [--] else [#faster(rows) of #rows.len()], f(built(l))) }).flatten(),
  table.hline()),
  caption: [Times divided by those of gfortran 16.2 with `-O3 -march=x86-64-v3`, one thread, least of three runs on an AMD EPYC 9455. v3: AVX2 and FMA. fast: real operations in any order. conventional: ffc with `-fconventional`, which calls procedures of other files instead of inlining them, adds the elements of `sum` in their order and runs `do concurrent` on one thread.])

#figure(image("ratios.pdf", width: 85%), caption: [All tests of MILCA, sorted for each level. Below 1 ffc is faster.])

The slowest tests with the default level are #of_milca.slice(-5).rev().map(r => [#r.at(0) (#f(r.at(1)))]).join([, ], last: [ and ]).

#figure(image("milca.pdf", width: 92%), caption: [Time to build MILCA and speed of its tests. Up and left is better. The line joins the levels that no other one beats in both. Only tests that pass at all levels count.])

= Speed of #levels.len() single programs, all compilers

#let single = compare(levels, "ffc O3-v3", "gfortran O3-v3")
#let level_names = (("ffc", "O3-v3"), ("ffc", "conventional-v3"), ("ffc", "fast-v3"), ("gfortran", "O3-v3"), ("gfortran", "fast-v3"), ("flang", "O3-v3"), ("flang", "fast-v3"), ("ifx", "O3-v3"), ("ifx", "fast-v3"), ("nvfortran", "O3-v3"), ("nvfortran", "fast-v3"), ("lfortran", "fast"))
#figure(table(columns: 4, align: (left, right, right, right), stroke: none, inset: (x: 8pt, y: 3pt),
  table.hline(),
  table.header([Compiler and level], [Run time], [Compile time], [Programs]),
  table.hline(stroke: 0.5pt),
  ..level_names.map(((c, l)) => { let n = c + " " + l
    (n, f(mean(compare(levels, n, "gfortran O3-v3").map(r => r.at(1)))), f(mean(compare(levels, n, "gfortran O3-v3", part: 0).map(r => r.at(1)))), str(compare(levels, n, "gfortran O3-v3").len())) }).flatten(),
  table.hline()),
  caption: [Geometric means, divided by gfortran `O3-v3`. Programs: those that both translate correctly. Flang 23.1, ifx 2026.2, nvfortran 26.11, LFortran 0.71. ifx and nvfortran at O3-v3 with the options that keep the order of real operations.])

#figure(image("pareto.pdf", width: 92%), caption: [Time to compile and link against speed of the programs, all levels. Only the programs that all compilers get right count: ifx fails on one.])

#let bar(r) = { let w = calc.min(r.at(1), 1.5) * 4cm
  (text(8.5pt, r.at(0)), box(width: 1.5 * 4cm, height: 7pt, { place(rect(width: w, height: 7pt, fill: if r.at(1) < 1 { rgb("#0072B2") } else { rgb("#E69F00") }, stroke: none)); place(dx: 4cm, line(length: 9.6pt, angle: 90deg, stroke: 1pt)) }), text(8.5pt, f(r.at(1)))) }
#figure(grid(columns: (auto, auto, auto), column-gutter: 5pt, row-gutter: 2.6pt, align: (right, left, right), ..single.map(bar).flatten()),
  caption: [Run time of ffc divided by gfortran 16.2, `-O3 -march=x86-64-v3`, one core. Black line: equal. Blue: ffc is faster.])

= Test suites

#figure(table(columns: 6, align: (left, right, right, right, right, right), stroke: none, inset: (x: 8pt, y: 4pt),
  table.hline(),
  table.header([], [], table.cell(colspan: 2, align: center)[Linux x86-64], table.cell(colspan: 2, align: center)[macOS ARM64],
  [Suite], [Programs], [Right], [Exceptions], [Right], [Exceptions]),
  table.hline(stroke: 0.5pt),
  [Fujitsu], [78 897], [78 711], [186], [--], [--],
  [gfortran], [8 574], [8 447], [127], [8 445], [129],
  [LFortran], [8 450], [8 322], [128], [8 322], [128],
  [OpenMP of gfortran], [578], [572], [6], [570], [8],
  [FortFront], [1 904], [1 902], [2], [1 901], [3],
  table.hline(stroke: 0.5pt),
  [All], [98 403], [97 954], [449], [--], [--],
  table.hline()),
  caption: [Linux: the release, run on 2 January. macOS: M3 Ultra, run on 31 December. Since then only the tests of ffc itself ran there. The Fujitsu suite was not measured on macOS.])

#figure(image("fujitsu.png", width: 80%), caption: [Open programs of the Fujitsu suite, Linux. The first count compared the output byte by byte, the later ones without regard to blanks and surplus digits, which explains part of the first step. The 186 programs of the last one are exceptions.])

#figure(image("new.png", width: 80%), caption: [Right programs of ffc in the three large suites, Linux.])

= Defects of ffc repaired since the fourteenth report

#figure(table(columns: (auto, 1fr), align: (left, left), stroke: none, inset: (x: 6pt, y: 3pt),
  table.hline(),
  table.header([Part], [What was wrong]),
  table.hline(stroke: 0.5pt),
  [Processors], [programs without `-march` used AVX in one case and crashed on processors without it],
  [OpenMP], [a counter of threads could lose an update],
  [`real(16)`], [powers with large exponents, wrong by up to 9~000 units in the last place],
  [Optimiser], [crash of the compiler on a loop that some jumps enter from the side],
  [Optimiser], [hundreds of nested loops took endless time],
  [Optimiser], [a load in front of its condition, which can lie far behind the array],
  [Pointers], [a component with a first target such as `z%im` overwrote the memory behind it],
  [Mistakes], [`open (72, ...)` was rejected, because the code of a word of DEC had the same number],
  [Time], [local time behind the table of a time zone file, and the variable `TZ`],
  [Time], [`system_clock` on Linux took 430~ns, now about 20~ns],
  [Reads], [an optimised program could read in front of a table and crash],
  [Mistakes], [literals beyond their kind such as `128_1`, and empty ranges of images, were accepted],
  [Linking], [`-static -fopenmp` needed the static library of gcc],
  table.hline()), caption: [Each repair has a test in ffc or in one of its parts.])

= Other compilers on the Fujitsu suite

#let compilers = read("compilers.txt").split("\n").filter(l => l.len() > 0 and not l.starts-with("#")).map(l => l.split("\t"))
#let thousands(t) = if t.len() > 3 { t.slice(0, t.len() - 3) + " " + t.slice(t.len() - 3) } else { t }
#figure(table(columns: 5, align: (left, right, right, right, right), stroke: none, inset: (x: 8pt, y: 4pt),
  table.hline(),
  table.header([Compiler], [Stated result], [Share], [Rejected], [Compiler crashes]),
  table.hline(stroke: 0.5pt),
  ..compilers.map(c => (c.at(0), thousands(c.at(1)), [#calc.round(100 * float(c.at(1)) / float(c.at(4)), digits: 1) %], thousands(c.at(2)), thousands(c.at(3)))).flatten(),
  table.hline()),
  caption: [76~907 programs for which the suite states a result, Linux, without optimization. Each compiler has its default extensions to the standard, so a rejected program is not always a defect. The rest gives another output, stops or crashes. The count of LFortran is preliminary.])

= Issues

35 defects of gfortran are filed in `gcc-dev` and 16 issues on other compilers and on the standards in `fortsuite`. Each has a small program and the results of all compilers. ffc gives the right answer for all 43 programs that have one. The programs stand in #link("https://github.com/lazy-fortran/fortsuite/tree/main/reproducers")[`fortsuite/reproducers`].

#let issues = read("issues.txt").split("\n").filter(l => l.len() > 0 and not l.starts-with("#")).map(l => l.split("\t"))
#let issue_table(group) = table(columns: (auto, 1fr), stroke: none, inset: (x: 4pt, y: 2.5pt),
  ..issues.filter(i => i.at(0) == group).map(i => (
    link("https://github.com/" + i.at(1) + "/issues/" + i.at(2), text(fill: rgb("#0072B2"))[#i.at(1).split("/").at(1) \##i.at(2)]),
    [#i.at(3)#if i.at(4) != "" [ (also #link("https://gcc.gnu.org/" + i.at(4), text(fill: rgb("#0072B2"), i.at(4))))]])).flatten())

*gfortran: wrong result without a message*
#issue_table("wrong")
*gfortran: accepted by an older version, rejected now*
#issue_table("regression")
*gfortran: valid program rejected*
#issue_table("rejected")
*gfortran: compiler crash (ICE)*
#issue_table("crash")
*Other compilers*
#issue_table("compiler")
*Unclear or contradictory: standard, OpenMP or suite*
#issue_table("open")

= Limits

- *Speed:* #(of_milca.len() - faster(of_milca)) tests of MILCA are slower than with gfortran, at most by a factor of #f(of_milca.last().at(1)). The other compilers were not measured with MILCA.
- *Parallel work:* a program has one image. A task of OpenMP runs at once in the thread that meets it, and `target` runs on the host.
- *Processors:* x86-64 and ARM64 on Linux, ARM64 on macOS. The programs of the last figures were measured on x86-64 only.
