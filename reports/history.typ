#set page(paper: "a4", margin: 2.5cm, numbering: "1")
#set text(size: 11pt)
#set par(justify: true)
#show heading: set block(above: 1.2em, below: 0.7em)
#show figure: set block(breakable: false)
#let f(x) = str(calc.round(x, digits: 2))
#let read_times(name) = read(name).split("\n").filter(l => l.len() > 0 and not l.starts-with("#")).map(l => l.split(" ")).map(l => (l.at(0).replace("_", " "), float(l.at(1)) / float(l.at(2)))).sorted(key: r => r.at(1))
#let mean(rows) = calc.exp(rows.map(r => calc.ln(r.at(1))).sum() / rows.len())
#let faster(rows) = rows.filter(r => r.at(1) < 1).len()
#let epyc = read_times("epyc_7452.txt")
#let mac = read_times("m3_ultra.txt")
#align(center, text(16pt, weight: "bold")[Progress of the Fortran compiler ffc])
#align(center)[31 December 2026, 18:00 UTC. Fourteenth report]

- *All five suites on Linux:* no program is open. 97~951 of 98~403 programs are right. The other 452 are exceptions, each with a stated reason.
- *Exceptions:* the program is invalid, depends on chance, or expects something else than the standard. They stand in #link("https://github.com/lazy-fortran/fortsuite/blob/main/exceptions.txt")[`exceptions.txt`].
- *Macs with ARM64:* the other four suites have no open program either. The Fujitsu suite was not measured there yet.
- *51 issues are filed:* 35 defects of gfortran in `gcc-dev`, 16 issues on other compilers and unclear rules in `fortsuite`. The tables below link all of them.
- *Defects of ffc itself are repaired in ffc,* the last ones since the thirteenth report stand below.

#figure(table(columns: 6, align: (left, right, right, right, right, right), stroke: none, inset: (x: 8pt, y: 4pt),
  table.hline(),
  table.header([], [], table.cell(colspan: 2, align: center)[Linux x86-64], table.cell(colspan: 2, align: center)[macOS ARM64],
  [Suite], [Programs], [Right], [Exceptions], [Right], [Exceptions]),
  table.hline(stroke: 0.5pt),
  [Fujitsu], [78 897], [78 708], [189], [--], [--],
  [gfortran], [8 574], [8 447], [127], [8 445], [129],
  [LFortran], [8 450], [8 322], [128], [8 322], [128],
  [OpenMP of gfortran], [578], [572], [6], [570], [8],
  [FortFront], [1 904], [1 902], [2], [1 901], [3],
  table.hline(stroke: 0.5pt),
  [All], [98 403], [97 951], [452], [--], [--],
  table.hline()),
  caption: [Complete runs of 31 December. Linux: ended at 17:57 UTC. Mac: M3 Ultra.])

#figure(image("fujitsu.png", width: 80%), caption: [Open programs of the Fujitsu suite, Linux. The first count compared the output byte by byte, the later ones without regard to blanks and surplus digits, which explains part of the first step. The 189 programs of the last one are exceptions.])

#figure(image("new.png", width: 80%), caption: [Right programs of ffc in the three large suites, Linux.])

= Defects of ffc repaired since the thirteenth report

#figure(table(columns: (auto, 1fr), align: (left, left), stroke: none, inset: (x: 6pt, y: 3pt),
  table.hline(),
  table.header([Part], [What was wrong]),
  table.hline(stroke: 0.5pt),
  [OpenMP], [crash by chance if `lastprivate` has allocatable components and there are more threads than sections],
  [OpenMP], [allocators of `uses_allocators` had no value],
  [OpenMP], [an assignment lost the alignment of the directive `allocate`],
  [`real(10)` on ARM64], [wrong numbers from `nearest`, `spacing` and the IEEE functions, a NaN was not seen],
  [`real(16)`], [last digits of `erf`, `erfc` and `log_gamma`, large errors of `log_gamma` beside its zeros],
  [Functions with `character(*)`], [undefined length if an interface block states a constant one],
  [C], [no callback to an internal procedure of a recursive host],
  [Coarrays], [`change team` with an association such as `c[*] => a`],
  [GNU extensions], [`signal`, `alarm` and bounds of an associate name],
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

= Speed

Unchanged since the last report: ffc needs #f(mean(epyc)) times the time of gfortran on Linux and is faster on #faster(epyc) of 32 programs. On an M3 Ultra it needs #f(mean(mac)) times the cycles and is faster on #faster(mac).

#let bar(r) = { let w = calc.min(r.at(1), 2.3) * 2.1cm
  (text(8.5pt, r.at(0)), box(width: 2.3 * 2.1cm, height: 7pt, { place(rect(width: w, height: 7pt, fill: if r.at(1) < 1 { rgb("#0072B2") } else { rgb("#E69F00") }, stroke: none)); place(dx: 2.1cm, line(length: 9.6pt, angle: 90deg, stroke: 1pt)) }), text(8.5pt, f(r.at(1)))) }
#let bars(rows) = grid(columns: (auto, auto, auto), column-gutter: 5pt, row-gutter: 2.6pt, align: (right, left, right), ..rows.map(bar).flatten())
#figure(grid(columns: 2, column-gutter: 8pt, row-gutter: 8pt, [*EPYC 7452, time*], [*M3 Ultra, cycles*], bars(epyc), bars(mac)),
  caption: [ffc divided by gfortran 16.2, `-O3`, one core. Black line: equal. Blue: ffc is faster. EPYC with x86-64-v3, M3 Ultra with `-mcpu=native` for gfortran.])
