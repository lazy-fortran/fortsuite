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
#align(center)[31 December 2026, 5:30 UTC. Tenth report]

- *Correct:* on Linux 64 of the 19 506 test programs are open, on a Mac 73. Only 3 of the 51 open programs of the gfortran suite on Linux are valid Fortran. ffc accepts the others although they are invalid, or reports another line.
- *Macs:* ffc now runs all suites on macOS with ARM processors and needs #f(mean(mac)) times as many cycles as gfortran on an M3 Ultra. It is faster on #faster(mac) of 32 programs.
- *Linux:* #f(mean(epyc)) times the time of gfortran, faster on #faster(epyc) of 32 programs (measured on 30 December, 8:00 UTC).
- *Output:* printing a million lines takes 0.9 s instead of 9.4 s on a Mac and 0.8 s instead of 8.6 s on Linux. gfortran needs 0.8 s on the Mac.
- *In work, not merged:* faster complex division and roots, bit counts and Bessel functions, then `real(16)`, where a product still takes ten times as long as with gfortran.
- *Next:* the slowest programs on the Mac (wave layers, collision rates, lattice flow), code for each Mac generation, then RISC-V.

#figure(table(columns: 6, align: (left, right, right, right, right, right), stroke: none, inset: (x: 8pt, y: 4pt),
  table.hline(),
  table.header([], [], table.cell(colspan: 2, align: center)[Linux x86-64], table.cell(colspan: 2, align: center)[macOS ARM64],
  [Suite], [Programs], [Right], [Open], [Right], [Open]),
  table.hline(stroke: 0.5pt),
  [gfortran], [8 574], [8 397], [51], [8 392], [52],
  [LFortran], [8 450], [8 315], [10], [8 309], [15],
  [OpenMP of gfortran], [578], [570], [3], [568], [5],
  [FortFront], [1 904], [1 902], [0], [1 901], [1],
  table.hline(stroke: 0.5pt),
  [All], [19 506], [19 184], [64], [19 170], [73],
  table.hline()),
  caption: [Programs with the same result as with gfortran, ffc of 31 December. The rest, 258 on Linux and 263 on the Mac, are exceptions with a stated reason, such as programs that break a rule of Fortran or depend on chance.])

#figure(image("new.png", width: 80%), caption: [Right programs of ffc in the two large suites, Linux.])

#let bar(r) = { let w = calc.min(r.at(1), 2.3) * 2.1cm
  (text(8.5pt, r.at(0)), box(width: 2.3 * 2.1cm, height: 7pt, { place(rect(width: w, height: 7pt, fill: if r.at(1) < 1 { rgb("#0072B2") } else { rgb("#E69F00") }, stroke: none)); place(dx: 2.1cm, line(length: 9.6pt, angle: 90deg, stroke: 1pt)) }), text(8.5pt, f(r.at(1)))) }
#let bars(rows) = grid(columns: (auto, auto, auto), column-gutter: 5pt, row-gutter: 2.6pt, align: (right, left, right), ..rows.map(bar).flatten())
#figure(grid(columns: 2, column-gutter: 8pt, row-gutter: 8pt, [*EPYC 7452, time*], [*M3 Ultra, cycles*], bars(epyc), bars(mac)),
  caption: [ffc divided by gfortran 16.2, `-O3`, one core. Black line: equal. Blue: ffc is faster. EPYC with x86-64-v3, M3 Ultra with `-mcpu=native` for gfortran.])
