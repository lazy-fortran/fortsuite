#import "facts.typ": *
#import "bayes.typ": *
#set page(paper: "a4", margin: 2.5cm, numbering: "1")
#set text(size: 11pt)
#set par(justify: true)
#show heading: set block(above: 1.2em, below: 0.7em)
#let f(x) = str(calc.round(x, digits: 2))
#let rows = read("epyc_7452.txt").split("\n").filter(l => l.len() > 0 and not l.starts-with("#")).map(l => l.split(" ")).map(l => (l.at(0).replace("_", " "), float(l.at(1)) / float(l.at(2)))).sorted(key: r => r.at(1))
#let mean = calc.exp(rows.map(r => calc.ln(r.at(1))).sum() / rows.len())
#align(center, text(16pt, weight: "bold")[Progress of the Fortran compiler ffc])
#align(center)[30 December 2026, 21:00 UTC. Ninth report]

- *Speed:* on the 32 test programs ffc needs #f(mean) times as long as gfortran. It is faster on #rows.filter(r => r.at(1) < 1).len() of them. Measured on 30 December, 8:00 UTC.
- *Correct:* #calc.round(100 * 8108 / 8574, digits: 1) % of the gfortran suite, #calc.round(100 * 8300 / 8450, digits: 1) % of the LFortran suite.
- *Translation:* ffc translates its own 78 000 lines in 2.7 s on 8 threads instead of 12.6 s on one (Linux, 32 processors).
- *ARM64:* the optimiser now also writes machine code for ARM64. 60 000 random operations in an emulator give the right values. The library and Macs follow.
- *Next:* the 392 invalid programs of the gfortran suite that ffc accepts or rejects at another line, the 74 valid ones that fail, and ffc on Macs with ARM processors.

#let bar(r) = { let w = calc.min(r.at(1), 2.3) * 4.6cm
  (text(8.5pt, r.at(0)), box(width: 2.3 * 4.6cm, height: 7pt, { place(rect(width: w, height: 7pt, fill: if r.at(1) < 1 { rgb("#0072B2") } else { rgb("#E69F00") }, stroke: none)); place(dx: 4.6cm, line(length: 9.6pt, angle: 90deg, stroke: 1pt)) }), text(8.5pt, f(r.at(1)))) }
#figure(grid(columns: (auto, auto, auto), column-gutter: 8pt, row-gutter: 2.6pt, align: (right, left, right), ..rows.map(bar).flatten()),
  caption: [Time of ffc divided by that of gfortran 16.2, `-O3`, x86-64-v3, one core of an EPYC 7452. Black line: equal. Blue: ffc is faster.])

#figure(image("generalisation.png", width: 80%), caption: [Mean time relative to gfortran, version by version: programs used for tuning and eight unseen ones. Measured until 4:10 UTC.])

#figure(image("new.png", width: 80%), caption: [Right programs of the rewritten ffc in the two suites.])

#figure(image("forecast.png", width: 80%), caption: [Forecast for unseen programs, 80 % range. ffc passes gfortran within 6 hours of work with a probability of #calc.round(100 * after_6.passed) %, within 12 hours with #calc.round(100 * after_12.passed) %. The model assumes that the gains go on as before.])
