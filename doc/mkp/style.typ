// Copyright (c) 2026 Serge Vakulenko
// SPDX-License-Identifier: MIT

// Typst settings for the documents' PDFs (pandoc --include-in-header).
#show table: set par(justify: false)
#show table: set text(size: 9pt)
#set table(align: left + horizon, inset: (x: 5pt, y: 4pt))
// Pandoc puts every table into a figure: let long ones break across pages,
// and align the cells to the left.
#show figure.where(kind: table): set block(breakable: true)
#show table: set align(left)
#show raw.where(block: true): set text(size: 8pt)

// Pandoc's template calls conf() with an empty font list unless the variable
// mainfont is set, which typst 0.13 and later reject; wrap conf to set the
// document's font here instead. Libertinus Serif ships with typst.
#let pandoc-conf = conf
#let conf(..args) = pandoc-conf(font: ("Libertinus Serif",), ..args)
