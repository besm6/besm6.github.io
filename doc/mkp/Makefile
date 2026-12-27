# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

PYTHON ?= python3
PANDOC ?= pandoc

# Each figures/NAME.py prints figures/NAME.svg; svg.py and bits.py are shared helpers.
# The SVGs are kept in git so that GitHub shows them; the PDFs are not.
HELPERS = figures/svg.py figures/bits.py
FIGURES = $(patsubst %.py,%.svg,$(filter-out $(HELPERS),$(wildcard figures/*.py)))

DOCS = $(filter-out README.md,$(wildcard *.md))
PDFS = $(patsubst %.md,%.pdf,$(DOCS))
PANDOCFLAGS = -f markdown+gfm_auto_identifiers --pdf-engine=typst --columns=200 \
	--shift-heading-level-by=-1 --toc --toc-depth=2 --include-in-header=style.typ --lua-filter=pipes.lua \
	-V papersize=a4 -V margin.x=2cm -V margin.y=2cm

all: figures pdf

figures: $(FIGURES)

pdf: $(PDFS)

figures/%.svg: figures/%.py $(HELPERS)
	cd figures && $(PYTHON) -B $*.py > $*.svg

%.pdf: %.md style.typ pipes.lua $(FIGURES)
	$(PANDOC) $(PANDOCFLAGS) $< -o $@

clean:
	rm -f $(FIGURES) $(PDFS)

.PHONY: all figures pdf clean
