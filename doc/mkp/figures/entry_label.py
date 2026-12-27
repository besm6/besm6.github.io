# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import CODE, DISP, MODE, NONE, rows
from svg import Figure


def main():
    f = Figure(940, 265)
    rows(f, 20, 40, 900, [
        ("Word 0", [(63, 0, "physical descriptor of the code segment  →  D35", DISP)]),
        ("Word 1", [(63, 0, "physical descriptor of the link area  →  D34", DISP)]),
        ("Word 2", [(63, 52, "–", NONE), (51, 47, "0", CODE), (46, 44, "XMODE", MODE), (43, 42, "LEV", MODE), (41, 40, "entry level", MODE), (39, 28, "–", NONE), (27, 0, "instruction address, in halfwords", DISP)]),
    ], step=85)
    f.write()


main()
