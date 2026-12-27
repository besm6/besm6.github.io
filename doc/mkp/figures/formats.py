# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import CODE, DISP, MODE, NONE, REG, rows
from svg import Figure

N = "–"


def main():
    op = (31, 25, "code", CODE)
    f = Figure(940, 890)
    rows(f, 20, 40, 900, [
        ("Scalar, 16 bits", [(15, 15, "0", CODE), (14, 9, "op", CODE), (8, 7, "S", REG), (6, 0, "S, R or constant", REG)]),
        ("Control register moves (102)", [op, (24, 24, N, NONE), (23, 20, "A", REG), (19, 15, N, NONE), (14, 10, "sub", CODE), (9, 1, N, NONE), (0, 0, "s", CODE)]),
        ("Group transfers (104), first halfword", [op, (24, 24, "B", MODE), (23, 15, "count − 1", MODE), (14, 10, "sub", CODE), (9, 8, "T", MODE), (7, 7, "L", MODE), (6, 0, "first R, A or D", REG)]),
        ("Index arithmetic (110)", [op, (24, 24, "O", MODE), (23, 20, "I op", REG), (19, 19, "0", CODE), (18, 15, "I res", REG), (14, 12, "P", MODE), (11, 10, "AO", MODE), (9, 8, "T", MODE), (7, 7, N, NONE), (6, 0, "R, I or constant", REG)]),
        ("Descriptor moves (111)", [op, (24, 20, N, NONE), (19, 15, "D", REG), (14, 10, "sub", CODE), (9, 8, "T", MODE), (7, 7, N, NONE), (6, 0, "R or D", REG)]),
        ("R window (112)", [op, (24, 22, N, NONE), (21, 15, "base", DISP), (14, 10, "sub", CODE), (9, 7, N, NONE), (6, 0, "limit", DISP)]),
        ("Jumps, loops, calls (115, 117, 120–123, 125–127)", [op, (24, 24, "z", CODE), (23, 20, "I", REG), (19, 0, "halfword offset", DISP)]),
        ("Jump by a bit of S (124)", [op, (24, 23, "S", REG), (22, 20, "cond", CODE), (19, 0, "halfword offset", DISP)]),
        ("Begin of a vector operation (105)", [op, (24, 24, "B", MODE), (23, 20, "I", REG), (19, 15, N, NONE), (14, 10, "sub", CODE), (9, 8, "VO", MODE), (7, 0, N, NONE)]),
        ("Vector in memory (134, 136)", [op, (24, 24, "B", MODE), (23, 20, "A", REG), (19, 15, "D", REG), (14, 10, "op", CODE), (9, 8, "T", MODE), (7, 7, "H", MODE), (6, 0, "R", REG)]),
        ("Other vector operations (130–133)", [op, (24, 15, N, NONE), (14, 10, "op", CODE), (9, 8, "T", MODE), (7, 0, "R (133), V (132)", REG)]),
    ], step=80)
    f.write()


main()
