# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import CODE, DISP, MODE, NONE, REG, rows
from svg import Figure

N = "–"


def main():
    f = Figure(940, 345)
    rows(f, 20, 40, 900, [
        ("Save mask", [(63, 63, "IA", MODE), (62, 62, "SMASK", MODE), (61, 61, "ctl", MODE), (60, 60, "skip", CODE), (59, 56, N, NONE), (55, 40, "A0…A17", REG), (39, 12, "D0…D33", REG), (11, 11, "D34", REG), (10, 10, "D35", REG), (9, 1, N, NONE), (0, 0, "int", CODE)]),
        ("Word for mask bit 63", [(63, 52, N, NONE), (51, 51, "PART", MODE), (50, 50, "STEP", MODE), (49, 49, "IA0", DISP), (48, 48, "SIT.B", MODE), (47, 47, "SWF", MODE), (46, 44, "XMODE", MODE), (43, 42, "LEV", MODE), (41, 28, N, NONE), (27, 0, "IA from bit 1", DISP)]),
        ("Word for mask bit 62", [(63, 56, N, NONE), (55, 40, "SMASK: A0…A17", REG), (39, 12, "SMASK: D0…D33", REG), (11, 0, N, NONE)]),
        ("Word for mask bit 61", [(63, 61, N, NONE), (60, 57, "IBLK 3–0", MODE), (56, 55, "VMODE", MODE), (54, 52, N, NONE), (51, 42, "RLIM", DISP), (41, 32, "RBASE", DISP), (31, 25, N, NONE), (24, 0, "SIT", DISP)]),
    ], step=86, size=9.5)
    f.write()


main()
