# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import DISP, MODE, NONE, REG, strip
from svg import Figure

N = "–"


def main():
    f = Figure(940, 510)
    table = [
        ("IVEC, STKX", [(27, 23, "0", NONE), (22, 0, "address", DISP)]),
        ("TIMER", [(27, 0, "timer bits 33–6", DISP)]),
        ("CLOCK, INTR, IBLK", [(27, 0, "register bits 27–0", DISP)]),
        ("XINT, XBLK", [(27, 14, "0", NONE), (13, 0, "register bits 13–0", DISP)]),
        ("IDENT", [(27, 22, "MNUM", REG), (21, 21, "PNUM", REG), (20, 1, "0", NONE), (0, 0, "DIAG", MODE)]),
        ("RWIN", [(27, 27, "write", MODE), (26, 20, "CMPR number", REG), (19, 10, "RLIM", DISP), (9, 0, "RBASE", DISP)]),
        ("CMPM", [(27, 25, "0", NONE), (24, 24, "read", MODE), (23, 23, "write", MODE), (22, 0, "physical word address", DISP)]),
        ("CMPI", [(27, 25, "0", NONE), (24, 24, "bit 0", DISP), (23, 0, "instruction address bits 24–1", DISP)]),
    ]
    y = 30
    for name, fields in table:
        f.text(20, y + 20, name, 12, anchor="start", weight="bold")
        strip(f, 230, y, 690, fields)
        y += 62 if name != "CMPI" else 0
    f.write()


main()
