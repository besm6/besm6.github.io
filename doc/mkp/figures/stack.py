# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from svg import BLUE, GRAY, GREEN, GREY, ORANGE, YELLOW, Figure


def main():
    f = Figure(940, 500)
    f.line(170, 25, 170, 490)
    f.line(400, 25, 400, 490)
    f.text(285, 18, "stack segment", 12, weight="bold")
    cells = [(45, 90, "free", GRAY), (135, 80, "save area", GREEN), (215, 60, "save area", GREEN), (275, 100, "save area", GREEN), (375, 85, "special area\n(vector interrupts)", YELLOW)]
    for y, h, s, c in cells:
        f.rect(170, y, 230, h, fill=c[0], stroke=c[1], width=1.3)
        for k, t in enumerate(s.split("\n")):
            f.text(285, y + h / 2 + 5 + 18 * k - 9 * s.count("\n"), t, 12)
    f.box(20, 113, 100, 40, BLUE, "STKX", 12)
    f.arrow(120, 133, 170, 133)
    f.box(20, 440, 100, 40, BLUE, "D36", 12)
    f.arrow(120, 460, 170, 460)
    f.lines(20, 345, ["addresses", "grow upward"], 11, anchor="start")
    f.arrow(60, 325, 60, 250)
    # one area enlarged
    f.line(400, 135, 560, 45, stroke=GREY, dash="4 3")
    f.line(400, 215, 560, 455, stroke=GREY, dash="4 3")
    rows = [("save mask", "", ORANGE), ("D35", "10", BLUE), ("D34", "11", BLUE), ("D33 … D0", "12 … 39", BLUE), ("A17 … A0", "40 … 55", BLUE),
            ("RBASE, RLIM, VMODE, IBLK 3–0, SIT", "61", YELLOW), ("SMASK", "62", YELLOW), ("IA, LEV, XMODE, flags", "63", YELLOW)]
    f.text(930, 36, "mask bit", 10, anchor="end", fill=GREY)
    for k, (s, b, c) in enumerate(rows):
        y = 45 + k * 51.25
        f.rect(560, y, 290, 51.25, fill=c[0], stroke=c[1], width=1.2)
        f.text(705, y + 31, s, 11)
        f.text(930, y + 31, b, 11, anchor="end")
    f.text(705, 482, "only registers whose mask bit is 1 are present", 10.5)
    f.write()


main()
