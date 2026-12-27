# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import CODE, DISP, NONE
from svg import Figure, GREY


def main():
    f = Figure(940, 230)
    rows = [
        ("two 32-bit elements", [(2, "32-bit element", CODE), (2, "32-bit element", CODE)]),
        ("four 16-bit elements", [(1, "16-bit", DISP)] * 4),
        ("mixed", [(2, "32-bit element", CODE), (1, "16-bit", DISP), (1, "16-bit", DISP)]),
        ("one 16-bit, padded", [(1, "16-bit", DISP), (1, "NOP", NONE), (2, "32-bit element", CODE)]),
    ]
    x0, w = 250, 670
    for k, s in enumerate(("63", "47", "31", "15")):
        f.text(x0 + k * w / 4 + 4, 24, s, 9, fill=GREY, anchor="start")
    f.text(x0 + w - 4, 24, "0", 9, fill=GREY, anchor="end")
    y = 32
    for title, cells in rows:
        f.text(20, y + 24, title, 12, anchor="start")
        x = x0
        for n, s, c in cells:
            f.rect(x, y, n * w / 4, 36, fill=c[0], stroke=c[1], width=1.2)
            f.text(x + n * w / 8, y + 24, s, 11)
            x += n * w / 4
        y += 48
    f.write()


main()
