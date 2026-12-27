# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import DISP, MODE, REG, strip
from svg import BLUE, GRAY, GREEN, Figure


def main():
    f = Figure(940, 445)
    # memory
    f.line(60, 20, 60, 410)
    f.line(230, 20, 230, 410)
    f.text(145, 16, "local memory", 11)
    f.rect(60, 90, 170, 260, fill=GRAY[0], stroke=GRAY[1])
    f.rect(60, 170, 170, 60, fill=GREEN[0], stroke=GREEN[1])
    f.text(145, 190, "last word", 10)
    f.text(145, 222, "first word", 10)
    f.lines(145, 290, ["segment"], 12)
    f.path("M50,90 L42,90 L42,350 L50,350")
    # instruction
    y = 60
    s = strip(f, 560, y, 360, [(31, 24, "…", GRAY), (23, 15, "count−1", MODE), (14, 0, "…", GRAY)], title="command halfword", numbers=False)
    t = strip(f, 560, 380, 360, [(31, 24, "disp", DISP), (23, 20, "A", REG), (19, 15, "D", REG), (14, 0, "disp", DISP)], numbers=False)
    f.text(920, 432, "address halfword", 12, anchor="end", weight="bold")
    f.box(330, 170, 150, 44, BLUE, "A.I  (index)", 11)
    f.box(330, 310, 150, 44, BLUE, "D: segment start", 10)
    f.text(330, 160, "A registers", 11, anchor="start")
    f.text(330, 300, "D registers", 11, anchor="start")
    f.box(640, 170, 120, 34, GREEN, "disp, 23 bits", 10)
    # sum
    f.path("M544,192 a14,14 0 1,0 28,0 a14,14 0 1,0 -28,0")
    f.text(558, 198, "+", 13)
    f.arrow(640, 189, 573, 190)
    f.arrow(480, 192, 544, 192)
    m = lambda k: (t[k][0] + t[k][1]) / 2
    f.arrow(m(0), 380, 665, 204)
    f.arrow(m(3), 380, 735, 204)
    f.curve(m(1), 380, m(1), 260, 500, 270, 480, 205)
    f.curve(m(2), 410, m(2), 428, 500, 440, 440, 354)
    f.curve(330, 332, 290, 332, 290, 350, 230, 350)
    f.curve(555, 206, 520, 262, 300, 262, 230, 230)
    c = (s[1][0] + s[1][1]) / 2
    f.curve(c, 90, c, 130, 330, 100, 230, 172)
    f.write()


main()
