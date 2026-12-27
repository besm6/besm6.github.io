# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import DISP, MODE, REG, strip
from svg import BLUE, GRAY, GREEN, Figure


def main():
    f = Figure(940, 400)
    v = strip(f, 20, 45, 560, [(63, 60, "11tt", MODE), (59, 37, "length", DISP), (36, 23, "partition", REG), (22, 0, "address a", DISP)], title="virtual descriptor (in D or memory)")
    f.line(680, 20, 680, 260)
    f.line(920, 20, 920, 260)
    f.text(800, 16, "partition table", 12, weight="bold")
    f.rect(680, 60, 240, 170, fill=GRAY[0], stroke=GRAY[1])
    f.rect(680, 120, 240, 36, fill=GREEN[0], stroke=GREEN[1])
    f.text(800, 144, "row = partition", 11)
    f.box(700, 280, 200, 40, BLUE, "D37: table descriptor", 10.5)
    f.path("M700,300 L660,300 L660,230 L672,230")
    f.arrow(664, 230, 680, 230)
    p = strip(f, 20, 205, 560, [(61, 60, "tt", MODE), (59, 37, "limit", DISP), (36, 27, "WL RL node", REG), (26, 0, "address b", DISP)], title="partition descriptor")
    q = strip(f, 20, 345, 560, [(63, 60, "10tt", MODE), (59, 37, "length", DISP), (36, 27, "WL RL node", REG), (26, 0, "a + b", DISP)], title="physical descriptor (result, in D)")
    mid = lambda s, k: (s[k][0] + s[k][1]) / 2
    f.curve(mid(v, 2), 75, mid(v, 2), 125, 600, 138, 680, 138)
    f.curve(680, 152, 640, 152, 640, 220, 580, 220)
    f.lines(20, 110, ["checks: the types tt agree and are not 0;", "a + length ≤ limit"], 11, anchor="start")
    f.arrow(mid(p, 2), 235, mid(q, 2), 345)
    f.arrow(mid(p, 3), 235, mid(q, 3), 345)
    f.write()


main()
