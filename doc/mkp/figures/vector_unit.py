# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from svg import BLUE, GREEN, ORANGE, PURPLE, YELLOW, Figure


def main():
    f = Figure(940, 430)
    f.box(230, 15, 480, 42, PURPLE, "processing unit", 13)
    f.box(230, 170, 480, 42, ORANGE, "switch", 13)
    f.box(230, 375, 680, 42, GREEN, "local memory", 13)
    for k in range(6):
        x = 270 + 80 * k
        f.arrow(x, 57, x, 170, both=True)
        f.box(x - 14, 270, 28, 46, BLUE)
        f.arrow(x, 375, x, 316)
        f.arrow(x, 270, x, 212)
    f.lines(730, 110, ["6 lines: two operands up,", "one result down"], 11, anchor="start")
    f.lines(20, 288, ["6 read buffers", "(16 words each)"], 11, anchor="start")
    f.box(820, 170, 90, 42, BLUE, "4 inter-\nmediate", 10)
    f.arrow(710, 191, 820, 191, both=True)
    for x in (750, 800):
        f.box(x - 14, 270, 28, 46, YELLOW)
        f.arrow(x, 316, x, 375)
    f.path("M690,212 L690,240 L750,240 L750,262", width=1.2)
    f.path("M690,240 L800,240 L800,262", width=1.2)
    f.arrow(750, 255, 750, 270)
    f.arrow(800, 255, 800, 270)
    f.text(824, 298, "2 write", 11, anchor="start")
    f.box(20, 170, 130, 42, BLUE, "2 packed\noperands", 10)
    f.arrow(150, 191, 230, 191)
    f.arrow(85, 110, 85, 170)
    f.lines(20, 85, ["R registers of", "the scalar units"], 11, anchor="start")
    f.write()


main()
