# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from svg import BLUE, GRAY, GREEN, GREY, YELLOW, Figure


def bar(f, y, base, lim, colour, name):
    w = 6.6
    x = lambda n: 20 + n * w
    f.rect(x(0), y, 128 * w, 34, fill=GRAY[0], stroke=GRAY[1])
    f.rect(x(0), y, 4 * w, 34, fill=YELLOW[0], stroke=YELLOW[1])
    f.rect(x(base + 4), y, (lim - 3) * w, 34, fill=colour[0], stroke=colour[1], width=1.4)
    f.text(x(base + 4) + (lim - 3) * w / 2, y + 23, name, 11)
    return x


def main():
    f = Figure(940, 330)
    f.text(20, 22, "physical R registers 0–177; R0–R3 are never shifted", 12, anchor="start")
    x = bar(f, 60, 32, 35, BLUE, "caller: virtual 4–RLIM")
    f.arrow(x(0), 112, x(32), 112, both=True)
    f.text(x(16), 130, "RBASE", 11)
    f.arrow(x(32), 112, x(68), 112, both=True)
    f.text(x(50), 130, "RLIM", 11)
    f.text(20, 318, "RWS base, lim:  RBASE := RBASE + RLIM − base,  RLIM := lim", 12, anchor="start")
    b = 32 + 35 - 13
    bar(f, 214, b, 45, GREEN, "callee: virtual 4–lim")
    f.line(x(b + 4), 94, x(b + 4), 214, stroke=GREY, dash="4 3")
    f.line(x(32 + 36), 94, x(32 + 36), 268, stroke=GREY, dash="4 3")
    f.arrow(x(b + 4), 262, x(68), 262, both=True)
    f.text((x(b + 4) + x(68)) / 2, 286, "overlap: base − 3 registers", 11)
    f.write()


main()
