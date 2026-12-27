# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import DISP, MODE, NONE, REG, strip
from svg import GRAY, GREEN, Figure


def main():
    f = Figure(940, 330)
    y, h, n, w = 210, 44, 18, 50
    x0 = 20
    off, step = 3, 4
    for k in range(n):
        el = (k - off) / step
        hit = k >= off and (k - off) % step == 0 and el < 4
        c = GREEN if hit else GRAY
        f.rect(x0 + k * w, y, w, h, fill=c[0], stroke=c[1], width=1.2)
        if hit:
            f.text(x0 + k * w + w / 2, y + 28, f"v[{int(el)}]", 11)
    f.text(x0, y + 72, "segment start (D)", 11, anchor="start")
    f.arrow(x0, y + 60, x0, y + h)
    f.text(x0 + n * w, y + 72, "segment end: start + length", 11, anchor="end")
    f.arrow(x0, y - 18, x0 + off * w, y - 18, both=True)
    f.text(x0 + off * w / 2, y - 28, "I(A) + offset", 11)
    for k in range(3):
        a = x0 + (off + k * step) * w + w / 2
        f.curve(a, y, a + 50, y - 60, a + step * w - 50, y - 60, a + step * w, y - 2)
        f.text(a + step * w / 2, y - 53, "step", 11)
    strip(f, 20, 40, 420, [(24, 24, "B", MODE), (23, 20, "A", REG), (19, 15, "D", REG), (14, 8, "…", NONE), (7, 7, "H", MODE), (6, 0, "R", REG)], title="vector halfword")
    strip(f, 500, 40, 420, [(55, 32, "step", DISP), (22, 0, "offset", DISP)], title="the R register (R > 3, H = 0)")
    f.arrow(440, 55, 500, 55)
    f.write()


main()
