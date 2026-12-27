# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import DISP, MODE, strip
from svg import GREEN, ORANGE, YELLOW, Figure


def main():
    f = Figure(940, 380)
    strip(f, 20, 45, 380, [(24, 24, "B", MODE), (23, 20, "N = 3", MODE), (19, 0, "ADDR", DISP)], title="SIT register", size=11)
    f.box(20, 150, 230, 44, ORANGE, "RAISE 1, level", 12)
    f.text(20, 232, "found here if SIT.B = 0, N > 1, LEV ≤ level;", 11, anchor="start")
    f.text(20, 254, "otherwise save areas are popped until", 11, anchor="start")
    f.text(20, 276, "a context that satisfies this comes back", 11, anchor="start")
    f.text(760, 20, "code segment", 12, weight="bold")
    f.line(600, 30, 600, 370)
    f.line(920, 30, 920, 370)
    rows = [(50, 34, "JMP handler 0", YELLOW), (84, 34, "JMP handler 1", YELLOW), (118, 34, "JMP handler 2", YELLOW),
            (190, 40, "handler 0", GREEN), (250, 40, "handler 1", GREEN), (310, 40, "handler 2", GREEN)]
    for y, h, s, c in rows:
        f.rect(600, y, 320, h, fill=c[0], stroke=c[1], width=1.2)
        f.text(760, y + h / 2 + 5, s, 11.5)
    f.curve(400, 60, 480, 60, 520, 52, 600, 52)
    f.curve(250, 165, 420, 160, 480, 101, 600, 101)
    f.curve(600, 108, 545, 130, 545, 260, 600, 270)
    f.write()


main()
