# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from svg import GRAY, GREEN, ORANGE, RED, YELLOW, Figure


def ring(f, x, y, r, c):
    f.path(f"M{x - r},{y} a{r},{r} 0 1,0 {2 * r},0 a{r},{r} 0 1,0 {-2 * r},0", stroke=c[1], width=1.4, fill=c[0])


def main():
    f = Figure(940, 340)
    x, y = 210, 170
    for r, c, s in ((155, GRAY, "3"), (116, GREEN, "2"), (78, YELLOW, "1"), (40, ORANGE, "0")):
        ring(f, x, y, r, c)
        f.text(x, y - r + 24, s, 12, weight="bold")
    f.arrow(x + 12, y + 10, x + 88, y + 60)
    f.arrow(x - 95, y + 10, x - 138, y + 30)
    f.arrow(x + 135, y - 30, x + 60, y - 12, stroke=RED, dash="5 4")
    f.lines(430, 70, ["LEV — level of the running program (0 = most privileged)",
                      "WL — write level of the segment",
                      "RL — read level of the segment",
                      "", "read allowed if LEV ≤ RL",
                      "write allowed if LEV ≤ WL",
                      "intermodule jump allowed if LEV ≤ entry level",
                      "", "outward access is allowed, inward is stopped (PROT)"], 11.5, anchor="start", spacing=1.6)
    f.write()


main()
