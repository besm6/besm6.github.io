# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from svg import Figure


def node(f, x, y, n):
    f.polygon([(x - 5, y - 5), (x + 5, y - 5), (x + 5, y + 5), (x - 5, y + 5)], fill="#333333")
    f.text(x + 14, y + 6, n, 11, anchor="start", weight="bold")


def main():
    f = Figure(940, 460)
    f.text(20, 24, "r := (a + b) · |c| − d · e", 13, anchor="start", weight="bold")
    N = {"3": (100, 150), "5": (240, 150), "6": (170, 250), "8": (340, 150), "9": (255, 350)}
    for n, s in (("3", ("a", "b")), ("5", ("c",)), ("8", ("d", "e"))):
        x, y = N[n]
        xs = [x] if len(s) == 1 else [x - 32, x + 32]
        for a, t in zip(xs, s):
            f.text(a, 66, t, 12)
            f.arrow(a, 74, x + (a - x) * 0.12, y - 6)
    for a, b in (("3", "6"), ("5", "6"), ("6", "9"), ("8", "9")):
        (x1, y1), (x2, y2) = N[a], N[b]
        f.arrow(x1, y1, x2 + (x1 - x2) * 0.06, y2 - 7)
    for n, (x, y) in N.items():
        node(f, x, y, n)
    f.arrow(255, 350, 255, 410)
    f.text(255, 434, "r", 12)
    rows = [("1", "VBEG", "length − 1 in I"), ("2", "VLD", "a"), ("3", "VBM.FADD", "b,  T=2  → t1"), ("4", "VLD", "c"), ("5", "VUN.FABS", "T=2  → t2"),
            ("6", "VBI.FMUL", "T=0, V=1:  t1 · t2 → t3"), ("7", "VLD", "d"), ("8", "VBM.FMUL", "e,  T=2  → t4"), ("9", "VBI.FSUB", "T=1, V=1:  t3 − t4 → write"), ("10", "VST", "r")]
    for k, (n, m, t) in enumerate(rows):
        y = 60 + 38 * k
        f.text(490, y, n, 11.5, anchor="end")
        f.text(510, y, m, 11.5, anchor="start", mono=True)
        f.text(650, y, t, 11.5, anchor="start")
    f.write()


main()
