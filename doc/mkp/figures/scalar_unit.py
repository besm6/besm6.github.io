# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from svg import BLUE, GRAY, GREEN, ORANGE, PURPLE, YELLOW, Figure


def main():
    f = Figure(940, 560)
    f.box(20, 20, 120, 520, GREEN, "local\nmemory", 13)
    f.box(280, 20, 250, 60, YELLOW, "U  control registers", 12)
    f.box(280, 125, 250, 70, BLUE, "A0–A17, 37 bits\nindex part: I0–I17", 12)
    f.box(280, 245, 250, 90, BLUE, "R0–R177, 64 bits\ngeneral registers", 12)
    f.box(280, 385, 250, 60, BLUE, "D0–D37, 64 bits\ndescriptors", 12)
    f.box(280, 490, 250, 50, GRAY, "instruction processor", 12)
    f.box(690, 125, 230, 70, ORANGE, "address unit\n(32-bit integers)", 12)
    f.box(690, 245, 230, 90, PURPLE, "processing unit\n(floating, integer,\nbinary, logic)", 12)
    f.box(690, 385, 230, 60, BLUE, "S0–S3, 64 bits\naccumulators", 12)
    for y in (160, 290, 415):
        f.arrow(140, y, 280, y, both=True)
    f.arrow(140, 515, 280, 515)
    for a, b in ((80, 125), (195, 245), (335, 385)):
        f.arrow(405, a, 405, b, both=True)
    f.arrow(530, 160, 690, 160, both=True)
    f.arrow(530, 260, 690, 185)
    f.arrow(530, 290, 690, 290)
    f.arrow(530, 325, 690, 400, both=True)
    f.arrow(805, 335, 805, 385, both=True)
    f.write()


main()
