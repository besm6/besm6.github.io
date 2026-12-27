# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from svg import BLUE, GRAY, GREEN, GREY, ORANGE, PURPLE, YELLOW, Figure


def main():
    f = Figure(940, 520)
    f.rect(10, 10, 920, 430, dash="6 4", rx=4, stroke=GREY)
    f.text(910, 32, "MKP", 13, anchor="end", weight="bold")
    f.box(40, 40, 690, 52, PURPLE, "processing unit: 2 add, 2 multiply, 2 divide, 2 logic pipelines", 12)
    units = [(40, 190, "scalar unit 0", BLUE), (260, 190, "scalar unit 1", BLUE),
             (480, 250, "vector unit", ORANGE), (760, 150, "vector\nsort unit", YELLOW)]
    for x, w, s, c in units:
        f.box(x, 160, w, 62, c, s, 13, weight="bold")
    f.box(40, 290, 870, 48, GREEN, "local memory: 2M or 8M words, 32 banks, 12 ports", 13)
    f.box(330, 380, 290, 44, GRAY, "system channel adapter", 12)
    f.box(230, 464, 490, 44, GRAY, "switching system: other MKPs, mass memory, disks", 11.5)
    for x in (135, 355):
        f.arrow(x, 92, x, 160, both=True)
        f.arrow(x, 222, x, 290, both=True)
    for k in range(6):
        f.arrow(500 + 40 * k, 92, 500 + 40 * k, 160, both=True)
        f.arrow(495 + 25 * k, 290, 495 + 25 * k, 222)
    for x in (670, 700):
        f.arrow(x, 222, x, 290)
    f.arrow(835, 222, 835, 290, both=True)
    f.arrow(475, 338, 475, 380, both=True)
    f.arrow(475, 424, 475, 464, both=True)
    f.write()


main()
