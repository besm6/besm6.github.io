# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import DISP, MODE, NONE, REG, rows
from svg import Figure


def main():
    f = Figure(940, 265)
    rows(f, 20, 40, 900, [
        ("Physical descriptor (types 10–13)", [(63, 60, "type", MODE), (59, 37, "length", DISP), (36, 35, "WL", MODE), (34, 33, "RL", MODE), (32, 27, "node", REG), (26, 0, "physical address", DISP)]),
        ("Virtual descriptor (types 14–17)", [(63, 60, "type", MODE), (59, 37, "length", DISP), (36, 23, "partition", REG), (22, 0, "address in the partition", DISP)]),
        ("Partition descriptor (row of the partition table)", [(63, 62, "–", NONE), (61, 60, "type", MODE), (59, 37, "length", DISP), (36, 35, "WL", MODE), (34, 33, "RL", MODE), (32, 27, "node", REG), (26, 0, "physical address", DISP)]),
    ], step=85)
    f.write()


main()
