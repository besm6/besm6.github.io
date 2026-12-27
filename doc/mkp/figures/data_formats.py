# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import CODE, DISP, MODE, NONE, rows
from svg import Figure


def main():
    f = Figure(940, 550)
    rows(f, 20, 40, 900, [
        ("Floating point number", [(63, 53, "X  exponent + 1024", MODE), (52, 52, "S", CODE), (51, 0, "K  coefficient, bit 51 = 1", DISP)]),
        ("UNDEFINED", [(63, 53, "0", MODE), (52, 52, "1", CODE), (51, 0, "0", DISP)]),
        ("Integer, word format", [(63, 32, "0", NONE), (31, 0, "two's complement integer", DISP)]),
        ("Short integer (shift count)", [(63, 7, "not used", NONE), (6, 0, "signed integer", DISP)]),
        ("Binary number, bit set", [(63, 0, "64 bits", DISP)]),
        ("Logical value", [(63, 1, "0", NONE), (0, 0, "0/1", MODE)]),
        ("Semaphore", [(63, 63, "closed", MODE), (62, 62, "interrupt", MODE), (61, 0, "receipt", DISP)]),
    ], step=78)
    f.write()


main()
