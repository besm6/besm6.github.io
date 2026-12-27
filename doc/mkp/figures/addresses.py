# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

from bits import CODE, DISP, NONE, REG, strip
from svg import Figure


def main():
    f = Figure(940, 330)
    strip(f, 20, 40, 900, [(36, 32, "A.D", REG), (31, 0, "A.I = I register: 32-bit integer index", DISP)],
          title="A register (address reference)")
    strip(f, 20, 120, 900, [(31, 24, "disp 22–15", DISP), (23, 20, "A", REG), (19, 15, "D", REG), (14, 0, "disp 14–0", DISP)],
          title="Address halfword (group transfers)")
    strip(f, 20, 200, 900, [(63, 56, "–", NONE), (55, 32, "step, signed", DISP), (31, 23, "–", NONE), (22, 0, "offset", DISP)],
          title="R register that describes a vector")
    strip(f, 20, 280, 900, [(31, 25, "code", CODE), (24, 24, "–", NONE), (23, 20, "I", REG), (19, 0, "halfword offset in the code segment", DISP)],
          title="Jump halfword")
    f.write()


main()
