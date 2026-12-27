# Copyright (c) 2026 Serge Vakulenko
# SPDX-License-Identifier: MIT

"""Bit field diagrams for the figures in doc/.

strip() draws one word as a row of fields with bit numbers above it. Field
widths follow the number of bits, but never get narrower than the label.
"""

from svg import BLUE, GRAY, GREEN, GREY, SCALE, YELLOW

CODE = GRAY       # fixed bits: operation code
REG = BLUE        # register number
DISP = GREEN      # displacement, address, constant
MODE = YELLOW     # modifier
NONE = ("#ffffff", "#bbbbbb")   # not used


def widths(fields, total, size):
    """Pixel width for each field; the sum is total."""
    need = [max(len(label) * size * SCALE * 0.66 + 14, len(f"{hi}{lo}") * 7.4 + 14 if hi != lo else 26)
            for hi, lo, label, _ in fields]
    bits = [hi - lo + 1 for hi, lo, _, _ in fields]
    spare = total - sum(need)
    if spare < 0:
        raise ValueError(f"fields need {sum(need):.0f} px, have {total}")
    # Give spare room to the fields that are narrow for their number of bits.
    w = need[:]
    for _ in range(int(spare)):
        i = max(range(len(w)), key=lambda k: bits[k] / w[k])
        w[i] += 1
    w[-1] += total - sum(w)
    return w


def strip(f, x, y, w, fields, h=30, size=11, title=None, numbers=True):
    """Draw fields [(hi, lo, label, colour), ...] from the left. Returns
    the x range of each field."""
    if title:
        f.text(x, y - (24 if numbers else 7), title, 12, anchor="start", weight="bold")
    spans = []
    ws = widths(fields, w, size)
    for (hi, lo, label, colour), k in zip(fields, ws):
        f.rect(x, y, k, h, fill=colour[0], stroke=colour[1], width=1.2)
        f.text(x + k / 2, y + h / 2 + size * 0.45, label, size)
        if numbers:
            if hi == lo:
                f.text(x + k / 2, y - 5, str(hi), 8.5, fill=GREY)
            else:
                f.text(x + 3, y - 5, str(hi), 8.5, fill=GREY, anchor="start")
                f.text(x + k - 3, y - 5, str(lo), 8.5, fill=GREY, anchor="end")
        spans.append((x, x + k))
        x += k
    return spans


def rows(f, x, y, w, table, step=66, **kw):
    """Several titled strips below each other; returns the next y."""
    for title, fields in table:
        strip(f, x, y, w, fields, title=title, **kw)
        y += step
    return y
