#!/usr/bin/env python3
"""Rewrite the y-axis label of the CLZ 2024 decay-vs-model figures as a fraction.

Run:     python3 slides/code/relabel_decay_fig.py   (from any directory)
Inputs:  slides/exhibits/Fig_DecayVsModel_NamesMeans.pdf
         slides/exhibits/Fig_DecayVsModel_NamesMeans_0.pdf
         (R/ggplot2 output from Chen/Lopez-Lira/Zimmermann 2024; the
         underlying data are not in this repo, so we edit the PDFs in place)
Outputs: slides/exhibits/Fig_DecayVsModel_NamesMeans_relabel.pdf
         slides/exhibits/Fig_DecayVsModel_NamesMeans_0_relabel.pdf

The original label "[Post-Sample] / [In-Sample]" is whited out and replaced
with a stacked fraction NUMER over DENOM, rotated 90 degrees and centered on
the plot panel, in the same Helvetica face ggplot used. The page is widened
by SHIFT points on the left to make room for the two lines.
"""

from pathlib import Path

import pymupdf

NUMER = "Post-Sample Return"
DENOM = "In-Sample Return"
FONTSIZE = 24
LINEGAP = 6      # space between text and the fraction rule
SHIFT = 30       # widen page on the left by this much to make room
OLD_LABEL_KEY = "Sample"  # substring identifying the old y-label span
GRAY = (0.1, 0.1, 0.1)

exhibits = Path(__file__).resolve().parents[1] / "exhibits"
stems = ["Fig_DecayVsModel_NamesMeans", "Fig_DecayVsModel_NamesMeans_0"]

for stem in stems:
    src = exhibits / f"{stem}.pdf"
    dst = exhibits / f"{stem}_relabel.pdf"
    orig = pymupdf.open(src)
    page0 = orig[0]

    # Locate the old rotated label (dir == (0, -1) means bottom-to-top text).
    spans = [
        s
        for b in page0.get_text("dict")["blocks"]
        for l in b["lines"]
        if l["dir"] == (0.0, -1.0)
        for s in l["spans"]
        if OLD_LABEL_KEY in s["text"]
    ]
    assert len(spans) == 1, f"{src.name}: expected one y-label span, got {spans}"
    old = pymupdf.Rect(spans[0]["bbox"])

    # Plot panel = the largest filled rectangle that is not the full page.
    panel = max(
        (d["rect"] for d in page0.get_drawings() if d["items"][0][0] == "re"
         and d["rect"].height < page0.rect.height),
        key=lambda r: r.get_area(),
    )
    page0.draw_rect(old, color=None, fill=(1, 1, 1))  # white out old label

    # New page, wider by SHIFT, with the original contents placed shifted right.
    doc = pymupdf.open()
    page = doc.new_page(width=page0.rect.width + SHIFT, height=page0.rect.height)
    target = page0.rect + (SHIFT, 0, SHIFT, 0)
    page.show_pdf_page(target, orig, 0, clip=page0.rect)

    # Fraction geometry: numerator column on the left, denominator on the right
    # (text runs bottom-to-top, so "left" is on top after rotation).
    cy = (panel.y0 + panel.y1) / 2
    x_rule = old.x0 + SHIFT / 2 + FONTSIZE / 2 + LINEGAP
    x_num = x_rule - LINEGAP - 0.2 * FONTSIZE      # baseline of numerator
    x_den = x_rule + LINEGAP + 0.8 * FONTSIZE      # baseline of denominator
    w_num = pymupdf.get_text_length(NUMER, "helv", FONTSIZE)
    w_den = pymupdf.get_text_length(DENOM, "helv", FONTSIZE)
    half = max(w_num, w_den) / 2 + 2
    page.insert_text((x_num, cy + w_num / 2), NUMER, fontname="helv",
                     fontsize=FONTSIZE, rotate=90, color=GRAY)
    page.insert_text((x_den, cy + w_den / 2), DENOM, fontname="helv",
                     fontsize=FONTSIZE, rotate=90, color=GRAY)
    page.draw_line((x_rule, cy - half), (x_rule, cy + half), color=GRAY,
                   width=1.2)

    doc.save(dst, garbage=3, deflate=True)
    print(f"wrote {dst.relative_to(exhibits.parent)}")
