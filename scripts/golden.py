#!/usr/bin/env python3
"""Golden tests: compare the Lean rendering of each case with Vizagrams.jl.

    (cd docs && lake exe golden .lake/golden) && python3 scripts/golden.py docs/.lake/golden

For each case of `docs/Golden/Cases.lean`:

1. The bounding box written by `lake exe golden` must match Julia's (`ref/bboxes.tsv`).
2. Both SVGs are drawn in Julia's viewBox at the same pixel size, on white, with
   `rsvg-convert`, and compared with `magick compare` (fuzz 10%). The scale is
   400 px per max(bbox width, height), the nominal width that the Lean backend uses to
   convert pixel stroke widths, so Julia's `non-scaling-stroke` widths match ours. The case
   fails if more than THRESHOLD of the pixels differ.

Every image must contain something besides the background (blank against blank would
pass), and a negative control (each Lean image shifted by SHIFT of the bounding box) must
fail, so that the threshold is known to catch small misplacements.

Needs `rsvg-convert` (librsvg) and ImageMagick (`magick` of version 7, or `compare` and
`convert` of version 6) on the PATH.
"""

import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

REF = Path(__file__).resolve().parent.parent / "docs" / "Golden" / "ref"
THRESHOLD = 0.01  # fraction of differing pixels
SHIFT = 0.02  # negative control: shift by this fraction of the bounding box
NOMINAL_PX = 400  # `VizBackend.nominal_width_px`
BBOX_TOL = 1e-5
# Cases with text: Lean measures text with Adobe's AFM metrics of Helvetica, Julia with the
# glyphs of a Helvetica font file, which differ by up to about 0.01 em. Their bounding boxes
# are compared with a tolerance relative to the size of the box.
TEXT_CASES = ("text_", "textmark_", "xaxis_", "yaxis_", "axes_", "legend_", "plot_", "gallery_", "tutorial",
              "notebook_")
TEXT_BBOX_REL_TOL = 1e-3
# Cases whose widest text is bold (a legend title): Julia measures bold text with the regular
# font, Lean with the bold one (DEVIATIONS.md, "Text is measured with Adobe's font metrics").
# The right edge of Lean's box may be larger than Julia's; the other edges must match.
BOLD_RIGHT_EDGE_CASES = ("legend_colorbar", "legend_categorical_size", "plot_diagram_mark",
                         "plot_color_quantitative", "plot_color_ordinal", "gallery_groupedbar",
                         "gallery_groupedbar_h", "gallery_minard_march", "gallery_minard",
                         "gallery_moritz_scatter", "gallery_moritz_flowers",
                         "gallery_moritz_plants", "tutorial3_spec", "tutorial3_disasters",
                         "tutorial4_stacked_widths",
                         "tutorial5_face_legend", "tutorial5_frames_axes", "tutorial5_titled",
                         "tutorial7_pies", "tutorial7_nested")
# Cases with rotated text: Julia's envelope of a text looks at two of its corners only, so the
# box of a text rotated by an angle that is not a multiple of 90° is too small
# (DEVIATIONS.md, "Text envelopes use the four corners"). Lean's box must contain Julia's.
CONTAINING_BBOX_CASES = ("gallery_nightingale_roses", "gallery_nightingale")
# Cases with their own pixel threshold. `legend_categorical` is mostly small text, drawn at
# about 7.5 px per unit: its labels are placed by their ink boxes, which Lean measures with
# Adobe's metrics and Julia with a font file, about 0.04 units apart. This moves the labels by
# a fraction of a pixel: 0.36% of the pixels differ on macOS, 1.4% on Linux (Nimbus Sans).
# A copy shifted by 2% still differs in about 24%. `plot_color_quantitative` has the same small
# text (the tick labels of its color bar): 0.23% on macOS, 1.13% on Linux; its shifted copy
# differs in about 12%.
# `plot_pizza_slices` draws `Slice`s without a stroke: Julia gives them a black one by
# default and Lean does not (DEVIATIONS.md, "Default style of Slice and CBezierPolygon"), so
# the thin outlines differ: 0.85% on macOS, 1.8% on Linux. Its shifted copy differs in about
# 4% (macOS) and 11% (Linux).
# `plot_replot` draws two plots, the axes and grids of the first with the line and points of
# both: the text and the thin lines are drawn a little differently on Linux, as in every plot
# (0.84% for `plot_line`), and here they add up to 1.1% (0.22% on macOS). Its shifted copy
# differs in about 4% (macOS) and 9% (Linux).
# The rose diagrams of `gallery_nightingale_roses` and `gallery_nightingale` are made of
# `Slice`s too, so their outlines differ in the same way: 2.1% and 2.8% on macOS. Their shifted
# copies differ in about 5.4% and 6.1%.
THRESHOLD_OVERRIDES = {"legend_categorical": 0.02, "plot_color_quantitative": 0.02,
                       "plot_pizza_slices": 0.025, "plot_replot": 0.02,
                       "gallery_nightingale_roses": 0.03, "gallery_nightingale": 0.035}
# Thresholds used on Linux only (the CI runner, `scripts/golden-linux.sh`), for gallery plots
# whose thin lines (grid lines of 0.8 px, dotted on the dashed grid of `gallery_floatingbar`),
# small or rotated text and many small circles are drawn differently by the Linux librsvg and
# Nimbus Sans: more pixels differ than on macOS, where the thresholds above stay strict
# (a single threshold for both would let the shifted copy of the roses, 5.4% on macOS, pass).
# Percentages of differing pixels on macOS / Linux, and of the shifted copy on Linux:
# floatingbar 0.64 / 1.90 (18.5); nightingale_polar 0.72 / 1.44 (12.2); nightingale_roses
# 2.12 / 4.06 (16.0); nightingale 2.78 / 4.89 (15.8); hist_manual 0.20 / 1.08 (17.5);
# minard_march 0.31 / 1.49 (21.9); minard 0.27 / 1.32 (21.2); moritz_scatter 0.56 / 2.93
# (23.5); moritz_flowers 0.60 / 2.91 (24.1). The tutorials (plots of the 392 cars, many
# small circles and faces): tutorial3_scatter 0.30 / 2.22 (19.9); tutorial3_spec 0.41 / 3.23
# (23.8); tutorial3_lines 0.23 / 1.08 (17.8); tutorial3_lines_squares 0.27 / 1.16 (20.1);
# tutorial4_scatter 0.24 / 1.08 (16.1); tutorial4_lines 0.22 / 1.06
# (16.7); tutorial4_faces 0.60 / 3.16 (20.3); tutorial4_arrows 0.22 / 1.07 (15.6);
# tutorial5_face_legend 0.62 / 3.27 (21.2); tutorial5_custom_legend 0.56 / 3.00 (21.0);
# tutorial5_titled 0.17 / 1.13 (22.3); tutorial7_facet 0.44 / 2.10 (24.7);
# tutorial7_colored_facet 0.44 / 2.10 (24.1); tutorial7_spec_facet 0.36 / 1.76 (21.9);
# tutorial7_pies 0.41 / 1.67 (19.9).
LINUX_THRESHOLD_OVERRIDES = {"gallery_floatingbar": 0.025, "gallery_nightingale_polar": 0.02,
                             "gallery_nightingale_roses": 0.05, "gallery_nightingale": 0.06,
                             "gallery_hist_manual": 0.015, "gallery_minard_march": 0.02,
                             "gallery_minard": 0.02, "gallery_moritz_scatter": 0.035,
                             "gallery_moritz_flowers": 0.035,
                             "tutorial3_scatter": 0.03, "tutorial3_spec": 0.04,
                             "tutorial3_lines": 0.015, "tutorial3_lines_squares": 0.015,
                             "tutorial4_scatter": 0.015, "tutorial4_lines": 0.015,
                             "tutorial4_faces": 0.045, "tutorial4_arrows": 0.015,
                             "tutorial5_face_legend": 0.045, "tutorial5_custom_legend": 0.04,
                             "tutorial5_titled": 0.015, "tutorial7_facet": 0.03,
                             "tutorial7_colored_facet": 0.03, "tutorial7_spec_facet": 0.025,
                             "tutorial7_pies": 0.025}
if sys.platform.startswith("linux"):
    THRESHOLD_OVERRIDES = {**THRESHOLD_OVERRIDES, **LINUX_THRESHOLD_OVERRIDES}

# ImageMagick 7 has one `magick` command; version 6 (Ubuntu) has `compare` and `convert`.
IM7 = shutil.which("magick") is not None
COMPARE = ["magick", "compare"] if IM7 else ["compare"]
CONVERT = ["magick"] if IM7 else ["convert"]


def read_bboxes(path):
    out = {}
    for line in path.read_text().splitlines():
        if line.strip():
            name, *nums = line.split()
            out[name] = [float(x) for x in nums]
    return out


def set_root(svg, viewbox, width, height):
    """Replace the viewBox, width and height of the root <svg> element."""
    head, rest = svg.split(">", 1)
    head = re.sub(r'\s(viewBox|width|height|preserveAspectRatio)="[^"]*"', "", head)
    vb = " ".join(repr(v) for v in viewbox)
    head += (f' viewBox="{vb}" width="{width}" height="{height}"'
             ' preserveAspectRatio="none"')
    return head + ">" + rest


def viewbox(svg):
    m = re.search(r'viewBox="([^"]*)"', svg)
    return [float(x) for x in m.group(1).replace(",", " ").split()]


def rasterize(svg, png):
    src = png.with_suffix(".svg")
    src.write_text(svg)
    subprocess.run(["rsvg-convert", "-b", "white", str(src), "-o", str(png)], check=True)


def diff_fraction(a, b, w, h):
    r = subprocess.run(COMPARE + ["-metric", "AE", "-fuzz", "10%", str(a), str(b), "null:"],
                       capture_output=True, text=True)
    if r.returncode not in (0, 1):
        sys.exit(f"magick compare failed: {r.stderr}")
    return float(r.stderr.split()[0]) / (w * h)


def ink(png):
    """Fraction of non-white pixels."""
    r = subprocess.run(CONVERT + [str(png), "-fuzz", "10%", "-fill", "black", "+opaque", "white",
                        "-fill", "white", "-opaque", "white", "-negate", "-format", "%[fx:mean]",
                        "info:"], capture_output=True, text=True, check=True)
    return float(r.stdout)


def main():
    out = Path(sys.argv[1] if len(sys.argv) > 1 else "docs/.lake/golden")
    ref_bb, lean_bb = read_bboxes(REF / "bboxes.tsv"), read_bboxes(out / "bboxes.tsv")
    failures = []
    tmp = Path(tempfile.mkdtemp(prefix="golden-"))
    print(f"{'case':14} {'bbox':5} {'diff':>8} {'control':>8}")
    for name, rb in ref_bb.items():
        lb = lean_bb.get(name)
        tol = BBOX_TOL
        if name.startswith(TEXT_CASES):
            tol = max(tol, TEXT_BBOX_REL_TOL * max(rb[2] - rb[0], rb[3] - rb[1]))
        if name in CONTAINING_BBOX_CASES:
            bbox_ok = lb is not None and lb[0] <= rb[0] + tol and lb[1] <= rb[1] + tol \
                and lb[2] >= rb[2] - tol and lb[3] >= rb[3] - tol
        elif name in BOLD_RIGHT_EDGE_CASES:
            bbox_ok = lb is not None and all(abs(rb[i] - lb[i]) < tol for i in (0, 1, 3)) \
                and lb[2] >= rb[2] - tol
        else:
            bbox_ok = lb is not None and all(abs(x - y) < tol for x, y in zip(rb, lb))
        ref_svg = (REF / f"{name}.svg").read_text()
        lean_svg = (out / f"{name}.svg").read_text()
        vb = viewbox(ref_svg)
        scale = NOMINAL_PX / max(rb[2] - rb[0], rb[3] - rb[1])
        w, h = round(vb[2] * scale), round(vb[3] * scale)
        a, b, c = tmp / f"{name}.ref.png", tmp / f"{name}.lean.png", tmp / f"{name}.ctrl.png"
        rasterize(set_root(ref_svg, vb, w, h), a)
        rasterize(set_root(lean_svg, vb, w, h), b)
        dx = SHIFT * max(rb[2] - rb[0], rb[3] - rb[1])
        rasterize(set_root(lean_svg, [vb[0] + dx, vb[1] + dx, vb[2], vb[3]], w, h), c)
        diff, ctrl = diff_fraction(a, b, w, h), diff_fraction(a, c, w, h)
        blank = ink(a) == 0 or ink(b) == 0
        threshold = THRESHOLD_OVERRIDES.get(name, THRESHOLD)
        problems = [p for p, bad in [("bbox", not bbox_ok), ("blank", blank),
                                     ("diff", diff > threshold),
                                     ("control passes", ctrl <= threshold)] if bad]
        print(f"{name:14} {'ok' if bbox_ok else 'FAIL':5} {diff:8.2%} {ctrl:8.2%}"
              f"  {'ok' if not problems else 'FAIL: ' + ', '.join(problems)}")
        if problems:
            failures.append(name)
    print(f"images in {tmp}")
    if failures:
        sys.exit(f"{len(failures)} golden case(s) failed: {' '.join(failures)}")


if __name__ == "__main__":
    main()
