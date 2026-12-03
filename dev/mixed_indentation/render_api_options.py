"""Render a side-by-side comparison of the mixed row group layout API options.

Run from the package root:
    python dev/mixed_indentation/render_api_options.py
Writes dev/mixed_indentation/api_options.png
"""

from pathlib import Path

from PIL import Image, ImageDraw, ImageFont

OUT = Path(__file__).with_name("api_options.png")
FONTS = Path("C:/Windows/Fonts")

# ---- content ---------------------------------------------------------------

OPTIONS = [
    {
        "name": "0. column_grps / indented_grps",
        "sub": "Current PoC",
        "where": 'element_row_grp_loc(\n  "column", ...)',
    },
    {
        "name": "1. stub_structure()",
        "sub": "New function, one arg per column",
        "where": "element_row_grp_loc(stub = ...)\n  or row_grp_plan(stub = ...)",
    },
    {
        "name": "1b. stub_cols",
        "sub": "List of printed stub columns",
        "where": 'element_row_grp_loc(\n  "column", stub_cols = ...)',
        "recommended": True,
    },
    {
        "name": "2. Layout string",
        "sub": "| = next column,  > = indented under",
        "where": "element_row_grp_loc(\n  stub = \"...\")",
    },
    {
        "name": "3. Per-group location",
        "sub": "Named list, one entry per group",
        "where": "element_row_grp_loc(\n  location = list(...))",
    },
    {
        "name": "4. In col_plan()",
        "sub": "stub_indent() helper",
        "where": "col_plan(...)",
    },
]

# (title, subtitle, sketch)
LAYOUTS = [
    (
        "Target",
        "group = c(AEBODSYS, AEHLGT)\nlabel = AETERM",
        "AEBODSYS | AEHLGT\n         |   AETERM",
    ),
    (
        "L1",
        "1 column, 2 indented",
        "SOC | HLGT\n    |   HLT\n    |     PT",
    ),
    (
        "L2",
        "2 columns, 1 indented",
        "SOC | HLGT | HLT\n    |      |   PT",
    ),
    (
        "L3",
        'today: "indented"',
        "SOC\n  HLGT\n    HLT\n      PT",
    ),
    (
        "L4",
        'today: "column"',
        "SOC | HLGT | HLT | PT",
    ),
]

NEW, EXISTING, DUPLICATE = "new", "existing", "duplicate"

# cells[layout_idx][option_idx] = (code, status)
CELLS = [
    # Target
    [
        ('element_row_grp_loc(\n  "column",\n  column_grps   = "AEBODSYS",\n  indented_grps = "AEHLGT"\n)', NEW),
        ("stub_structure(\n  AEBODSYS,\n  c(AEHLGT, AETERM)\n)", NEW),
        ('stub_cols = list(\n  "AEBODSYS",\n  c("AEHLGT", "AETERM")\n)', NEW),
        ('stub = "AEBODSYS | AEHLGT > AETERM"', NEW),
        ('location = list(\n  AEBODSYS = "column",\n  AEHLGT   = "indented"\n)', NEW),
        ("col_plan(\n  AEBODSYS,\n  stub_indent(AEHLGT, AETERM),\n  everything()\n)", NEW),
    ],
    # L1
    [
        ('element_row_grp_loc(\n  "column",\n  column_grps = "SOC"\n)', NEW),
        ("stub_structure(\n  SOC,\n  c(HLGT, HLT, PT)\n)", NEW),
        ('stub_cols = list(\n  "SOC",\n  c("HLGT", "HLT", "PT")\n)', NEW),
        ('stub = "SOC | HLGT > HLT > PT"', NEW),
        ('location = list(\n  SOC  = "column",\n  HLGT = "indented",\n  HLT  = "indented"\n)', NEW),
        ("col_plan(\n  SOC,\n  stub_indent(HLGT, HLT, PT),\n  everything()\n)", NEW),
    ],
    # L2
    [
        ('element_row_grp_loc(\n  "column",\n  indented_grps = "HLT"\n)', NEW),
        ("stub_structure(\n  SOC, HLGT,\n  c(HLT, PT)\n)", NEW),
        ('stub_cols = list(\n  "SOC", "HLGT",\n  c("HLT", "PT")\n)', NEW),
        ('stub = "SOC | HLGT | HLT > PT"', NEW),
        ('location = list(\n  SOC  = "column",\n  HLGT = "column",\n  HLT  = "indented"\n)', NEW),
        ("col_plan(\n  SOC, HLGT,\n  stub_indent(HLT, PT),\n  everything()\n)", NEW),
    ],
    # L3
    [
        ('element_row_grp_loc("indented")', EXISTING),
        ("stub_structure(\n  c(SOC, HLGT, HLT, PT)\n)", DUPLICATE),
        ('element_row_grp_loc("indented")', EXISTING),
        ('stub = "SOC > HLGT > HLT > PT"', DUPLICATE),
        ('location = "indented"', EXISTING),
        ('row_grp_plan(label_loc =\n  element_row_grp_loc("indented"))', EXISTING),
    ],
    # L4
    [
        ('element_row_grp_loc("column")', EXISTING),
        ("stub_structure(\n  SOC, HLGT, HLT, PT\n)", DUPLICATE),
        ('element_row_grp_loc("column")', EXISTING),
        ('stub = "SOC | HLGT | HLT | PT"', DUPLICATE),
        ('location = "column"', EXISTING),
        ('row_grp_plan(label_loc =\n  element_row_grp_loc("column"))', EXISTING),
    ],
]

# (+/-, text)
SUMMARY = [
    [("+", "Already implemented"), ("-", "Label never appears"), ("-", '"column" misleading'), ("-", "Layout split over 2 args")],
    [("+", "Call reads like the output"), ("+", "Bare names"), ("-", "New exported function"), ("-", "Duplicates existing layouts")],
    [("+", "Call reads like the output"), ("+", "Label is explicit"), ("+", "One arg, no new function"), ("-", "Strings, not bare names")],
    [("+", "Most compact"), ("-", "New mini-language"), ("-", "No autocomplete"), ("-", "Duplicates existing layouts")],
    [("+", "Explicit per group"), ("-", "Label never appears"), ("-", "Invalid combos easy"), ("-", "location: string or list")],
    [("+", "Headers in one place"), ("+", "Least typing"), ("-", "Mixes row/col concerns"), ("-", "Needs a col_plan()")],
]

# ---- style -----------------------------------------------------------------

BG = "#FFFFFF"
INK = "#1F2328"
MUTED = "#6B7280"
EXISTING_INK = "#9AA0A6"
GRID = "#D9DEE5"
HEADER_BG = "#F3F5F8"
LABEL_BG = "#FAFBFC"
CODE_BG = "#F6F8FA"
ACCENT = "#2563EB"
ACCENT_BG = "#EEF4FF"
DUP_INK = "#92400E"
DUP_BG = "#FEF3C7"
DUP_LINE = "#F59E0B"
PLUS = "#15803D"
MINUS = "#B91C1C"

F_TITLE = ImageFont.truetype(str(FONTS / "segoeuib.ttf"), 40)
F_SUBTITLE = ImageFont.truetype(str(FONTS / "segoeui.ttf"), 22)
F_HEAD = ImageFont.truetype(str(FONTS / "segoeuib.ttf"), 25)
F_SUB = ImageFont.truetype(str(FONTS / "segoeui.ttf"), 19)
F_ROW = ImageFont.truetype(str(FONTS / "segoeuib.ttf"), 26)
F_SMALL = ImageFont.truetype(str(FONTS / "segoeui.ttf"), 18)
F_CODE = ImageFont.truetype(str(FONTS / "consola.ttf"), 20)
F_CODE_SMALL = ImageFont.truetype(str(FONTS / "consola.ttf"), 17)
F_BADGE = ImageFont.truetype(str(FONTS / "segoeuib.ttf"), 15)

MARGIN = 48
LABEL_W = 340
COL_W = 460
PAD = 18
CODE_LINE_H = 26
SMALL_LINE_H = 23

# ---- helpers ---------------------------------------------------------------


def text_h(lines, line_h):
    return len(lines) * line_h


def draw_lines(d, x, y, text, font, fill, line_h):
    for i, line in enumerate(text.split("\n")):
        d.text((x, y + i * line_h), line, font=font, fill=fill)


def cell_code_height(code, status):
    note = 28 if status != NEW else 0
    return text_h(code.split("\n"), CODE_LINE_H) + 2 * PAD + 20 + note


# ---- layout ----------------------------------------------------------------

n_opt = len(OPTIONS)
width = 2 * MARGIN + LABEL_W + n_opt * COL_W

title_h = 150
header_h = 168
row_heights = []
for li, (title, sub, sketch) in enumerate(LAYOUTS):
    label_h = 34 + text_h(sub.split("\n"), SMALL_LINE_H) + 12 + text_h(sketch.split("\n"), SMALL_LINE_H) + 2 * PAD + 16
    code_h = max(cell_code_height(code, status) for code, status in CELLS[li])
    row_heights.append(max(label_h, code_h))
summary_h = 2 * PAD + 34 + len(SUMMARY[0]) * 30
height = MARGIN + title_h + header_h + sum(row_heights) + summary_h + MARGIN + 40

img = Image.new("RGB", (width, height), BG)
d = ImageDraw.Draw(img)

x0 = MARGIN
col_x = [x0 + LABEL_W + i * COL_W for i in range(n_opt)]
table_top = MARGIN + title_h
table_bottom = table_top + header_h + sum(row_heights) + summary_h

# title + legend
d.text((x0, MARGIN), "Mixed row group layout: API options", font=F_TITLE, fill=INK)
d.text(
    (x0, MARGIN + 56),
    "Same layouts expressed in each candidate API. None of the options break existing specs.",
    font=F_SUBTITLE,
    fill=MUTED,
)
ly = MARGIN + 98
lx = x0
for swatch_bg, swatch_line, label in [
    (CODE_BG, GRID, "New syntax for this layout"),
    (BG, GRID, "Existing API, unchanged"),
    (DUP_BG, DUP_LINE, "Duplicates a layout the existing API already covers"),
]:
    d.rounded_rectangle([lx, ly, lx + 26, ly + 22], radius=5, fill=swatch_bg, outline=swatch_line, width=2)
    d.text((lx + 36, ly - 1), label, font=F_SUB, fill=MUTED)
    lx += 36 + d.textlength(label, font=F_SUB) + 40

# recommended column background (drawn first so grid sits on top)
for i, opt in enumerate(OPTIONS):
    if opt.get("recommended"):
        d.rectangle([col_x[i], table_top, col_x[i] + COL_W, table_bottom], fill=ACCENT_BG)

# header row
d.rectangle([x0, table_top, x0 + LABEL_W, table_top + header_h], fill=HEADER_BG)
d.text((x0 + PAD, table_top + PAD), "Layout", font=F_HEAD, fill=INK)
d.text((x0 + PAD, table_top + PAD + 36), "Where the option lives:", font=F_SUB, fill=MUTED)
for i, opt in enumerate(OPTIONS):
    cx = col_x[i]
    if not opt.get("recommended"):
        d.rectangle([cx, table_top, cx + COL_W, table_top + header_h], fill=HEADER_BG)
    y = table_top + PAD
    if opt.get("recommended"):
        badge = "RECOMMENDED"
        bw = d.textlength(badge, font=F_BADGE) + 20
        d.rounded_rectangle([cx + PAD, y, cx + PAD + bw, y + 24], radius=12, fill=ACCENT)
        d.text((cx + PAD + 10, y + 3), badge, font=F_BADGE, fill="#FFFFFF")
        y += 30
    d.text((cx + PAD, y), opt["name"], font=F_HEAD, fill=ACCENT if opt.get("recommended") else INK)
    d.text((cx + PAD, y + 34), opt["sub"], font=F_SUB, fill=MUTED)
    draw_lines(d, cx + PAD, y + 66, opt["where"], F_CODE_SMALL, MUTED, 21)

# layout rows
y = table_top + header_h
for li, (title, sub, sketch) in enumerate(LAYOUTS):
    rh = row_heights[li]
    d.rectangle([x0, y, x0 + LABEL_W, y + rh], fill=LABEL_BG)
    d.text((x0 + PAD, y + PAD), title, font=F_ROW, fill=INK)
    sub_y = y + PAD + 36
    draw_lines(d, x0 + PAD, sub_y, sub, F_SMALL, MUTED, SMALL_LINE_H)
    sketch_y = sub_y + text_h(sub.split("\n"), SMALL_LINE_H) + 12
    draw_lines(d, x0 + PAD, sketch_y, sketch, F_CODE_SMALL, INK, SMALL_LINE_H)

    for oi, (code, status) in enumerate(CELLS[li]):
        cx = col_x[oi]
        box = [cx + PAD, y + PAD, cx + COL_W - PAD, y + PAD + text_h(code.split("\n"), CODE_LINE_H) + 20]
        if status == EXISTING:
            fill, outline, ink, note = BG, GRID, EXISTING_INK, "existing API"
        elif status == DUPLICATE:
            fill, outline, ink, note = DUP_BG, DUP_LINE, DUP_INK, "duplicates existing API"
        else:
            fill, outline, ink, note = CODE_BG, GRID, INK, None
        d.rounded_rectangle(box, radius=8, fill=fill, outline=outline, width=2 if status == DUPLICATE else 1)
        draw_lines(d, cx + PAD + 12, y + PAD + 10, code, F_CODE, ink, CODE_LINE_H)
        if note:
            d.text((cx + PAD + 2, box[3] + 6), note, font=F_SMALL, fill=ink)
    y += rh

# summary row
d.rectangle([x0, y, x0 + LABEL_W, y + summary_h], fill=HEADER_BG)
d.text((x0 + PAD, y + PAD), "Trade-offs", font=F_ROW, fill=INK)
for oi, items in enumerate(SUMMARY):
    cx = col_x[oi]
    for k, (sign, text) in enumerate(items):
        ty = y + PAD + k * 30
        d.text((cx + PAD, ty), sign, font=F_HEAD, fill=PLUS if sign == "+" else MINUS)
        d.text((cx + PAD + 24, ty + 3), text, font=F_SUB, fill=INK)

# grid lines
d.rectangle([x0, table_top, x0 + LABEL_W + n_opt * COL_W, table_bottom], outline=GRID, width=2)
yy = table_top + header_h
d.line([x0, yy, x0 + LABEL_W + n_opt * COL_W, yy], fill=GRID, width=2)
for rh in row_heights:
    yy += rh
    d.line([x0, yy, x0 + LABEL_W + n_opt * COL_W, yy], fill=GRID, width=2)
for cx in col_x:
    d.line([cx, table_top, cx, table_bottom], fill=GRID, width=2)

# accent border around recommended column
for i, opt in enumerate(OPTIONS):
    if opt.get("recommended"):
        d.rectangle([col_x[i], table_top, col_x[i] + COL_W, table_bottom], outline=ACCENT, width=4)

# footer
d.text(
    (x0, table_bottom + 16),
    "Full write-up: dev/mixed_indentation/api_options.md",
    font=F_SMALL,
    fill=MUTED,
)

img.save(OUT)
print(f"wrote {OUT} ({width}x{height})")
