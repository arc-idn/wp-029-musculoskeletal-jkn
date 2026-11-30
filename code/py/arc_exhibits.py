"""NCD-R-01 report helpers: reading the effective tables, drawing and captioning exhibits, the companion workbook.

Used by report_musculoskeletal_depth.qmd. Reads outputs/*.csv (written by R/10_effective_tables.R); writes
outputs/tables/<name>.csv for every table the report shows and, at the end, outputs/musculoskeletal_depth_tables.xlsx.
It changes how exhibits look and are captioned, never what they show.
"""
import io
import re
import sys
import textwrap
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from IPython.display import HTML, display
from matplotlib.ticker import FuncFormatter

sys.path.insert(0, str(Path(__file__).parent / "_arc"))
import arc_mpl                                              # ARC house style for matplotlib (black axes, no grid)
from arc_report import tbl as _kit_tbl, unit_badge          # noqa: F401  (the kit's table and badge helpers)

CODE = "NCD-R-01"
OUT = Path("outputs")
MAX_W = 7.0
arc_mpl.apply(max_width_in=MAX_W, code=CODE)                 # centre palette: navy lead, the heart-failure categorical colours
plt.rcParams["font.family"] = ["Arial", "Liberation Sans", "DejaVu Sans"]   # Liberation Sans has the metrics of Arial
P = arc_mpl.palette(CODE)

# Named colours of the report, mapped to the house palette by name (the old report used a navy, blue, teal, amber, red, green set)
NAVY, BLUE, TEAL, AMBER, RED, GREEN, GREY = P["lead"], P["tint"], P["teal"], P["gold"], P["rust"], P["green"], P["grey"]
LGREY = "#cbd5e1"
SEQ = [NAVY, BLUE, TEAL, AMBER, GREEN, RED, GREY]
MAP_CMAP = matplotlib.colors.LinearSegmentedColormap.from_list("arc_seq", P["seq"])   # choropleth ramp, light to navy

SOURCE = "BPJS Kesehatan Sample Data, regular sample, 2015-2024"
BASIS = {"weighted": "weighted by PSTV15 (national projection)", "sample": "sample records, not projected",
         "both": "sample records and projections weighted by PSTV15", None: ""}

_REG = {}                                                   # name -> DataFrame, for the companion workbook


def D(name):
    """One effective table, outputs/<name>.csv."""
    return pd.read_csv(OUT / f"{name}.csv")


def n(x, d=0):
    return f"{x:,.{d}f}"


def f3(v):
    """+0.284 style: three decimals, halves rounded up (the table shows four decimals, so a 5 in the fourth place goes up)."""
    from decimal import Decimal, ROUND_HALF_UP
    q = Decimal(repr(round(abs(float(v)), 6))).quantize(Decimal("0.001"), rounding=ROUND_HALF_UP)
    return ("+" if v >= 0 else "-") + str(q)


def log_ticks(ax):
    """Plain tick labels (0.5, 1, 2, 4) on a log axis, without the 10^x notation that collides at narrow spacing."""
    lo, hi = ax.get_xlim()
    ticks = [t for t in (0.05, 0.1, 0.25, 0.5, 1, 2, 3, 4, 6) if lo <= t <= hi]
    ax.set_xticks(ticks)
    ax.set_xticklabels([f"{t:g}" for t in ticks])
    ax.minorticks_off()


def newfig(w=9, h=4.6):
    fig, ax = plt.subplots(figsize=(w, h))
    return fig, ax


def zero_base(ax, vals):
    ax.set_ylim(0, max(vals) * 1.12 if len(vals) else 1)


def thousands(ax):
    ax.yaxis.set_major_formatter(FuncFormatter(lambda v, p: f"{v:,.0f}"))


def _wrap_to_width(fig, text, fontprops, max_px):
    """Break `text` into lines no wider than max_px at the given font, never inside a word."""
    r = fig.canvas.get_renderer()
    words, lines, cur = text.split(), [], ""
    for w in words:
        t = (cur + " " + w).strip()
        if r.get_text_width_height_descent(t, fontprops, False)[0] <= max_px or not cur:
            cur = t
        else:
            lines.append(cur)
            cur = w
    lines.append(cur)
    return "\n".join(lines)


def _wrap_titles(fig):
    """Wrap every axes title and the suptitle so that none runs past the figure edge."""
    fig.tight_layout()
    fw = fig.get_figwidth() * fig.dpi
    for ax in fig.axes:
        for loc, obj in (("left", ax._left_title), ("center", ax.title)):
            txt = ax.get_title(loc)
            if not txt or "\n" in txt:
                continue
            x0 = ax.get_position().x0 * fw
            avail = (fw - x0) * 0.97 if loc == "left" else ax.get_position().width * fw * 1.15
            ax.set_title(_wrap_to_width(fig, txt, obj.get_fontproperties(), avail), loc=loc)
    if fig._suptitle is not None and "\n" not in fig._suptitle.get_text():
        fig.suptitle(_wrap_to_width(fig, fig._suptitle.get_text(), fig._suptitle.get_fontproperties(), fw * 0.95),
                     fontsize=fig._suptitle.get_fontsize(), fontweight=fig._suptitle.get_fontweight())
    fig.tight_layout()


_FIGN = [0]


def show(fig):
    """Emit the figure as inline vector SVG (safe for the Hub and scaling with the column)."""
    _FIGN[0] += 1
    plt.rcParams["svg.hashsalt"] = f"arcfig{_FIGN[0]}"
    w, h = fig.get_size_inches()                       # draw at the column width, so that text keeps its size (arc_mpl)
    if w > MAX_W:
        fig.set_size_inches(MAX_W, h * MAX_W / w)
    _wrap_titles(fig)
    buf = io.StringIO()
    fig.savefig(buf, format="svg", bbox_inches="tight", metadata={"Date": None})
    plt.close(fig)
    svg = buf.getvalue()
    svg = svg[svg.find("<svg"):]
    svg = re.sub(r"<metadata>.*?</metadata>", "", svg, flags=re.S)
    svg = re.sub(r'<svg([^>]*?)\s+width="[^"]*"\s+height="[^"]*"', r"<svg\1", svg, count=1)
    svg = svg.replace("<svg", '<svg style="width:100%;height:auto;max-width:100%"', 1)
    display(HTML(f'<figure class="arc-fig"><div class="table-wrap">{svg}</div></figure>'))


def _esc(s):
    return str(s).replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;")


def _note(unit, basis, note, source, label):
    """The line under an exhibit: badge, label, Source and Note."""
    b = BASIS.get(basis, "")                           # a basis other than weighted, sample or both adds no phrase
    parts = [unit_badge(unit, basis if basis in ("weighted", "sample", "both") else None)]
    if label:
        parts.append(f"<b>{_esc(label)}</b>")
    parts.append(f"Source: {_esc(source or SOURCE)} | Note: unit = {_esc(unit)}" + (f", {b}" if b else "") + ".")
    if note:
        parts.append(note)
    return " ".join(parts)


def tbl(df, note=None, unit="person", basis=None, prec=1, index=False, rename=None, title=None, name=None, source=None):
    """A captioned house table: title above (the table caption), the numbers shown also written to outputs/tables/<name>.csv."""
    d = df.rename(columns=rename) if rename else df
    if name:
        (OUT / "tables").mkdir(parents=True, exist_ok=True)
        d.to_csv(OUT / "tables" / f"{name}.csv", index=index)
        _REG[name] = d.reset_index() if index else d
    t = d.to_html(index=index, border=0, na_rep="not shown", escape=False, float_format=lambda v: f"{v:,.{prec}f}")
    if title:
        t = t.replace('class="dataframe">', f'class="dataframe">\n<caption>{_esc(title)}</caption>', 1)
    return HTML(f'<div class="table-wrap" style="overflow:auto;max-height:70vh">{t}</div>'
                f'<div class="tblnote">{_note(unit, basis, note, source, None)}</div>')


def fig_caption(unit="person", basis=None, note=None, title=None, source=None):
    """The caption under a chart: badge, figure label, Source and Note."""
    return HTML(f'<div class="tblnote">{_note(unit, basis, note, source, title)}</div>')


def write_workbook(path="musculoskeletal_depth_tables.xlsx"):
    """One workbook of every table the report showed, one sheet per table (names cut to Excel's 31 characters)."""
    used, sheets = set(), {}
    for k, v in _REG.items():
        s = re.sub(r"[^A-Za-z0-9_]", "", k.replace("tbl_", ""))[:31] or "sheet"
        base, i = s, 2
        while s in used:
            s = f"{base[:28]}_{i}"; i += 1
        used.add(s); sheets[s] = v
    with pd.ExcelWriter(OUT / path) as xw:
        for s, v in sheets.items():
            v.to_excel(xw, sheet_name=s, index=False)
    return len(sheets)


def provinces(topo="geo/id_prov.topo.json", provcsv="geo/provinces.csv"):
    """The province polygons {gis code: {name, rings}} from the vendored TopoJSON (decoded by hand, no geopandas)."""
    import csv
    import json
    t = json.load(open(topo))
    sc, tr = t["transform"]["scale"], t["transform"]["translate"]
    arcs = []
    for a in t["arcs"]:
        x = y = 0
        pts = []
        for dx, dy in a:
            x += dx; y += dy
            pts.append((x * sc[0] + tr[0], y * sc[1] + tr[1]))
        arcs.append(pts)

    def ring(idxs):
        out = []
        for i in idxs:
            seg = arcs[~i][::-1] if i < 0 else arcs[i]
            out.extend(seg if not out else seg[1:])
        return out

    geoms = t["objects"]["provinces"]["geometries"]
    lut = {int(r["topojson_idx"]): (r["gis_code"], r["name"]) for r in csv.DictReader(open(provcsv))}
    res = {}
    for i, g in enumerate(geoms):
        polys = g["arcs"] if g["type"] == "MultiPolygon" else [g["arcs"]]
        rings = [ring(r) for poly in polys for r in poly]
        code, nm = lut.get(i, (None, None))
        if code is not None:
            res.setdefault(int(code), {"name": nm, "rings": []})["rings"].extend(rings)
    return res
