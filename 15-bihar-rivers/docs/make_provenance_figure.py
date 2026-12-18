"""Data-provenance workflow figure for bihar-streams.

    python3 docs/make_provenance_figure.py      ->  docs/provenance.{png,svg,pdf}

Four columns, left to right: external sources, pipeline scripts (src/), data
products (data/processed), deliverables (out/). Box fill encodes the column's
role and every column is also titled, so identity never rests on color alone.
"""
import pathlib
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch

HERE = pathlib.Path(__file__).resolve().parent

INK, INK2, MUTED = "#1B2230", "#4A5468", "#7A8396"
FILL = {"src": "#E6EEF7", "proc": "#F3F1EA", "data": "#E9F3EE", "out": "#F7ECE4",
        "new": "#FFF4D6"}
EDGE = {"src": "#5B7FA8", "proc": "#8C826A", "data": "#4F8A6C", "out": "#B0663A",
        "new": "#C28A12"}

W, H = 16.0, 10.6
COLX = {"src": 0.15, "proc": 4.55, "data": 8.95, "out": 13.05}
COLW = {"src": 3.6, "proc": 3.7, "data": 3.4, "out": 2.8}

# (key, column, y-center, title, detail lines, style)
NODES = [
    # ---------- sources
    ("hr",   "src", 9.25, "HydroRIVERS v1.0 (Asia)", ["HydroSHEDS · reach lines, UPLAND_SKM,", "NEXT_DOWN, ORD_STRA, LENGTH_KM"], "src"),
    ("hb",   "src", 8.30, "HydroBASINS level 6", ["HydroSHEDS · 27 watersheds in Bihar"], "src"),
    ("gadm", "src", 7.50, "GADM 4.1, India level 1", ["Bihar state boundary"], "src"),
    ("dem",  "src", 6.70, "Copernicus GLO-90 DEM", ["AWS Open Data COGs, 90 m"], "src"),
    ("gf",   "src", 5.70, "GloFAS v4 river discharge", ["Open-Meteo Flood API, 0.05° grid", "daily, 2022-01-01 → 2026-08-28"], "src"),
    ("gfb",  "src", 4.55, "GloFAS v4 baseline, 1991–2020", ["Copernicus EWDS cems-glofas-historical", "version_4_0, daily, Bihar box"], "new"),
    ("wris", "src", 3.45, "Bihar major rivers layer", ["HydroRIVERS lines named via", "India-WRIS (make_bihar_rivers.py)"], "src"),
    ("gau",  "src", 2.30, "Bihar water-level gauges", ["26 stations, stage (m) + warning /", "danger / extreme; Jun–Oct 2022–25"], "src"),
    ("chirps","src", 1.30, "CHIRPS rainfall (not yet used)", ["data/raw/weather_data"], "src"),
    # ---------- processing
    ("p_net",  "proc", 9.00, "fetch_network.py", ["clip to bbox, keep ≥ 50 km² upland"], "proc"),
    ("p_ter",  "proc", 7.25, "fetch_dem.py → build_terrain.py", ["mosaic, log height, basin tint"], "proc"),
    ("p_gf",   "proc", 6.20, "fetch_glofas.py (+ _gaps, _extend)", ["query 3,709 distinct cells"], "proc"),
    ("p_match","proc", 5.40, "match_glofas.py", ["reach → local-max discharge cell"], "proc"),
    ("p_flow", "proc", 4.60, "build_flows_v2.py", ["take cell Q; fill gaps along network"], "proc"),
    ("p_base", "proc", 3.80, "fetch_glofas_ewds.py", ["1,658 cells matched on 2022 overlap"], "new"),
    ("p_pct",  "proc", 3.00, "build_percentile.py", ["30-yr percentiles, seasonal %ile, Q2"], "new"),
    ("p_maj",  "proc", 2.20, "match_major_rivers.py", ["tag reaches with 7 named rivers"], "new"),
    ("p_gau",  "proc", 1.30, "ingest_gauges.py · build_gauges.py", ["build_confidence.py · validate_events.py"], "proc"),
    # ---------- data products
    ("d_net",  "data", 9.00, "reaches.gpkg", ["8,034 reaches (5,738 drawn ≥ 120 km²)"], "data"),
    ("d_ter",  "data", 7.25, "terrain_*.npy", ["elevation, basin, inside-Bihar rasters"], "data"),
    ("d_flow", "data", 4.85, "flow_matrix.npy", ["1,704 days × 8,034 reaches, m³/s"], "data"),
    ("d_pct",  "data", 3.40, "percentile / season_pct / flood_2yr", ["vs 1991–2020 WMO normal"], "new"),
    ("d_maj",  "data", 2.25, "major_river_tag.npy", ["Ganga … Burhi Gandak"], "new"),
    ("d_gau",  "data", 1.30, "gauges.npy · confidence.npy", ["gauge_validation · gauge_event_skill"], "data"),
    # ---------- outputs
    ("p_web",  "out", 6.10, "build_web.py", ["pack frames (every 4th day)", "+ Bihar & river readouts"], "proc"),
    ("o_html", "out", 4.70, "out/bihar.html", ["interactive page", "(assemble_page.py + web/)"], "out"),
    ("o_mp4",  "out", 3.05, "out/*.mp4", ["capture.js → ffmpeg", "1080p and square"], "out"),
]

EDGES = [
    ("hr", "p_net"), ("hb", "p_net"), ("gadm", "p_net"),
    ("dem", "p_ter"), ("hb", "p_ter"), ("gadm", "p_ter"),
    ("gf", "p_gf"), ("p_gf", "p_match"), ("p_match", "p_flow"),
    ("gfb", "p_base"), ("p_base", "p_pct"),
    ("wris", "p_maj"), ("gau", "p_gau"),
    ("p_net", "d_net"), ("p_ter", "d_ter"), ("p_flow", "d_flow"),
    ("p_pct", "d_pct"), ("p_maj", "d_maj"), ("p_gau", "d_gau"),
    ("d_flow", "p_web"), ("d_pct", "p_web"), ("d_net", "p_web"), ("d_ter", "p_web"),
    ("d_maj", "p_web"), ("d_gau", "p_web"),
    ("p_web", "o_html"), ("o_html", "o_mp4"),
]
# cross-links drawn lighter so the main flow reads first
SOFT = [("d_net", "p_match"), ("d_net", "p_flow"), ("d_flow", "p_pct"),
        ("d_net", "p_maj"), ("d_flow", "p_gau"), ("d_net", "p_gau")]


def main():
    fig = plt.figure(figsize=(W, H), dpi=150)
    ax = fig.add_axes([0, 0, 1, 1]); ax.set_xlim(0, W); ax.set_ylim(0, H); ax.axis("off")

    heads = [("src", "1  Sources"), ("proc", "2  Pipeline (src/)"),
             ("data", "3  Products (data/processed)"), ("out", "4  Deliverables (out/)")]
    for k, t in heads:
        ax.text(COLX[k], 10.22, t, fontsize=12.5, fontweight="bold", color=INK, va="center")
    ax.plot([0.15, W - 0.15], [9.95, 9.95], color="#D5D9E0", lw=0.8)

    box = {}
    for key, col, y, title, lines, sty in NODES:
        x, w = COLX[col], COLW[col]
        h = 0.36 + 0.24 * len(lines)
        if key == "chirps":
            ls = (0, (3, 2))
        else:
            ls = "solid"
        ax.add_patch(FancyBboxPatch((x, y - h / 2), w, h,
                     boxstyle="round,pad=0.02,rounding_size=0.08",
                     fc=FILL[sty], ec=EDGE[sty], lw=1.1, ls=ls))
        ax.text(x + 0.12, y + h / 2 - 0.2, title, fontsize=9.3, fontweight="bold",
                color=INK if key != "chirps" else MUTED, va="center")
        for i, ln in enumerate(lines):
            ax.text(x + 0.12, y + h / 2 - 0.44 - 0.24 * i, ln, fontsize=7.9,
                    color=INK2 if key != "chirps" else MUTED, va="center")
        box[key] = (x, y, w, h)

    def port(k, side):
        x, y, w, h = box[k]
        return (x + w, y) if side == "r" else (x, y) if side == "l" else \
               (x + w / 2, y - h / 2) if side == "b" else (x + w / 2, y + h / 2)

    def arrow(a, b, soft=False):
        xa, ya, wa, ha = box[a]; xb, yb, wb, hb = box[b]
        if abs(xa - xb) < 0.01:                       # same column: vertical
            p0, p1 = (port(a, "b"), port(b, "t")) if ya > yb else (port(a, "t"), port(b, "b"))
            rad = 0.0
        elif xa > xb:                                 # back-link to the left
            p0, p1 = port(a, "l"), port(b, "r"); rad = 0.12
        else:
            p0, p1 = port(a, "r"), port(b, "l"); rad = 0.0
        ax.add_patch(FancyArrowPatch(p0, p1, arrowstyle="-|>", mutation_scale=9,
                     connectionstyle=f"arc3,rad={rad}",
                     color="#B7BDC8" if soft else "#5E6778",
                     lw=0.7 if soft else 1.0, ls=(0, (2, 2)) if soft else "solid",
                     shrinkA=2, shrinkB=2, zorder=0))

    for a, b in SOFT:
        arrow(a, b, soft=True)
    for a, b in EDGES:
        arrow(a, b)

    # legend
    ly = 0.35
    items = [("src", "external source"), ("proc", "script"), ("data", "data product"),
             ("out", "deliverable"), ("new", "added Nov 2026: 30-yr baseline & river readouts")]
    x = 0.15
    for sty, lab in items:
        ax.add_patch(FancyBboxPatch((x, ly - 0.1), 0.32, 0.2, boxstyle="round,pad=0.01,rounding_size=0.04",
                                    fc=FILL[sty], ec=EDGE[sty], lw=1))
        ax.text(x + 0.42, ly, lab, fontsize=8.3, color=INK2, va="center")
        x += 0.62 + 0.075 * len(lab)
    ax.plot([], [])
    ax.text(W - 0.15, ly, "dashed gray = supporting input (network topology, flows)",
            fontsize=8, color=MUTED, va="center", ha="right")

    for ext in ("png", "svg", "pdf"):
        fig.savefig(HERE / f"provenance.{ext}", facecolor="white")
    print("wrote", ", ".join(str(HERE / f"provenance.{e}") for e in ("png", "svg", "pdf")))


if __name__ == "__main__":
    main()
