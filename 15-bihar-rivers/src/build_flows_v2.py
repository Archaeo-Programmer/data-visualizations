"""Bihar discharge, taken straight from GloFAS.

The Connecticut method -- convert gages to runoff, interpolate that field, and
accumulate downstream -- was abandoned here after two measurements said it
cannot work in Bihar:

  1. Specific discharge across the 860 GloFAS anchors spans 1,533x from p10 to
     p90 (0.02 to 30.4 L/s/km2). Connecticut's was near-uniform. Bihar mixes
     Himalayan rivers carrying snowmelt from hundreds of kilometres upstream
     with local monsoon-only plains streams, so there is no smooth runoff field
     to interpolate. Holding out an anchor and rebuilding it that way scored a
     median NSE of -4.9.
  2. GloFAS already routes. Cross-correlating the Ganges upstream and
     downstream of Bihar gives a best lag of 1 day (r = 0.81), so the
     travelling wave is in the source data and adding our own would double it.

So each reach simply takes the discharge of its own GloFAS cell. Where a cell
returned no data, the value is carried along the river network from the
nearest reach that has one, scaled by the ratio of upstream areas -- the one
place a hydrological assumption is still needed, and a local one.
"""
import sys, pathlib, warnings
import numpy as np, pandas as pd, geopandas as gpd
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import INTERIM, PROCESSED

AREA_EXP = 0.85       # Q ~ A^0.85 when carrying a value to an ungauged reach


def fill_along_network(net, Q, have):
    """Carry GloFAS values along the river to reaches whose cell had none."""
    hid = net.HYRIV_ID.to_numpy()
    nxt = net.NEXT_DOWN.fillna(0).to_numpy()
    pos = {h: i for i, h in enumerate(hid)}
    up = {}
    for i, x in enumerate(nxt):
        up.setdefault(x, []).append(i)
    area = np.maximum(net.UPLAND_SKM.to_numpy(dtype=float), 1.0)

    filled = have.copy()
    order = np.argsort(net.DIST_DN_KM.to_numpy())          # downstream first
    # pass 1: inherit downstream -> upstream
    for i in order:
        if filled[i]:
            continue
        j = pos.get(nxt[i])
        if j is not None and filled[j]:
            Q[:, i] = Q[:, j] * (area[i] / area[j]) ** AREA_EXP
            filled[i] = True
    # pass 2: inherit upstream -> downstream for anything still empty
    for i in order[::-1]:
        if filled[i]:
            continue
        srcs = [k for k in up.get(hid[i], []) if filled[k]]
        if srcs:
            k = max(srcs, key=lambda s: area[s])
            Q[:, i] = Q[:, k] * (area[i] / area[k]) ** AREA_EXP
            filled[i] = True
    return Q, filled


if __name__ == "__main__":
    net = gpd.read_file(INTERIM / "bihar_network.gpkg", layer="rivers").reset_index(drop=True)
    Qcell = np.load(INTERIM / "glofas_cells.npy")
    # Matched cells, not the naive nearest: see match_glofas.py. HydroRIVERS
    # and GloFAS draw rivers in different places, and sampling at a reach's own
    # coordinates put the Ganges in a 2 m3/s cell.
    mp = INTERIM / "glofas_reach_cell_matched.npy"
    cell_of = np.load(mp if mp.exists() else INTERIM / "glofas_reach_cell.npy")
    dates = pd.DatetimeIndex(pd.read_parquet(INTERIM / "glofas_dates.parquet").date)
    ok_cell = np.isfinite(Qcell).all(axis=0)

    Q = Qcell[:, cell_of].astype("float32").copy()
    have = ok_cell[cell_of].copy()
    print(f"[flow] {len(net):,} reaches | {have.sum():,} take GloFAS directly "
          f"({100*have.mean():.0f}%)")
    Q, filled = fill_along_network(net, Q, have)
    print(f"[flow] after carrying along the network: {filled.sum():,} "
          f"({100*filled.mean():.0f}%) have a value")
    Q[:, ~filled] = 0.0
    Q = np.nan_to_num(Q, nan=0.0, posinf=0.0, neginf=0.0)

    np.save(PROCESSED / "flow_matrix.npy", Q)
    np.save(PROCESSED / "flow_direct.npy", have)
    net.to_file(PROCESSED / "reaches.gpkg", layer="rivers", driver="GPKG")
    pd.Series(dates, name="date").to_frame().to_parquet(
        PROCESSED / "dates.parquet", index=False)

    hid = net.HYRIV_ID.to_numpy(); nxt = net.NEXT_DOWN.fillna(0).to_numpy()
    pos = {h: i for i, h in enumerate(hid)}
    pr = [(i, pos[x]) for i, x in enumerate(nxt) if x in pos]
    a = np.array([p[0] for p in pr]); b = np.array([p[1] for p in pr])
    mq = Q.mean(axis=0)
    print(f"[flow] downstream non-decreasing at "
          f"{100*(mq[b] >= 0.995*mq[a]).mean():.1f}% of {len(pr):,} junctions "
          f"(GloFAS routes, so some days genuinely dip)")
    big = net.UPLAND_SKM.idxmax()
    s = pd.Series(Q[:, big], index=dates)
    print(f"[flow] Ganges: min {s.min():,.0f}  median {s.median():,.0f}  "
          f"max {s.max():,.0f} m3/s on {s.idxmax():%Y-%m-%d}")
    mon = pd.Series(Q.sum(axis=1), index=dates).groupby(dates.month).median()
    print("[flow] statewide seasonal cycle (median of summed reach flow):")
    for m in [1,4,6,7,8,9,11]:
        print(f"    {pd.Timestamp(2024,m,1):%b}: {mon[m]:>12,.0f}")
