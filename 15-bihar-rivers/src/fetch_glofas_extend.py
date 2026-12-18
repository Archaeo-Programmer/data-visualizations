"""Fetch GloFAS only for cells the extended network added.

The bbox grew north to bring in the Nepal headwaters, so most cells are
already on disk. This keys them by rounded coordinate, fetches the difference,
and merges -- rather than re-running the whole 3,000-cell pull.
"""
import sys, pathlib, time, warnings
import numpy as np, pandas as pd, geopandas as gpd, requests
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import INTERIM, START_DATE, FLOOD_API, GLOFAS_RES

BATCH, PAUSE = 12, 3.5


def fetch(lats, lons, end, tries=5):
    for a in range(tries):
        try:
            r = requests.get(FLOOD_API, params=dict(
                latitude=",".join(f"{v:.4f}" for v in lats),
                longitude=",".join(f"{v:.4f}" for v in lons),
                daily="river_discharge", start_date=START_DATE, end_date=end),
                timeout=300)
            if r.status_code == 429:
                raise RuntimeError("429")
            r.raise_for_status()
            j = r.json()
            return j if isinstance(j, list) else [j]
        except Exception:
            if a == tries - 1:
                return []
            time.sleep(PAUSE * (2 ** a))
    return []


if __name__ == "__main__":
    net = gpd.read_file(INTERIM / "bihar_network.gpkg", layer="rivers")
    pt = net.geometry.interpolate(1.0, normalized=True)
    ix = np.round(pt.x.values / GLOFAS_RES).astype(int)
    iy = np.round(pt.y.values / GLOFAS_RES).astype(int)
    want = np.unique(ix.astype(np.int64) * 100000 + iy)

    Q0 = np.load(INTERIM / "glofas_cells.npy")
    xy0 = np.load(INTERIM / "glofas_cell_xy.npy")
    dates = pd.DatetimeIndex(pd.read_parquet(INTERIM / "glofas_dates.parquet").date)
    end = dates.max().strftime("%Y-%m-%d")
    have = (np.round(xy0[:, 0] / GLOFAS_RES).astype(np.int64) * 100000
            + np.round(xy0[:, 1] / GLOFAS_RES).astype(np.int64))
    idx0 = {k: i for i, k in enumerate(have)}
    new = np.array([k for k in want if k not in idx0])
    print(f"[ext] network wants {len(want):,} cells | {len(new):,} are new")

    Q = np.full((len(dates), len(want)), np.nan, dtype="float32")
    for j, k in enumerate(want):
        i = idx0.get(k)
        if i is not None:
            Q[:, j] = Q0[:, i]
    pos = {k: j for j, k in enumerate(want)}

    nx = (new // 100000) * GLOFAS_RES
    ny = (new % 100000) * GLOFAS_RES
    t0 = time.time(); got = 0
    for i in range(0, len(new), BATCH):
        res = fetch(ny[i:i+BATCH], nx[i:i+BATCH], end)
        for m, rec in enumerate(res):
            q = rec.get("daily", {}).get("river_discharge")
            if q and len(q) == len(dates) and i + m < len(new):
                Q[:, pos[new[i+m]]] = np.array(q, dtype="float32"); got += 1
        if (i // BATCH) % 15 == 0:
            el = time.time() - t0
            print(f"  {i+BATCH:5d}/{len(new)} got={got} [{el/60:.1f} min, "
                  f"~{el/max(i+1,1)*(len(new)-i)/60:.0f} min left]", flush=True)
            np.save(INTERIM / "glofas_cells_ext.npy", Q)
        time.sleep(PAUSE)

    np.save(INTERIM / "glofas_cells_ext.npy", Q)
    np.save(INTERIM / "glofas_cell_xy_ext.npy",
            np.c_[(want // 100000) * GLOFAS_RES, (want % 100000) * GLOFAS_RES])
    ok = np.isfinite(Q).all(axis=0)
    print(f"[ext] {ok.sum():,}/{len(want):,} cells complete ({100*ok.mean():.0f}%)")
