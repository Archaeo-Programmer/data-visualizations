"""GloFAS river discharge for the Bihar network, via Open-Meteo's Flood API.

GloFAS is a 0.05 deg grid, so thousands of HydroRIVERS reaches collapse onto
about three thousand distinct cells. We query the cells, not the reaches.

This is the source that failed for Connecticut and is right here: Bihar has
2,489 reaches above GloFAS's 500 km2 calibration floor, against Connecticut's
eleven.
"""
import sys, pathlib, time, warnings
import numpy as np, pandas as pd, geopandas as gpd, requests
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import INTERIM, START_DATE, END_DATE, FLOOD_API, GLOFAS_RES

BATCH = 40
END = END_DATE or (pd.Timestamp.today() - pd.Timedelta(days=4)).strftime("%Y-%m-%d")


def fetch(lats, lons, tries=3):
    for a in range(tries):
        try:
            r = requests.get(FLOOD_API, params=dict(
                latitude=",".join(f"{v:.4f}" for v in lats),
                longitude=",".join(f"{v:.4f}" for v in lons),
                daily="river_discharge", start_date=START_DATE, end_date=END),
                timeout=300)
            r.raise_for_status()
            j = r.json()
            return j if isinstance(j, list) else [j]
        except Exception as e:
            if a == tries - 1:
                print(f"    ! {e}"); return []
            time.sleep(4 * (a + 1))


if __name__ == "__main__":
    riv = gpd.read_file(INTERIM / "bihar_network.gpkg", layer="rivers")
    pt = riv.geometry.interpolate(1.0, normalized=True)      # downstream end
    ix = np.round(pt.x.values / GLOFAS_RES).astype(int)
    iy = np.round(pt.y.values / GLOFAS_RES).astype(int)
    key = ix.astype(np.int64) * 100000 + iy
    uniq, inv = np.unique(key, return_inverse=True)
    ux = (uniq // 100000) * GLOFAS_RES
    uy = (uniq % 100000) * GLOFAS_RES
    print(f"[glofas] {len(riv):,} reaches -> {len(uniq):,} cells | "
          f"{START_DATE} .. {END}")

    cols, dates = [], None
    t0 = time.time()
    for i in range(0, len(uniq), BATCH):
        res = fetch(uy[i:i+BATCH], ux[i:i+BATCH])
        if not res:
            cols.extend([None] * len(uy[i:i+BATCH])); continue
        for rec in res:
            d = rec.get("daily", {})
            if dates is None and d.get("time"):
                dates = pd.to_datetime(d["time"])
            q = d.get("river_discharge")
            cols.append(np.array(q, dtype="float32") if q else None)
        if (i // BATCH) % 10 == 0:
            el = time.time() - t0
            print(f"  {i+len(res):5d}/{len(uniq)}  [{el/60:.1f} min, "
                  f"~{el/max(i+1,1)*(len(uniq)-i)/60:.0f} min left]", flush=True)
        time.sleep(0.2)

    T = len(dates)
    Q = np.full((T, len(uniq)), np.nan, dtype="float32")
    for j, c in enumerate(cols[:len(uniq)]):
        if c is not None and len(c) == T:
            Q[:, j] = c
    np.save(INTERIM / "glofas_cells.npy", Q)
    np.save(INTERIM / "glofas_reach_cell.npy", inv.astype(np.int32))
    np.save(INTERIM / "glofas_cell_xy.npy", np.c_[ux, uy])
    pd.Series(dates, name="date").to_frame().to_parquet(
        INTERIM / "glofas_dates.parquet", index=False)
    ok = np.isfinite(Q).all(axis=0).sum()
    print(f"[glofas] {T} days x {len(uniq):,} cells | {ok:,} complete "
          f"({100*ok/len(uniq):.0f}%) | median {np.nanmedian(Q):,.1f} m3/s "
          f"| max {np.nanmax(Q):,.0f}")
