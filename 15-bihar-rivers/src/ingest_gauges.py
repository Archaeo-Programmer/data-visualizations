"""Bihar water-level gauges: ingest, match to reaches, and validate GloFAS.

This is the first ground truth in the pipeline. Every ribbon so far comes from
GloFAS, an uncalibrated global model, checked against nothing.

The data is STAGE (metres), not discharge, so it cannot be compared to modelled
m3/s directly. But stage and discharge are monotonically related at a station,
so rank correlation is the right test, and the official warning and severe
thresholds let us ask the question that actually matters for this map: when the
gauge says a river is in flood, does the model say so too?
"""
import sys, pathlib, warnings
import numpy as np, pandas as pd, geopandas as gpd
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import INTERIM, PROCESSED, CRS_BIHAR

GAUGES = pathlib.Path(__file__).resolve().parent.parent / "data/raw/user_gauges"
MATCH_RADIUS_M = 6000


def load():
    st = gpd.read_file(GAUGES / "stations/stations.shp").rename(columns={
        "warningLev": "warning_m", "dangerLeve": "danger_m",
        "extremeDan": "extreme_m"})
    d = pd.read_stata(GAUGES / "daily_waterlevel.dta")
    d["date"] = pd.to_datetime(d["date"])
    d = d[["stationid", "date", "water_level", "warning_threshold",
           "severe_threshold", "warning", "severe"]].dropna(subset=["water_level"])
    return st, d


def match_stations(st, net):
    """Nearest reach, preferring the larger river when several are close."""
    s = st.to_crs(CRS_BIHAR)
    n = net.to_crs(CRS_BIHAR).reset_index(drop=True)
    sidx = n.sindex
    out = []
    for _, r in s.iterrows():
        cand = list(sidx.query(r.geometry.buffer(MATCH_RADIUS_M), predicate="intersects"))
        if not cand:
            out.append((np.nan, np.nan, np.nan)); continue
        sub = n.iloc[cand]
        dist = sub.geometry.distance(r.geometry).to_numpy()
        up = sub.UPLAND_SKM.to_numpy()
        # distance in km traded off against river size; gauges sit on real rivers
        score = dist / MATCH_RADIUS_M - 0.35 * np.log10(np.maximum(up, 1))
        b = int(np.argmin(score))
        out.append((int(sub.index[b]), float(dist[b]), float(up[b])))
    st = st.copy()
    st["reach"] = [o[0] for o in out]
    st["dist_m"] = [o[1] for o in out]
    st["upland"] = [o[2] for o in out]
    return st


if __name__ == "__main__":
    st, d = load()
    net = gpd.read_file(PROCESSED / "reaches.gpkg", layer="rivers").reset_index(drop=True)
    Q = np.load(PROCESSED / "flow_matrix.npy")
    A = np.load(PROCESSED / "anomaly_matrix.npy") if (PROCESSED/"anomaly_matrix.npy").exists() else None
    dates = pd.DatetimeIndex(pd.read_parquet(PROCESSED / "dates.parquet").date)
    st = match_stations(st, net)
    print(f"[gauge] {len(st)} stations | matched {int(st.reach.notna().sum())} "
          f"| median offset {st.dist_m.median():,.0f} m")
    print(f"[gauge] matched river size: median upland {st.upland.median():,.0f} km2")

    rows = []
    for _, s in st.dropna(subset=["reach"]).iterrows():
        i = int(s.reach)
        obs = d[d.stationid == s.stationid].set_index("date").sort_index()
        if len(obs) < 60:
            continue
        mod = pd.Series(Q[:, i], index=dates).reindex(obs.index)
        ok = mod.notna() & obs.water_level.notna()
        if ok.sum() < 60:
            continue
        o, m = obs.water_level[ok].to_numpy(), mod[ok].to_numpy()
        rho = pd.Series(o).corr(pd.Series(m), method="spearman")
        # does the model rise when the gauge crosses its warning level?
        warn = obs["warning"][ok].to_numpy().astype(bool)
        skill = np.nan
        if warn.sum() >= 5 and (~warn).sum() >= 5:
            skill = (np.median(m[warn]) / max(np.median(m[~warn]), 1e-9))
        rows.append(dict(stationid=s.stationid, upland=s.upland,
                         dist_m=s.dist_m, n=int(ok.sum()), spearman=rho,
                         warn_days=int(warn.sum()), flood_ratio=skill))
    v = pd.DataFrame(rows).sort_values("spearman", ascending=False)
    v.to_csv(PROCESSED / "gauge_validation.csv", index=False)
    print(f"\n[gauge] rank correlation of modelled discharge vs observed stage")
    print(f"  median Spearman rho {v.spearman.median():.3f} across {len(v)} stations")
    print(f"  rho > 0.5 at {int((v.spearman>0.5).sum())}/{len(v)}, "
          f"> 0.7 at {int((v.spearman>0.7).sum())}/{len(v)}")
    f = v.flood_ratio.dropna()
    if len(f):
        print(f"  on days the gauge exceeds its warning level, modelled flow is "
              f"{f.median():.2f}x its non-warning median (n={len(f)} stations)")
    print("\n  best / worst:")
    print(v.head(4)[["stationid","upland","dist_m","n","spearman","flood_ratio"]]
          .to_string(index=False, float_format=lambda x: f"{x:.2f}"))
    print(v.tail(3)[["stationid","upland","dist_m","n","spearman","flood_ratio"]]
          .to_string(index=False, float_format=lambda x: f"{x:.2f}"))
