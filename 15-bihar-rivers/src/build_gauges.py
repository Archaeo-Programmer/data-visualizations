"""Gauge stations as a map layer: position, id, thresholds, and daily level.

The validation used these 26 stations as analysis only. This puts them on the
map so a particular date can be read directly: where each gauge sits, what it
measured that day, and whether it was above its warning or severe level.

Observations cover monsoon months (Jun-Oct) 2022-2025 while the animation runs
2022-2026, so most frames have no reading for most stations. That is carried
through honestly as a null rather than interpolated across a nine-month gap.
"""
import sys, pathlib, warnings
import numpy as np, pandas as pd, geopandas as gpd
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import PROCESSED, INTERIM

GAUGES = pathlib.Path(__file__).resolve().parent.parent / "data/raw/user_gauges"

if __name__ == "__main__":
    st = gpd.read_file(GAUGES / "stations/stations.shp").rename(columns={
        "warningLev": "warn", "dangerLeve": "danger", "extremeDan": "extreme"})
    d = pd.read_stata(GAUGES / "daily_waterlevel.dta")
    d["date"] = pd.to_datetime(d["date"])
    dates = pd.DatetimeIndex(pd.read_parquet(PROCESSED / "dates.parquet").date)

    # align each station's daily maxima onto the animation's date axis
    lev = {}
    for sid, g in d.groupby("stationid"):
        s = g.set_index("date").water_level.sort_index()
        s = s[~s.index.duplicated()]
        lev[sid] = s.reindex(dates)

    recs = []
    for _, r in st.iterrows():
        sid = r.stationid
        s = lev.get(sid)
        vals = ([None if not np.isfinite(v) else round(float(v), 2)
                 for v in s.to_numpy()] if s is not None
                else [None] * len(dates))
        n_obs = int(sum(v is not None for v in vals))
        recs.append(dict(id=str(sid), lon=float(r.geometry.x), lat=float(r.geometry.y),
                         warn=float(r.warn), danger=float(r.danger),
                         extreme=float(r.extreme), n=n_obs, level=vals))
    out = dict(stations=recs, dates=[x.strftime("%Y-%m-%d") for x in dates])
    np.save(PROCESSED / "gauges.npy", np.array([out], dtype=object),
            allow_pickle=True)
    tot = sum(r["n"] for r in recs)
    print(f"[gauges] {len(recs)} stations | {tot:,} station-days land on the "
          f"{len(dates)}-day axis")
    print(f"[gauges] coverage per station: median {int(np.median([r['n'] for r in recs]))} "
          f"of {len(dates)} frames (monsoon months only)")
    ex = recs[0]
    print(f"[gauges] example {ex['id']}: warn {ex['warn']:.2f} m, "
          f"danger {ex['danger']:.2f}, extreme {ex['extreme']:.2f}")
    # how often is anything in flood?
    anyw = 0
    for i in range(len(dates)):
        for r in recs:
            v = r["level"][i]
            if v is not None and v >= r["warn"]:
                anyw += 1; break
    print(f"[gauges] {anyw} of {len(dates)} frames have at least one station "
          f"at or above its warning level")
