"""Re-fetch GloFAS cells the first pass missed.

Open-Meteo weights a request by locations x days x variables, so 40 locations
over 1,704 days is heavy enough to trip the rate limiter. This refills the
gaps with small batches, generous spacing and exponential backoff on 429.
"""
import sys, pathlib, time, warnings
import numpy as np, pandas as pd, requests
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import INTERIM, START_DATE, FLOOD_API

BATCH, PAUSE = 12, 4.0


def fetch(lats, lons, end, tries=6):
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
            time.sleep(PAUSE * (2 ** a))          # 4, 8, 16, 32, 64 s
    return []


if __name__ == "__main__":
    Q = np.load(INTERIM / "glofas_cells.npy")
    xy = np.load(INTERIM / "glofas_cell_xy.npy")
    dates = pd.DatetimeIndex(pd.read_parquet(INTERIM / "glofas_dates.parquet").date)
    end = dates.max().strftime("%Y-%m-%d")
    miss = np.where(~np.isfinite(Q).all(axis=0))[0]
    print(f"[gaps] {len(miss):,} cells to refill, {len(dates)} days each")

    t0 = time.time(); filled = 0
    for i in range(0, len(miss), BATCH):
        idx = miss[i:i+BATCH]
        res = fetch(xy[idx, 1], xy[idx, 0], end)
        for k, rec in enumerate(res):
            q = rec.get("daily", {}).get("river_discharge")
            if q and len(q) == len(dates) and k < len(idx):
                Q[:, idx[k]] = np.array(q, dtype="float32"); filled += 1
        if (i // BATCH) % 15 == 0:
            el = time.time() - t0
            print(f"  {i+len(idx):5d}/{len(miss)} filled={filled} "
                  f"[{el/60:.1f} min, ~{el/max(i+1,1)*(len(miss)-i)/60:.0f} min left]",
                  flush=True)
            np.save(INTERIM / "glofas_cells.npy", Q)     # checkpoint
        time.sleep(PAUSE)

    np.save(INTERIM / "glofas_cells.npy", Q)
    ok = np.isfinite(Q).all(axis=0)
    print(f"[gaps] refilled {filled:,} | now {ok.sum():,}/{len(ok):,} "
          f"complete ({100*ok.mean():.1f}%)")
