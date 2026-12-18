"""Flow percentiles against a 30-year baseline, plus each reach's 2-year flood.

This replaces a step that was run ad hoc and never saved. The original
percentile_matrix.npy is reproduced exactly by `--legacy`:

    P = argsort(argsort(Q, axis=0), axis=0) / (n - 1)      # numpy quicksort

i.e. each day's rank within that reach's own 2022-2026 record. Two problems,
both fixed by the default mode:
  1. A 4.7-year record is too short to say what "high" means: the 99th
     percentile was simply the top ~17 days since 2022, and the 2024 flood
     was part of the reference it was judged against.
  2. Ties were broken arbitrarily by the unstable sort, so identical flows on
     different days got different percentiles (a stream's zero-flow days were
     scattered between the 0th and 16th).

Default mode
------------
Baseline = the WMO 1991-2020 standard normal: 30 years of GloFAS v4
consolidated reanalysis from the Copernicus EWDS (fetch_glofas_ewds.py). The
cells are carried onto reaches with the same network fill as build_flows_v2.py,
so baseline and display series are built identically. The baseline does NOT
include the 2022-2026 display years, so a flood is never part of the yardstick
it is measured against, and values beyond anything in 1991-2020 read as ~100th.

Outputs (display period 2022-01-01 .. 2026-08-28, rows of flow_matrix.npy):
  percentile_matrix.npy   all-days percentile: today's flow against every day
                          of 1991-2020. Answers "how high is this river?"
  season_pct_matrix.npy   day-of-year percentile: against the same +/-7 days of
                          the year in all 30 years (~450 values, the USGS
                          WaterWatch convention). Answers "how unusual for the
                          time of year?"
  flood_2yr.npy           Q2 per reach, the median of the 30 annual maxima =
                          the flow reached or exceeded in half of all years. A
                          standard proxy for bankfull discharge (recurrence
                          ~1.5-2.5 yr; Uhlemann et al. 2010 use the same idea).
  percentile_matrix_2022_2026.npy   the legacy matrix, kept for comparison.

Percentiles use the Weibull plotting position with tied values given their
mean rank: p = (n_below + (n_equal + 1) / 2) / (n + 1), so p is never exactly
0 or 1 and identical flows always get identical percentiles.
"""
import sys, pathlib, argparse, warnings
import numpy as np, pandas as pd, geopandas as gpd
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from config import INTERIM, PROCESSED
from build_flows_v2 import fill_along_network

SEASON_HALF = 7          # +/- days pooled for the day-of-year percentile


def legacy(Q):
    n = len(Q)
    return (np.argsort(np.argsort(Q, axis=0), axis=0) / (n - 1)).astype("float32")


def weibull(sample_sorted, x):
    """Percentile of each x[t, j] within sample_sorted[:, j] (sorted along 0)."""
    n = sample_sorted.shape[0]
    out = np.empty(x.shape, dtype="float32")
    for j in range(x.shape[1]):
        s = sample_sorted[:, j]
        lo = np.searchsorted(s, x[:, j], side="left")
        hi = np.searchsorted(s, x[:, j], side="right")
        out[:, j] = (lo + (hi - lo + 1) / 2) / (n + 1)
    return out


def baseline_reaches(net):
    """Baseline reach discharge, built exactly as build_flows_v2 builds 2022+."""
    Qc = np.load(INTERIM / "glofas_baseline_cells.npy")
    cell_of = np.load(INTERIM / "glofas_reach_cell_matched.npy")
    ok_cell = np.isfinite(Qc).all(axis=0)
    Q = Qc[:, cell_of].astype("float32").copy()
    have = ok_cell[cell_of].copy()
    Q, filled = fill_along_network(net, Q, have)
    Q[:, ~filled] = 0.0
    return np.nan_to_num(Q, nan=0.0, posinf=0.0, neginf=0.0), have, filled


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--legacy", action="store_true",
                    help="only rebuild the original 2022-2026 rank matrix")
    ap.add_argument("--record-only", action="store_true",
                    help="new method (ties, seasonal pct, Q2) but baseline = "
                         "2022-2026 only; for comparison and for testing "
                         "before the baseline download exists")
    a = ap.parse_args()

    Q = np.load(PROCESSED / "flow_matrix.npy")
    dates = pd.DatetimeIndex(pd.read_parquet(PROCESSED / "dates.parquet").date)
    old = legacy(Q)
    np.save(PROCESSED / "percentile_matrix_2022_2026.npy", old)
    if a.legacy:
        np.save(PROCESSED / "percentile_matrix.npy", old)
        print(f"[pct] legacy rank matrix {old.shape} written"); sys.exit()

    net = gpd.read_file(PROCESSED / "reaches.gpkg", layer="rivers").reset_index(drop=True)
    if a.record_only:
        B = np.zeros((0, Q.shape[1]), dtype="float32")
        bdates = pd.DatetimeIndex([])
        print("[pct] RECORD-ONLY: baseline is 2022-2026 itself")
    else:
        B, have, filled = baseline_reaches(net)
        bdates = pd.DatetimeIndex(pd.read_parquet(INTERIM / "glofas_baseline_dates.parquet").date)
        print(f"[pct] baseline {bdates[0]:%Y-%m-%d}..{bdates[-1]:%Y-%m-%d}: "
              f"{have.sum():,} reaches direct, {filled.sum():,} after network fill")

    j = int(np.argmax(np.median(Q, axis=0)))                 # the Ganges
    if a.record_only:
        F, fd = Q, dates
    else:
        F, fd = B, bdates                                    # 1991-2020 only
        print(f"[pct] Ganges median: baseline {np.median(B[:, j]):,.0f} vs "
              f"2022-26 {np.median(Q[:, j]):,.0f} m3/s")
    yrs = (fd[-1] - fd[0]).days / 365.25
    tag = "_record" if a.record_only else ""
    print(f"[pct] full baseline {len(fd):,} days ({yrs:.1f} years)")

    # 1. all-days percentile
    P = weibull(np.sort(F, axis=0), Q)

    # 2. day-of-year percentile, +/- SEASON_HALF days pooled over all years
    fdoy = np.minimum(fd.dayofyear.to_numpy(), 365)   # fold 31 Dec of leap years
    ddoy = np.minimum(dates.dayofyear.to_numpy(), 365)
    S = np.empty_like(P)
    nwin = []
    for d in np.unique(ddoy):
        off = np.abs(((fdoy - d + 182) % 365) - 182)
        win = np.sort(F[off <= SEASON_HALF], axis=0)
        rows = np.where(ddoy == d)[0]
        S[rows] = weibull(win, Q[rows])
        nwin.append(len(win))
    print(f"[pct] season window +/-{SEASON_HALF} d: ~{int(np.median(nwin))} values per day of year")

    # 3. two-year flood: median annual maximum over complete calendar years
    yr = fd.year.to_numpy()
    full_years = [y for y in np.unique(yr) if (yr == y).sum() >= 365]
    amax = np.stack([F[yr == y].max(axis=0) for y in full_years])
    Q2 = np.median(amax, axis=0).astype("float32")
    print(f"[pct] Q2 from {len(full_years)} complete years "
          f"({full_years[0]}-{full_years[-1]}); Ganges Q2 {Q2[j]:,.0f} m3/s")

    np.save(PROCESSED / f"percentile_matrix{tag}.npy", P)
    np.save(PROCESSED / f"season_pct_matrix{tag}.npy", S)
    np.save(PROCESSED / f"flood_2yr{tag}.npy", Q2)

    inb = net.IN_BIHAR.to_numpy() == 1
    big = inb & (net.UPLAND_SKM.to_numpy() >= 500)
    for lab, M in [("all-days", P), ("seasonal", S), ("2022-26 legacy", old)]:
        print(f"   {lab:16s} Bihar median {np.median(M[:, inb]):.2f} | "
              f"share of reach-days >= 0.90: {(M[:, inb] >= 0.9).mean():.3f}")
    above = (Q[:, big] >= Q2[big]).mean()
    print(f"   reach-days at or above Q2 (in Bihar, >=500 km2): {above:.3f}")
    s = pd.Series(P[:, j], index=dates)
    print(f"   Ganges 2024-10-01: all-days {s['2024-10-01']:.3f}, "
          f"seasonal {S[dates.get_loc(pd.Timestamp('2024-10-01')), j]:.3f}, "
          f"legacy {old[dates.get_loc(pd.Timestamp('2024-10-01')), j]:.3f}, "
          f"Q/Q2 {Q[dates.get_loc(pd.Timestamp('2024-10-01')), j] / Q2[j]:.2f}")
