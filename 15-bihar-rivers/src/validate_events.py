"""Score each colour / readout metric against the 26 gauges' official thresholds.

Recreates the event-skill test behind gauge_event_skill.csv (its script was not
saved) and extends it to the Nov 2026 metrics.

Per station (reach matched as in ingest_gauges.py), AUC = the chance a day the
gauge was at/above its WARNING (or SEVERE) level ranks above a day it was not:
  q        raw modelled discharge
  pct      all-days percentile vs the baseline  (identical AUC to q by construction;
           printed as a check)
  season   day-of-year percentile vs the baseline
  q_q2     discharge / 2-year flood             (also monotonic in q -> same AUC)
So the station-level question is really q vs season. The statewide question is
which single Bihar number tracks how many gauges are in warning on a day:
  flood_len   % of river length >= Q2  (length-weighted, reaches >= 500 km2)
  p90_len     % of river length >= 90th percentile
  mean_pct    old readout: unweighted mean percentile over in-Bihar reaches
scored by Spearman rho against the share of reporting gauges at/above warning,
over days with >= 10 stations reporting.

    python3 src/validate_events.py [--suffix _record]
"""
import sys, pathlib, argparse, warnings
import numpy as np, pandas as pd, geopandas as gpd
from scipy.stats import rankdata, spearmanr
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent))
from config import PROCESSED
from ingest_gauges import load, match_stations


def auc(score, label):
    label = np.asarray(label, bool)
    n1, n0 = label.sum(), (~label).sum()
    if n1 < 5 or n0 < 5:
        return np.nan
    r = rankdata(score)
    return (r[label].sum() - n1 * (n1 + 1) / 2) / (n1 * n0)


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--suffix", default="")
    sfx = ap.parse_args().suffix

    net = gpd.read_file(PROCESSED / "reaches.gpkg", layer="rivers").reset_index(drop=True)
    Q = np.load(PROCESSED / "flow_matrix.npy")
    P = np.load(PROCESSED / f"percentile_matrix{sfx}.npy")
    S = np.load(PROCESSED / f"season_pct_matrix{sfx}.npy")
    Q2 = np.load(PROCESSED / f"flood_2yr{sfx}.npy")
    dates = pd.DatetimeIndex(pd.read_parquet(PROCESSED / "dates.parquet").date)
    st, d = load()
    st = match_stations(st, net)

    rows = []
    for _, s in st.dropna(subset=["reach"]).iterrows():
        i = int(s.reach)
        obs = d[d.stationid == s.stationid].set_index("date").sort_index()
        ix = dates.get_indexer(obs.index)
        keep = ix >= 0
        obs, ix = obs[keep], ix[keep]
        if len(obs) < 60:
            continue
        warn = obs["warning"].to_numpy().astype(bool) | obs["severe"].to_numpy().astype(bool)
        sev = obs["severe"].to_numpy().astype(bool)
        m = dict(q=Q[ix, i], pct=P[ix, i], season=S[ix, i],
                 q_q2=Q[ix, i] / max(Q2[i], 1e-6))
        r = dict(stationid=s.stationid, upland=s.upland, n=len(obs),
                 n_warn=int(warn.sum()), n_sev=int(sev.sum()),
                 days_above_q2=int((m["q_q2"] >= 1).sum()))
        for k, v in m.items():
            r[f"auc_warn_{k}"] = auc(v, warn)
            r[f"auc_sev_{k}"] = auc(v, sev)
        # does "above the 2-year flood" coincide with the gauge's own warning?
        a, b = m["q_q2"] >= 1, warn
        r["q2_hit_rate"] = (a & b).sum() / max(b.sum(), 1)          # warn days flagged
        r["q2_false_rate"] = (a & ~b).sum() / max(a.sum(), 1)       # flags w/o warning
        rows.append(r)
    v = pd.DataFrame(rows)

    # statewide: share of reporting gauges in warning vs each Bihar index
    inb = net.IN_BIHAR.to_numpy() == 1
    big = inb & (net.UPLAND_SKM.to_numpy() >= 500)
    L = net.LENGTH_KM.to_numpy(dtype=float)
    w = L[big] / L[big].sum()
    idx = pd.DataFrame(dict(
        flood_len=((Q[:, big] >= Q2[big]) * w).sum(1) * 100,
        p90_len=((P[:, big] >= 0.9) * w).sum(1) * 100,
        mean_pct=P[:, inb].mean(1) * 100), index=dates)
    g = d.assign(w=(d.warning.astype(bool) | d.severe.astype(bool)))
    day = g.groupby("date").agg(n=("w", "size"), nw=("w", "sum"))
    day = day[day.n >= 10]
    day["share"] = day.nw / day.n
    j = idx.join(day, how="inner")

    print(f"[val] {len(v)} stations, {int(v.n_warn.sum()):,} warning and "
          f"{int(v.n_sev.sum()):,} severe station-days  (baseline files '{sfx or 'default'}')")
    print("\n  station AUC (median, n stations, # above 0.7)")
    for k in ["q", "pct", "season", "q_q2"]:
        for t in ["warn", "sev"]:
            c = v[f"auc_{t}_{k}"].dropna()
            print(f"   {k:7s} -> {t:4s}: {c.median():.3f}  (n={len(c)}, >0.7: {(c > 0.7).sum()})")
    print(f"\n  above 2-yr flood vs gauge warning (median over stations): "
          f"catches {v.q2_hit_rate.median():.0%} of warning days; "
          f"{v.q2_false_rate.median():.0%} of flagged days had no warning")
    print(f"\n  statewide index vs share of gauges in warning ({len(j)} days, >=10 reporting)")
    out = []
    for k in ["flood_len", "p90_len", "mean_pct"]:
        rho = spearmanr(j[k], j.share)[0]
        out.append(dict(index=k, spearman=rho, days=len(j)))
        print(f"   {k:10s} rho = {rho:.3f}")
    v.to_csv(PROCESSED / f"metric_validation{sfx}.csv", index=False)
    pd.DataFrame(out).to_csv(PROCESSED / f"index_validation{sfx}.csv", index=False)
