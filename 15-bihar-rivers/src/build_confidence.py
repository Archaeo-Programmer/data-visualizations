"""Per-reach confidence, fitted from the 26 gauges.

The Connecticut map carried a real uncertainty band: sigma measured as the
spread of log(model/observed) at held-out gages. That cannot be reproduced here
-- the Bihar gauges record stage, not discharge, so there is no error magnitude
in m3/s to spread.

What the gauges DO establish is how well the model tracks each river, as a rank
correlation, and that skill varies systematically with river size
(corr(log area, rho) = +0.76). So this ships a CONFIDENCE field rather than an
error bar: the expected Spearman rho for a reach of that size, from a fit over
the 26 stations, clamped to the range the gauges actually cover. It says which
ribbons are well constrained, not how wrong any of them is.
"""
import sys, pathlib, warnings
import numpy as np, pandas as pd, geopandas as gpd
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import PROCESSED

if __name__ == "__main__":
    v = pd.read_csv(PROCESSED / "gauge_validation.csv")
    net = gpd.read_file(PROCESSED / "reaches.gpkg", layer="rivers")
    la = np.log10(np.maximum(v.upland.to_numpy(dtype=float), 1.0))
    rho = v.spearman.to_numpy(dtype=float)
    A = np.c_[np.ones(len(la)), la]
    beta, *_ = np.linalg.lstsq(A, rho, rcond=None)
    pred = A @ beta
    r2 = 1 - ((rho - pred) ** 2).sum() / ((rho - rho.mean()) ** 2).sum()
    print(f"[conf] rho = {beta[0]:+.3f} + {beta[1]:.3f} * log10(area)   R2 {r2:.2f}"
          f"  (n={len(v)} gauges)")

    lo, hi = float(la.min()), float(la.max())
    ra = np.clip(np.log10(np.maximum(net.UPLAND_SKM.to_numpy(dtype=float), 1.0)), lo, hi)
    conf = np.clip(beta[0] + beta[1] * ra, 0.05, 0.99).astype("float32")
    np.save(PROCESSED / "confidence.npy", conf)
    print(f"[conf] gauge area range used for the fit: "
          f"{10**lo:,.0f} - {10**hi:,.0f} km2 (clamped outside)")
    print(f"[conf] per-reach confidence: median {np.median(conf):.2f}, "
          f"range {conf.min():.2f}-{conf.max():.2f}")
    for lab, a0, a1 in [("<1,000 km2", 0, 1e3), ("1k-20k", 1e3, 2e4),
                        ("20k-200k", 2e4, 2e5), (">200,000 km2", 2e5, 1e9)]:
        m = (net.UPLAND_SKM.to_numpy() >= a0) & (net.UPLAND_SKM.to_numpy() < a1)
        if m.sum():
            print(f"    {lab:16s} n={int(m.sum()):5d}  median confidence "
                  f"{np.median(conf[m]):.2f}")
