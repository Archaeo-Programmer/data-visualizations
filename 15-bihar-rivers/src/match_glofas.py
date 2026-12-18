"""Match HydroRIVERS reaches to the GloFAS cell that actually holds their river.

The two datasets draw rivers in different places. Sampling GloFAS at a reach's
own coordinates put the Ganges -- 941,650 km2 of drainage -- in a cell holding
2 m3/s while the real mainstem cell (12,747) sat 0.158 degrees away.

An earlier attempt fitted an expected discharge-area relationship and matched
against it. That FAILED: the nearest-cell assignment is too corrupted to fit
on, so the expectation was garbage and the correlation with drainage area got
worse (0.26 -> 0.15). Recorded here so it is not retried.

What works needs no prior at all: on a coarse grid the river cell is a LOCAL
MAXIMUM of the discharge field. Take the highest mean-discharge cell within a
radius that grows with the reach's own size, so a small tributary cannot reach
across and steal the mainstem's cell while a large river can find it.
"""
import sys, pathlib, warnings
import numpy as np, geopandas as gpd
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import INTERIM

R_MIN, R_MAX = 0.05, 0.40      # degrees; swept against corr(log A, log Q)


def search_radius(area_km2):
    f = np.clip((np.log10(np.maximum(area_km2, 1.0)) - 3.0) / 3.0, 0, 1)
    return R_MIN + (R_MAX - R_MIN) * f


if __name__ == "__main__":
    net = gpd.read_file(INTERIM / "bihar_network.gpkg", layer="rivers").reset_index(drop=True)
    Q = np.load(INTERIM / "glofas_cells.npy")
    xy = np.load(INTERIM / "glofas_cell_xy.npy")
    ok = np.isfinite(Q).all(axis=0)
    cok = np.where(ok)[0]
    cxy, cmean = xy[cok], np.nanmean(Q[:, cok], axis=0)
    print(f"[match] {len(net):,} reaches, {len(cok):,} usable GloFAS cells")

    pt = net.geometry.interpolate(1.0, normalized=True)
    rxy = np.c_[pt.x.values, pt.y.values]
    area = np.maximum(net.UPLAND_SKM.to_numpy(dtype=float), 1.0)
    la = np.log10(area)
    R = search_radius(area)

    d = np.sqrt(((rxy[:, None, :] - cxy[None, :, :]) ** 2).sum(-1))
    near = np.argmin(d, axis=1)
    chosen = near.copy()
    for i in range(len(net)):
        cand = np.where(d[i] <= R[i])[0]
        if len(cand):
            chosen[i] = cand[int(np.argmax(cmean[cand]))]

    np.save(INTERIM / "glofas_reach_cell_matched.npy", cok[chosen].astype(np.int32))
    r0 = np.corrcoef(la, np.log10(np.maximum(cmean[near], 1e-6)))[0, 1]
    r1 = np.corrcoef(la, np.log10(np.maximum(cmean[chosen], 1e-6)))[0, 1]
    print(f"[match] corr(log area, log mean Q): nearest {r0:.3f} -> local-max {r1:.3f}")
    print(f"[match] moved {int((chosen != near).sum()):,} reaches")
    # magnitudes are the real check, not correlation
    for lab, lo, hi in [("Ganges (>500k km2)", 5e5, 1e9),
                        ("Kosi/Gandak (50k-200k)", 5e4, 2e5),
                        ("major tributary (5k-20k)", 5e3, 2e4),
                        ("small (500-2k)", 5e2, 2e3)]:
        m = (area >= lo) & (area < hi)
        if m.sum():
            print(f"    {lab:26s} n={int(m.sum()):4d}  median mean Q "
                  f"{np.median(cmean[chosen[m]]):>9,.0f} m3/s")
