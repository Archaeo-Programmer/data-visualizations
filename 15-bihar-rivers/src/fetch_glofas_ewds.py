"""GloFAS v4 baseline (1991-2020 WMO normal) from the Copernicus EWDS.

Open-Meteo's GloFAS archive starts in 1997 and its free tier allows ~160
30-year cells a day, so the baseline comes from the official archive instead:
the Copernicus Early Warning Data Store, dataset `cems-glofas-historical`.

  * system_version MUST be version_4_0. EWDS now defaults to version_5_0, but
    the 2022-2026 display series came from Open-Meteo's
    glofas_v4_consolidated; mixing model versions would put a step change at
    the seam.
  * One request per year for the Bihar box only (server-side subset), netCDF.
  * Then `--extract` pulls the 1,658 matched cells out of the yearly files.

Credentials: ~/.cdsapirc with
    url: https://ewds.climate.copernicus.eu/api
    key: <personal access token>
and the GloFAS licence accepted on the dataset's download page.

Matching EWDS to the Open-Meteo cells (measured on the 2022 overlap):
  * TIME: EWDS stamps each daily mean at the END of its 24 h window
    (2022 file runs 2022-01-02 .. 2023-01-01); Open-Meteo stamps the start.
    EWDS dates are shifted back one day.
  * SPACE: glofas_cell_xy.npy holds the points we QUERIED Open-Meteo with, not
    grid centres, and its snapping is not a constant offset (0.025 or 0.075
    deg east, either way north-south). So each cell is matched EMPIRICALLY: of
    the EWDS cells within +/-3 grid steps, take the one whose 2022 series best
    reproduces the Open-Meteo 2022 series. On the large rivers the best match
    agrees to a median 0.1 % per day, i.e. the same model output.

    python3 src/fetch_glofas_ewds.py              # download 1991-2022
    python3 src/fetch_glofas_ewds.py --extract    # -> glofas_baseline_cells.npy
"""
import sys, pathlib, argparse, time, warnings
import numpy as np, pandas as pd
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import RAW, INTERIM, BIHAR_BBOX

YEARS = list(range(1991, 2021))        # WMO 1991-2020 standard normal
CHECK_YEAR = 2022                      # overlap with the Open-Meteo series
DEST = RAW / "glofas_ewds"
DEST.mkdir(parents=True, exist_ok=True)
PAD = 0.1
W, S, E, N = BIHAR_BBOX
AREA = [round(N + PAD, 2), round(W - PAD, 2), round(S - PAD, 2), round(E + PAD, 2)]  # N, W, S, E


def download():
    import cdsapi
    c = cdsapi.Client()
    for y in [CHECK_YEAR] + YEARS:          # overlap year first: validates the mapping early
        f = DEST / f"glofas_v4_{y}.nc"
        if f.exists() and f.stat().st_size > 1e5:
            continue
        req = dict(system_version=["version_4_0"], hydrological_model=["lisflood"],
                   product_type=["consolidated"], timespan=["time_mean"],
                   variable=["average_river_discharge_in_the_last_24_hours"],
                   year=[str(y)], month=[f"{m:02d}" for m in range(1, 13)],
                   day=[f"{d:02d}" for d in range(1, 32)],
                   data_format="netcdf", download_format="unarchived", area=AREA)
        t0 = time.time()
        c.retrieve("cems-glofas-historical", req, str(f) + ".part")
        pathlib.Path(str(f) + ".part").rename(f)
        print(f"[ewds] {y}: {f.stat().st_size/1e6:.1f} MB in {time.time()-t0:.0f}s", flush=True)


def open_year(y):
    import xarray as xr
    ds = xr.open_dataset(DEST / f"glofas_v4_{y}.nc")
    v = [k for k in ds.data_vars if ds[k].ndim == 3][0]
    da = ds[v]
    tdim = [d for d in da.dims if d not in ("latitude", "longitude", "lat", "lon")][0]
    lat = "latitude" if "latitude" in da.dims else "lat"
    lon = "longitude" if "longitude" in da.dims else "lon"
    return da.rename({tdim: "time", lat: "lat", lon: "lon"})


def extract():
    xy = np.load(INTERIM / "glofas_cell_xy.npy")
    cells = np.unique(np.load(INTERIM / "glofas_reach_cell_matched.npy"))
    om = np.load(INTERIM / "glofas_cells.npy")
    od = pd.DatetimeIndex(pd.read_parquet(INTERIM / "glofas_dates.parquet").date)

    def load(y):
        da = open_year(y)
        t = pd.DatetimeIndex(da.time.values).normalize() - pd.Timedelta(days=1)
        return da.values.astype("float32"), t, da.lat.values, da.lon.values

    # 1. match every needed cell on the overlap year
    arr, t, lats, lons = load(CHECK_YEAR)
    common = od.intersection(t)
    A = om[od.get_indexer(common)]                      # Open-Meteo, days x cells
    E = arr[t.get_indexer(common)]                      # EWDS, days x lat x lon
    pick_i = np.zeros(len(cells), int); pick_j = np.zeros(len(cells), int)
    fit = np.full(len(cells), np.nan)
    for k, c in enumerate(cells):
        i0 = np.abs(lats - xy[c, 1]).argmin(); j0 = np.abs(lons - xy[c, 0]).argmin()
        a = A[:, c]
        best = (np.inf, i0, j0)
        if np.isfinite(a).all():
            for i in range(max(i0 - 3, 0), min(i0 + 4, len(lats))):
                for j in range(max(j0 - 3, 0), min(j0 + 4, len(lons))):
                    rel = np.median(np.abs(a - E[:, i, j]) / np.maximum(np.abs(a), 1.0))
                    if rel < best[0]:
                        best = (rel, i, j)
        fit[k], pick_i[k], pick_j[k] = best
    good = np.isfinite(fit)
    print(f"[ewds] {CHECK_YEAR} overlap, {len(common)} days: matched {good.sum():,} of "
          f"{len(cells):,} cells by series (others have no Open-Meteo 2022 data -> nearest)")
    print(f"[ewds] per-cell median relative difference: median {np.median(fit[good]):.4f}, "
          f"95th pct {np.percentile(fit[good], 95):.4f}, worst {fit[good].max():.3f}")
    print(f"[ewds] cells matching within 1%: {(fit[good] < 0.01).mean():.1%}; within 5%: "
          f"{(fit[good] < 0.05).mean():.1%}")
    np.save(INTERIM / "glofas_ewds_match.npy", np.c_[cells, pick_i, pick_j, fit])

    # 2. the baseline years
    out, dates = [], []
    for y in YEARS:
        arr, t, _, _ = load(y)
        keep = t.year == y
        out.append(arr[keep][:, pick_i, pick_j]); dates.append(t[keep])
    Q = np.vstack(out); dates = dates[0].append(dates[1:])
    full = np.full((len(dates), len(xy)), np.nan, dtype="float32")
    full[:, cells] = Q
    np.save(INTERIM / "glofas_baseline_cells.npy", full)
    pd.Series(dates, name="date").to_frame().to_parquet(
        INTERIM / "glofas_baseline_dates.parquet", index=False)
    comp = np.isfinite(Q).all(axis=0)
    print(f"[ewds] baseline {dates[0]:%Y-%m-%d}..{dates[-1]:%Y-%m-%d}: {len(dates):,} days x "
          f"{len(cells):,} cells, {comp.sum():,} complete ({100*comp.mean():.0f}%)")


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--extract", action="store_true")
    extract() if ap.parse_args().extract else download()
