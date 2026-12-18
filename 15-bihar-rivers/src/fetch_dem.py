"""Copernicus GLO-90 DEM tiles for Bihar, mosaicked to one grid.

3DEP is US-only, so the global equivalent is Copernicus DEM. The 90 m product
is plenty for a statewide render and is on AWS Open Data with no key, one
COG per 1x1 degree tile.
"""
import sys, pathlib, warnings
import numpy as np, requests, rasterio
from rasterio.merge import merge
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import RAW, INTERIM, TERRAIN_BBOX

BASE = ("https://copernicus-dem-90m.s3.amazonaws.com/"
        "Copernicus_DSM_COG_30_{ns}{lat:02d}_00_{ew}{lon:03d}_00_DEM/"
        "Copernicus_DSM_COG_30_{ns}{lat:02d}_00_{ew}{lon:03d}_00_DEM.tif")
TILES = RAW / "cop90"; TILES.mkdir(parents=True, exist_ok=True)

if __name__ == "__main__":
    minx, miny, maxx, maxy = TERRAIN_BBOX
    paths = []
    for lat in range(int(np.floor(miny)), int(np.ceil(maxy))):
        for lon in range(int(np.floor(minx)), int(np.ceil(maxx))):
            u = BASE.format(ns="N" if lat >= 0 else "S", lat=abs(lat),
                            ew="E" if lon >= 0 else "W", lon=abs(lon))
            p = TILES / u.rsplit("/", 1)[-1]
            if not p.exists():
                r = requests.get(u, timeout=600)
                if r.status_code != 200:
                    print(f"  miss N{lat} E{lon} ({r.status_code})"); continue
                p.write_bytes(r.content)
            paths.append(p)
    print(f"[dem] {len(paths)} tiles")

    srcs = [rasterio.open(p) for p in paths]
    mosaic, tf = merge(srcs, bounds=TERRAIN_BBOX)
    z = mosaic[0].astype("float32")
    z[z < -400] = np.nan
    np.save(INTERIM / "bihar_dem.npy", z)
    np.save(INTERIM / "bihar_dem_bounds.npy", np.array(TERRAIN_BBOX, dtype="float64"))
    print(f"[dem] {z.shape[1]}x{z.shape[0]} | elevation "
          f"{np.nanmin(z):.0f} to {np.nanmax(z):.0f} m")
    print(f"[dem] {100*np.isfinite(z).mean():.0f}% valid")
