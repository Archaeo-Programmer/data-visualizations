"""Terrain for Bihar and the Himalayan front that feeds it.

Connecticut had 730 m of relief over 170 km and needed ~17x linear
exaggeration. Bihar is the opposite problem in both directions at once: the
plains hold roughly 40-150 m across the whole state, while the DEM reaches
8,726 m in Nepal a short distance north. Linear exaggeration cannot serve
both -- tune it for the plains and the Himalaya leaves the frame; tune it for
the Himalaya and Bihar is a flat sheet.

So height is a POWER LAW in elevation, z^EXP. That expands the first hundred
metres, where all of Bihar's structure lives, and compresses the top of the
range, so the mountain wall still reads as a wall without erasing the plain
it drains onto. Which is the whole point: Bihar floods because a very large
amount of water falls a very long way and then has nowhere to go.
"""
import sys, pathlib, warnings
import numpy as np, geopandas as gpd, rasterio
from rasterio import features
from rasterio.transform import from_bounds
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import INTERIM, PROCESSED, CRS_WGS84

DOWNSAMPLE = 6       # DEM is ~90 m; mesh at ~540 m over a 5.2 x 4.8 deg area
NODATA = 255
Z_EXP = 0.45         # elevation -> display height exponent

if __name__ == "__main__":
    z = np.load(INTERIM / "bihar_dem.npy")[::DOWNSAMPLE, ::DOWNSAMPLE]
    bnds = np.load(INTERIM / "bihar_dem_bounds.npy")
    h, w = z.shape
    transform = from_bounds(*bnds, w, h)
    print(f"[terrain] mesh {w}x{h} = {w*h:,} vertices")

    state = gpd.read_file(INTERIM / "bihar_boundary.gpkg", layer="state").to_crs(CRS_WGS84)
    # Level 6 rather than 5: level 5 gives only six units across the state,
    # too coarse to read as distinct watersheds.
    raw = pathlib.Path(INTERIM).parent / "raw" / "hybas_as"
    lev6 = next(raw.rglob("hybas_as_lev06_v1c.shp"))
    bb = tuple(float(v) for v in state.total_bounds)
    basins = gpd.read_file(lev6, bbox=bb).to_crs(CRS_WGS84)
    basins = basins[basins.intersects(state.geometry.union_all())].reset_index(drop=True)

    bid = features.rasterize(((g, i) for i, g in enumerate(basins.geometry)),
                             out_shape=(h, w), transform=transform, fill=NODATA,
                             dtype="uint8", all_touched=True)
    inside = features.rasterize([(state.geometry.union_all(), 1)],
                                out_shape=(h, w), transform=transform, fill=0,
                                dtype="uint8", all_touched=True)

    zf = np.where(np.isfinite(z), z, 0.0).astype("float32")
    zmin, zmax = float(np.nanmin(z)), float(np.nanmax(z))
    q = np.clip((zf - zmin) / max(zmax - zmin, 1e-6) * 65535, 0, 65535)

    np.save(PROCESSED / "terrain_elev.npy", q.astype("uint16"))
    np.save(PROCESSED / "terrain_basin.npy", bid)
    np.save(PROCESSED / "terrain_inside.npy", inside)
    np.save(PROCESSED / "terrain_meta.npy",
            np.array([w, h, zmin, zmax, *bnds, Z_EXP], dtype="float64"))
    (PROCESSED / "basin_names.txt").write_text(
        "\n".join(basins.get("HYBAS_ID", basins.index).astype(str).tolist()))

    inb = zf[inside == 1]
    print(f"[terrain] elevation {zmin:.0f} to {zmax:.0f} m overall")
    print(f"[terrain] inside Bihar: {np.percentile(inb,2):.0f} to "
          f"{np.percentile(inb,98):.0f} m (median {np.median(inb):.0f})")
    print(f"[terrain] {100*(inside==1).mean():.0f}% of the grid is Bihar; "
          f"{len(basins)} basins")
    # what the power law buys
    for e in (40, 150, 600, 3000, 8726):
        print(f"    {e:>5.0f} m -> display {e**Z_EXP:6.2f}   "
              f"(linear would be {e/8726*8726**Z_EXP:6.2f})")
