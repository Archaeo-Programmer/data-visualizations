"""HydroRIVERS + HydroBASINS + Bihar boundary.

HydroRIVERS is the global equivalent of NHDPlus and carries what the routing
needs: UPLAND_SKM (upstream drainage), NEXT_DOWN (the downstream reach id),
ORD_STRA (Strahler order) and LENGTH_KM.
"""
import sys, pathlib, zipfile, warnings
import requests, geopandas as gpd, pandas as pd
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import (RAW, INTERIM, BIHAR_BBOX, HYDRORIVERS, GADM_IND,
                    HYDROBASINS, MIN_UPLAND_KM2, CRS_WGS84)


def grab(url, name):
    z = RAW / name
    if not z.exists():
        print(f"  downloading {name}")
        with requests.get(url, stream=True, timeout=1800) as r:
            r.raise_for_status()
            with open(z, "wb") as f:
                for chunk in r.iter_content(1 << 20):
                    f.write(chunk)
    d = RAW / name.replace(".zip", "")
    if not d.exists():
        print(f"  extracting {name}")
        with zipfile.ZipFile(z) as a:
            a.extractall(d)
    return d


if __name__ == "__main__":
    # --- Bihar boundary ---------------------------------------------------
    gd = grab(GADM_IND, "gadm_IND_1.json.zip")
    src = next(gd.rglob("*.json"))
    ind = gpd.read_file(src)
    bihar = ind[ind.NAME_1.str.contains("Bihar", case=False, na=False)].to_crs(CRS_WGS84)
    bihar.to_file(INTERIM / "bihar_boundary.gpkg", layer="state", driver="GPKG")
    print(f"[bnd] Bihar: {bihar.geometry.iloc[0].geom_type}, "
          f"bounds {[round(v,2) for v in bihar.total_bounds]}, "
          f"area {bihar.to_crs('EPSG:24345').area.iloc[0]/1e6:,.0f} km2")

    # --- rivers -----------------------------------------------------------
    hr = grab(HYDRORIVERS, "HydroRIVERS_as.zip")
    shp = next(hr.rglob("HydroRIVERS_v10_as.shp"))
    print(f"[net] reading {shp.name} over the Bihar bbox")
    riv = gpd.read_file(shp, bbox=BIHAR_BBOX)
    print(f"[net] {len(riv):,} reaches in bbox | cols {list(riv.columns)[:9]}")

    poly = bihar.geometry.union_all().buffer(0.02)
    mid = riv.geometry.interpolate(0.5, normalized=True)
    riv["IN_BIHAR"] = mid.within(poly).to_numpy().astype("uint8")
    keep = riv[(riv.UPLAND_SKM >= MIN_UPLAND_KM2)].copy()
    # Reaches are kept beyond the state line so rivers are seen descending out
    # of Nepal; IN_BIHAR marks which ones are actually in the state.
    print(f"[net] {len(keep):,} reaches >= {MIN_UPLAND_KM2} km2 upland "
          f"({int(keep.IN_BIHAR.sum()):,} inside Bihar)")
    print(f"[net] upland area {keep.UPLAND_SKM.min():,.0f} - "
          f"{keep.UPLAND_SKM.max():,.0f} km2")
    print(keep.groupby("ORD_STRA").size().rename("reaches").to_string())
    keep.to_file(INTERIM / "bihar_network.gpkg", layer="rivers", driver="GPKG")

    # --- basins -----------------------------------------------------------
    hb = grab(HYDROBASINS, "hybas_as.zip")
    lev = next((p for p in hb.rglob("hybas_as_lev05_v1c.shp")), None)
    if lev is not None:
        b = gpd.read_file(lev, bbox=BIHAR_BBOX)
        b = gpd.overlay(b, bihar[["geometry"]], how="intersection")
        b.to_file(INTERIM / "bihar_basins.gpkg", layer="hybas5", driver="GPKG")
        print(f"[basins] {len(b)} HydroBASINS level-5 units inside Bihar")
