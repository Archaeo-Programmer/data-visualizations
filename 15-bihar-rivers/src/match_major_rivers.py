"""Tag reaches with the named major river they belong to.

Bihar_Major_Rivers/bihar_major_rivers.shp (built by make_bihar_rivers.py from
HydroRIVERS centrelines, named via India-WRIS) is a union of the same
HydroRIVERS reaches this project draws, so a reach belongs to a named river if
almost all of its length lies on that river's line.

The seven readout rivers are the seven largest by mean discharge in that layer
(HydroRIVERS DIS_AV_CMS): Ganga, Ghaghara, Kosi, Gandak, Son, Mahananda,
Burhi Gandak.
"""
import sys, pathlib, warnings
import numpy as np, pandas as pd, geopandas as gpd
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import ROOT, PROCESSED, CRS_BIHAR

MAJOR = ROOT / "Bihar_Major_Rivers" / "bihar_major_rivers.shp"
N_SHOW = 7
BUF_M = 150          # centrelines are identical, so a tight buffer suffices
MIN_FRAC = 0.8       # share of a reach's length that must lie on the named line

if __name__ == "__main__":
    net = gpd.read_file(PROCESSED / "reaches.gpkg", layer="rivers").reset_index(drop=True)
    riv = gpd.read_file(MAJOR).to_crs(CRS_BIHAR)
    riv = riv.sort_values("dis_cms", ascending=False).reset_index(drop=True)
    n = net.to_crs(CRS_BIHAR)
    L = n.geometry.length.to_numpy()

    tag = np.full(len(net), -1, dtype=np.int16)
    for k, r in riv.iterrows():
        buf = r.geometry.buffer(BUF_M)
        cand = list(n.sindex.query(buf, predicate="intersects"))
        frac = n.geometry.iloc[cand].intersection(buf).length.to_numpy() / np.maximum(L[cand], 1)
        for c, f in zip(cand, frac):
            if f >= MIN_FRAC and tag[c] < 0:   # larger rivers claim first
                tag[c] = k
    names = riv.name.tolist()
    np.save(PROCESSED / "major_river_tag.npy", tag)
    (PROCESSED / "major_river_names.txt").write_text("\n".join(names))

    print(f"[major] {len(riv)} named rivers; top {N_SHOW} by mean discharge:")
    for k in range(N_SHOW):
        m = tag == k
        ib = m & (net.IN_BIHAR.to_numpy() == 1)
        print(f"   {names[k]:13s} {riv.dis_cms[k]:>7,.0f} m3/s | {m.sum():4d} reaches, "
              f"{net.LENGTH_KM[m].sum():6.0f} km ({net.LENGTH_KM[ib].sum():5.0f} km in Bihar, "
              f"layer says {riv.bihar_km[k]:.0f}) | max upland {net.UPLAND_SKM[m].max():,.0f} km2")
