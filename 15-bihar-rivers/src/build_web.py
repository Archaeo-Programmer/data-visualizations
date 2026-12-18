"""Pack the Bihar network, flow, anomaly and terrain into one binary.

Layout (little-endian):
  header : uint32 JSON length + JSON metadata
  geom   : int16 x,y per vertex, normalized map units
  vreach : uint16 reach index per vertex
  vbase  : uint16 terrain elevation under each vertex
  offsets: uint32 start vertex per path (nPath+1)
  attrs  : uint8 order, uint8 in_bihar, uint8 confidence, per reach
  flow   : uint8 [nFrames][nReach]  quantized ribbon height
  anom   : uint8 [nFrames][nReach]  SEASONAL percentile (day-of-year, 30-yr
                                    baseline). Slot kept from the old log2
                                    anomaly so the binary layout is unchanged.
  pct    : uint8 [nFrames][nReach]  all-days percentile, 30-yr baseline
  telev  : uint16 [tH][tW] terrain elevation
  tbasin : uint8  [tH][tW] basin index, 255 = outside the frame
  tin    : uint8  [tH][tW] 1 where inside Bihar
"""
import sys, pathlib, json, gzip, struct, warnings
import numpy as np, pandas as pd, geopandas as gpd
from shapely.geometry import LineString, MultiLineString
warnings.filterwarnings("ignore")
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
from config import PROCESSED, INTERIM, OUT

FRAME_STRIDE = 4        # days per frame
SIMPLIFY_DEG = 0.0012
MAX_PTS = 20
HEIGHT_EXP = 0.42
ANOM_CLIP = 2.0
MIN_DRAW_KM2 = 120      # reaches smaller than this are not drawn
MIN_INDEX_KM2 = 500     # GloFAS calibration floor: reaches counted in readouts
N_RIVERS = 7            # named rivers in the readout panel
BASELINE = "1991\u20132020"


def weighted_median(v, w):
    """Length-weighted median of each row of v (T x n) with weights w (n)."""
    o = np.argsort(v, axis=1)
    cw = np.cumsum(w[o], axis=1)
    k = (cw >= 0.5 * cw[:, -1:]).argmax(axis=1)
    vs = np.take_along_axis(v, o, axis=1)
    return vs[np.arange(len(v)), k]


def readouts(net, Q, P, Q2, fi):
    """Statewide and per-river series, on the frame axis, from ALL reaches.

    Statewide: share of Bihar's river LENGTH (in-state reaches >= 500 km2) at
    or above its 2-year flood, and at or above its 90th percentile. Length
    weighting follows Uhlemann et al. (2010, HESS 14:1277), who report flood
    extent as the percentage of river-network length above a bankfull-type
    threshold; it counts each kilometre of channel once, where drainage-area
    weighting would count the nested Ganges basin many times over.
    """
    L = net.LENGTH_KM.to_numpy(dtype=float)
    inb = net.IN_BIHAR.to_numpy() == 1
    big = inb & (net.UPLAND_SKM.to_numpy() >= MIN_INDEX_KM2)
    Qf, Pf = Q[fi], P[fi]
    w = L[big] / L[big].sum()
    flood = ((Qf[:, big] >= Q2[big]) * w).sum(axis=1) * 100
    p90 = ((Pf[:, big] >= 0.9) * w).sum(axis=1) * 100
    out = dict(km=round(float(L[big].sum())), minKm2=MIN_INDEX_KM2,
               flood=[round(float(x), 1) for x in flood],
               p90=[round(float(x), 1) for x in p90])

    tag = np.load(PROCESSED / "major_river_tag.npy")
    names = (PROCESSED / "major_river_names.txt").read_text().splitlines()
    rivers = []
    for k in range(N_RIVERS):
        m = (tag == k) & inb
        if not m.any():
            m = tag == k
        wl = L[m]
        med = weighted_median(Pf[:, m], wl)
        fl = ((Qf[:, m] >= Q2[m]) * (wl / wl.sum())).sum(axis=1) * 100
        rivers.append(dict(name=names[k], km=round(float(wl.sum())),
                           pct=[int(round(float(x) * 100)) for x in med],
                           flood=[int(round(float(x))) for x in fl]))
    return out, rivers


def coords_of(geom):
    if isinstance(geom, MultiLineString):
        geom = max(geom.geoms, key=lambda g: g.length)
    if not isinstance(geom, LineString):
        return None
    c = np.asarray(geom.coords)[:, :2]
    if len(c) > MAX_PTS:
        c = c[np.unique(np.linspace(0, len(c) - 1, MAX_PTS).astype(int))]
    return c if len(c) >= 2 else None


if __name__ == "__main__":
    import argparse
    ap = argparse.ArgumentParser()
    ap.add_argument("--suffix", default="",
                    help="'_record' builds from build_percentile.py --record-only output")
    sfx = ap.parse_args().suffix
    if sfx:
        BASELINE = "2022\u20132026"
    net = gpd.read_file(PROCESSED / "reaches.gpkg", layer="rivers").reset_index(drop=True)
    Q = np.load(PROCESSED / "flow_matrix.npy")
    A = np.load(PROCESSED / f"season_pct_matrix{sfx}.npy")      # seasonal percentile
    P = np.load(PROCESSED / f"percentile_matrix{sfx}.npy")      # all-days percentile
    Q2 = np.load(PROCESSED / f"flood_2yr{sfx}.npy")
    dates = pd.DatetimeIndex(pd.read_parquet(PROCESSED / "dates.parquet").date)
    fi = np.arange(0, len(dates), FRAME_STRIDE)
    bihar, rivers = readouts(net, Q, P, Q2, fi)
    print(f"[web] readouts over {bihar['km']:,} km of Bihar river >= {MIN_INDEX_KM2} km2; "
          f"peak {max(bihar['flood']):.0f}% of length above the 2-yr flood")
    for r in rivers:
        print(f"      {r['name']:13s} {r['km']:4d} km | max median pct {max(r['pct'])} "
              f"| max % length in flood {max(r['flood'])}")

    keep_big = net.UPLAND_SKM.to_numpy() >= MIN_DRAW_KM2
    net = net[keep_big].reset_index(drop=True)
    Q, A, P = Q[:, keep_big], A[:, keep_big], P[:, keep_big]
    print(f"[web] {len(net):,} reaches >= {MIN_DRAW_KM2} km2 "
          f"({int(net.IN_BIHAR.sum()):,} in Bihar)")

    net["geometry"] = net.geometry.simplify(SIMPLIFY_DEG, preserve_topology=False)
    keep, polys = [], []
    for i, g in enumerate(net.geometry.values):
        c = coords_of(g)
        if c is not None:
            keep.append(i); polys.append(c)
    keep = np.asarray(keep)
    net = net.iloc[keep].reset_index(drop=True)
    Q, A, P = Q[:, keep], A[:, keep], P[:, keep]

    # Chain reaches into continuous rivers by following NEXT_DOWN. Grouping on
    # MAIN_RIV does not work: it labels a whole basin including tributaries, so
    # consecutive rows are not geometrically adjacent and every "path" came out
    # one reach long. Instead walk downstream from each headwater, always
    # continuing into the reach that a junction's largest tributary feeds --
    # the level-path idea NHDPlus gives directly and HydroRIVERS does not.
    hid = net.HYRIV_ID.to_numpy()
    nxt = net.NEXT_DOWN.fillna(0).to_numpy()
    up_area = net.UPLAND_SKM.to_numpy()
    pos = {h: i for i, h in enumerate(hid)}
    ups = {}
    for i, x in enumerate(nxt):
        j = pos.get(x)
        if j is not None:
            ups.setdefault(j, []).append(i)
    # a reach starts a path unless it is the largest tributary of its successor
    main_up = {j: max(v, key=lambda k: up_area[k]) for j, v in ups.items()}
    is_head = np.ones(len(net), bool)
    for j, k in main_up.items():
        is_head[k] = False

    GAP = SIMPLIFY_DEG * 25
    paths, used = [], np.zeros(len(net), bool)
    for start in np.argsort(-up_area):
        if not is_head[start] or used[start]:
            continue
        cur_xy, cur_id, last, i = [], [], None, start
        while i is not None and not used[i]:
            used[i] = True
            c = polys[i]
            if last is not None and float(np.hypot(*(c[0] - last))) > GAP:
                if len(cur_xy) >= 2:
                    paths.append((np.array(cur_xy), np.array(cur_id)))
                cur_xy, cur_id, last = [], [], None
            st = 1 if (last is not None and np.allclose(c[0], last, atol=1e-9)) else 0
            for pt in c[st:]:
                cur_xy.append(pt); cur_id.append(i)
            last = c[-1]
            i = pos.get(nxt[i])
        if len(cur_xy) >= 2:
            paths.append((np.array(cur_xy), np.array(cur_id)))
    # anything not reached above (loops, orphans) becomes its own short path
    for i in np.where(~used)[0]:
        c = polys[i]
        if len(c) >= 2:
            paths.append((c, np.full(len(c), i)))
    print(f"[web] chained into {len(paths):,} continuous rivers "
          f"({len(net)/max(len(paths),1):.1f} reaches each)")

    Q, A, P, dates = Q[fi], A[fi], P[fi], dates[fi]
    print(f"[web] {len(fi)} frames ({dates.min():%Y-%m-%d} .. {dates.max():%Y-%m-%d})")

    qmax = float(np.nanpercentile(Q, 99.9))
    h = np.power(np.clip(Q, 0, qmax) / qmax, HEIGHT_EXP)
    flow_u8 = np.clip(np.round(h * 255), 0, 255).astype(np.uint8)
    anom_u8 = np.clip(np.round(A * 255), 0, 255).astype(np.uint8)   # seasonal pct
    pct_u8 = np.clip(np.round(P * 255), 0, 255).astype(np.uint8)

    # terrain
    telev = np.load(PROCESSED / "terrain_elev.npy")
    tbasin = np.load(PROCESSED / "terrain_basin.npy")
    tin = np.load(PROCESSED / "terrain_inside.npy")
    tm = np.load(PROCESSED / "terrain_meta.npy")
    tW, tH = int(tm[0]), int(tm[1]); zmin, zmax = float(tm[2]), float(tm[3])
    dminx, dminy, dmaxx, dmaxy = (float(v) for v in tm[4:8])
    zexp = float(tm[8])

    allpts = np.vstack([p for p, _ in paths])
    minx, miny = allpts.min(axis=0); maxx, maxy = allpts.max(axis=0)
    minx, miny = min(minx, dminx), min(miny, dminy)
    maxx, maxy = max(maxx, dmaxx), max(maxy, dmaxy)
    span = max(maxx - minx, maxy - miny)

    nvert = sum(len(p) for p, _ in paths)
    offsets = np.zeros(len(paths) + 1, dtype=np.uint32)
    xy = np.empty((nvert, 2), dtype=np.int16)
    vreach = np.empty(nvert, dtype=np.uint16)
    vll = np.empty((nvert, 2), dtype=np.float64)
    k = 0
    for i, (p, ids) in enumerate(paths):
        n = len(p)
        xy[k:k+n, 0] = np.clip(np.round((p[:, 0]-minx)/span*32000), -32768, 32767)
        xy[k:k+n, 1] = np.clip(np.round((p[:, 1]-miny)/span*32000), -32768, 32767)
        vreach[k:k+n] = ids; vll[k:k+n] = p
        k += n; offsets[i+1] = k
    cx = np.clip(((vll[:,0]-dminx)/(dmaxx-dminx)*(tW-1)).round().astype(int), 0, tW-1)
    cy = np.clip(((dmaxy-vll[:,1])/(dmaxy-dminy)*(tH-1)).round().astype(int), 0, tH-1)
    vbase = telev[cy, cx].astype(np.uint16)
    print(f"[web] {k:,} vertices ({k/len(paths):.1f} per river)")

    order = np.clip(net.ORD_STRA.fillna(1).to_numpy(), 0, 12).astype(np.uint8)
    inb = net.IN_BIHAR.fillna(0).to_numpy().astype(np.uint8)
    conf = np.load(PROCESSED / "confidence.npy")[keep_big][keep]
    conf_u8 = np.clip(np.round(conf * 255), 0, 255).astype(np.uint8)

    lab = []

    # gauge layer, subsampled onto the same frame axis as everything else
    gj = np.load(PROCESSED / "gauges.npy", allow_pickle=True)[0]
    gauges = []
    for r in gj["stations"]:
        gauges.append(dict(id=r["id"], n=r["n"],
                           x=round((r["lon"] - minx) / span, 5),
                           y=round((r["lat"] - miny) / span, 5),
                           lon=r["lon"], lat=r["lat"],
                           warn=r["warn"], danger=r["danger"], extreme=r["extreme"],
                           level=[r["level"][i] for i in fi]))
    print(f"[web] {len(gauges)} gauge stations, "
          f"{sum(sum(v is not None for v in g['level']) for g in gauges):,} readings on the frame axis")

    meta = dict(nReach=len(net), nPath=len(paths), nFrames=len(fi), nVerts=int(k),
                gauges=gauges,
                dates=[d.strftime("%Y-%m-%d") for d in dates],
                qmax=qmax, heightExp=HEIGHT_EXP, anomClip=ANOM_CLIP,
                bbox=[minx, miny, maxx, maxy], span=float(span),
                terrain=dict(w=tW, h=tH, zmin=zmin, zmax=zmax, zexp=zexp,
                             bounds=[dminx, dminy, dmaxx, dmaxy],
                             nBasin=int(tbasin[tbasin != 255].max()) + 1),
                labels=lab, hasConfidence=True, baseline=BASELINE,
                nGauges=len(gauges), bihar=bihar, rivers=rivers)
    hdr = json.dumps(meta, separators=(",", ":"), allow_nan=False).encode()
    blob = b"".join([struct.pack("<I", len(hdr)), hdr,
                     xy.astype("<i2").tobytes(), vreach.astype("<u2").tobytes(),
                     vbase.astype("<u2").tobytes(), offsets.astype("<u4").tobytes(),
                     order.tobytes(), inb.tobytes(), conf_u8.tobytes(),
                     flow_u8.tobytes(), anom_u8.tobytes(), pct_u8.tobytes(),
                     telev.astype("<u2").tobytes(), tbasin.tobytes(), tin.tobytes()])
    gz = gzip.compress(blob, 9)
    (OUT / "bihar.bin.gz").write_bytes(gz)
    print(f"[web] raw {len(blob)/1e6:.1f} MB -> gzip {len(gz)/1e6:.2f} MB "
          f"-> base64 {len(gz)*4/3/1e6:.2f} MB")
