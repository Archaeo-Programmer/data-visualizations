# Every river in Bihar, 2022–2026

[![Every river in Bihar: daily river flow compared with the 1991–2020 normal, 2024 monsoon](https://github.com/Archaeo-Programmer/data-visualizations/blob/main/15-bihar-rivers/media/bihar_rivers_2024_monsoon.gif?raw=true)](https://github.com/Archaeo-Programmer/data-visualizations/blob/main/15-bihar-rivers/media/bihar_rivers_square.mp4)

An animated map of daily river flow across Bihar, India, from January 2022 to
August 2026. Each of 5,738 river reaches is colored by how that day's flow
compares with the reach's own 30-year normal (1991–2020): blue is the lowest
flow, red is the top 10% of days. Ribbon height is discharge.

The video slows down from June to October so the monsoon can be followed.

## What's here

| Path | What it is | Size |
|---|---|---|
| `media/bihar_rivers_square.mp4` | 1080×1080 video, 48 s (Instagram, LinkedIn) | 15 MB |
| `media/bihar_rivers_1080p.mp4` | 1920×1080 video, 48 s (slides, YouTube) | 25 MB |
| `media/bihar_rivers_square_720.mp4` | 720×720 copy for embedding in a README | 2 MB |
| `media/bihar_rivers_2024_monsoon.gif` | GIF of the 2024 monsoon (May–Nov), 540 px | 6.3 MB |
| `media/preview_2024-10-01.jpg` | Still frame, 1 Oct 2024 | 0.3 MB |
| `docs/METRICS.md` | Method, sources, metric choice, validation | – |
| `docs/provenance.png` | Data workflow diagram | – |
| `src/`, `web/`, `out/capture.js`, `config.py` | Pipeline, page template, video renderer | – |
| `data/processed/index_validation.csv` | Statewide index vs gauges (Spearman ρ) | – |
| `Bihar_Major_Rivers/` | Script that builds the named major-river lines (output not included, see Data) | – |

## What the numbers mean

- **% of Bihar's rivers at very high levels:** the share of in-Bihar river
  length (reaches draining ≥ 500 km²) with flow in its top 10% of 1991–2020
  days. River-length weighting follows Uhlemann, Thieken & Merz (2010).
- **Gauges at or above warning:** observed water level at 26 river gauges
  against their official warning levels (Jun–Oct 2022–25 only).
- **IN FLOOD** on a major river means at least half of its Bihar stretch is
  above its 2-year flood (median annual maximum, 1991–2020).

Checked against the gauges, the reach ranking separates warning days from
other days with a median station AUC of 0.96 (0.92 for severe). The statewide
index tracks the share of gauges at warning with Spearman ρ = 0.86. Details
are in `docs/METRICS.md`.

## Data

- **River flow:** GloFAS v4 reanalysis, Copernicus Emergency Management
  Service. 1991–2020 from the Copernicus Early Warning Data Store (EWDS);
  2022–2026 from the Open-Meteo Flood API.
- **River network and basins:** HydroRIVERS / HydroBASINS v1 (HydroSHEDS).
- **Terrain:** Copernicus GLO-90 DEM.
- **State boundary:** GADM 4.1 (downloaded by the pipeline, not included).
- **Major-river lines:** HydroRIVERS geometry named with India-WRIS river
  names, clipped to the geoBoundaries IND ADM1 outline (CC BY 4.0, included as
  `Bihar_Major_Rivers/bihar_boundary.geojson`). The named-river file is not
  included; `Bihar_Major_Rivers/make_bihar_rivers.py` rebuilds it from your
  own India-WRIS download (`HOW_TO_RUN.txt`).
- **River gauges:** Central Water Commission water levels and warning levels.

Flow data: generated using Copernicus Emergency Management Service
information (2026).

No raw data is included; the pipeline downloads the public inputs into
`data/` (several GB).

## Data availability

Everything except the gauge readings comes from public sources and is rebuilt
by the scripts: the colors, ribbon heights, "% of Bihar's rivers at very high
levels", the timeline strip and the major-river rows.

The gauge readings (water levels at 26 stations, Jun–Oct 2022–25) come from
the Central Water Commission, Government of India, and are not redistributed
here. The "gauges at or above warning" counter and the validation results
(`validate_events.py`, `ingest_gauges.py`, `build_gauges.py`,
`build_confidence.py`) can be reproduced only with access to that data, placed
in `data/raw/user_gauges/`. `build_web.py` currently expects the gauge
outputs (`gauges.npy`, `confidence.npy`), so without them the page build needs
those inputs stubbed out.

## Reproducing

Python 3 with `pip install -r requirements.txt`. The 1991–2020 download needs
a free Copernicus EWDS account with a personal access token in
`~/.cdsapirc` (never commit it). Gauge-based steps need your own copy of the
gauge data in `data/raw/user_gauges/`.

```
python3 src/fetch_network.py
python3 src/fetch_dem.py
python3 src/fetch_glofas.py            # + fetch_glofas_gaps.py, fetch_glofas_extend.py
python3 src/match_glofas.py
python3 src/build_flows_v2.py
python3 src/fetch_glofas_ewds.py
python3 src/fetch_glofas_ewds.py --extract
python3 src/build_percentile.py
python3 src/match_major_rivers.py
python3 src/build_terrain.py
python3 src/ingest_gauges.py; python3 src/build_gauges.py; python3 src/build_confidence.py
python3 src/validate_events.py
python3 src/build_web.py
python3 src/assemble_page.py web out/bihar.html
```

The video is rendered frame by frame in headless Chrome and encoded with
ffmpeg; the commands are in `docs/METRICS.md` §5.

## Credit

© Andrew Gillreath-Brown.

[![1 October 2024](media/preview_2024-10-01.jpg)](media/bihar_rivers_square.mp4)
