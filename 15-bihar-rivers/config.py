"""Configuration for the Bihar river visualization (2022-2026).

Why this is not a copy of the Connecticut pipeline
--------------------------------------------------
Connecticut had 66 USGS gages on a 14,000 km2 state, so flow could be built
from observations and routed. Bihar has no equivalent open gage network --
India's Central Water Commission data is not public -- so the honest source is
a model, and here the GloFAS stack that failed for Connecticut is exactly
right: the Ganges, Kosi, Gandak and Sone are all orders of magnitude above
GloFAS's 500 km2 calibration floor.

Two other things flip:
  * Travel time MATTERS. A flood wave crosses Connecticut in under a day,
    below the daily sampling interval. The Ganges runs ~450 km across Bihar,
    so a wave takes days and the propagation is the visible story.
  * Colour is flood anomaly, not temperature. There is no Indian stream
    temperature network to calibrate against, and the subject here is the
    monsoon, not the thermal year.
"""
from pathlib import Path

ROOT = Path(__file__).resolve().parent
DATA = ROOT / "data"
RAW, INTERIM, PROCESSED, OUT = DATA/"raw", DATA/"interim", DATA/"processed", ROOT/"out"
for _d in (RAW, INTERIM, PROCESSED, OUT):
    _d.mkdir(parents=True, exist_ok=True)

START_DATE = "2022-01-01"
END_DATE = None                      # None -> yesterday

# Rivers: all of Bihar (the state reaches 27.85 N) plus a strip of Nepal, so
# the rivers are seen coming down out of the hills rather than starting at the
# border.
BIHAR_BBOX = (83.2, 24.2, 88.4, 28.35)

# Terrain runs further north still. The subject is the Himalayan front
# collapsing onto the Gangetic plain -- that contrast is why Bihar floods -- so
# the DEM has to include the mountains that Bihar's rivers fall from.
TERRAIN_BBOX = (83.2, 24.2, 88.4, 29.0)

# --- sources ---------------------------------------------------------------
HYDRORIVERS = "https://data.hydrosheds.org/file/HydroRIVERS/HydroRIVERS_v10_as_shp.zip"
HYDROBASINS = "https://data.hydrosheds.org/file/hydrobasins/standard/hybas_as_lev01-12_v1c.zip"
GADM_IND = "https://geodata.ucdavis.edu/gadm/gadm4.1/json/gadm41_IND_1.json.zip"
FLOOD_API = "https://flood-api.open-meteo.com/v1/flood"      # GloFAS, no key
ARCHIVE_API = "https://archive-api.open-meteo.com/v1/archive"

# GloFAS is a 0.05 deg grid, so many HydroRIVERS reaches share one cell.
# Query distinct cells, then map reaches onto them.
GLOFAS_RES = 0.05
MIN_UPLAND_KM2 = 50      # HydroRIVERS reaches smaller than this are not drawn

CRS_WGS84 = "EPSG:4326"
CRS_BIHAR = "EPSG:24345"   # Kalianpur 1975 / UTM 45N - metres, for distances
