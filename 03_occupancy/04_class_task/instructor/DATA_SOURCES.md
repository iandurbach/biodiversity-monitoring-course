# Geographic data sources

Geographic inputs copied unchanged from `04_sdms/class_task` on 18 November
2026 and bundled locally. Species records are newly simulated; geography is sourced
as follows. These third-party data retain their own terms and attribution.

## Park outline

© OpenStreetMap contributors, ODbL 1.0:
https://www.openstreetmap.org/copyright

Source feature: https://www.openstreetmap.org/relation/15580081

Boundary name in the source: Аларча улуттук табият паркы (Ala-Archa Nature Park).
Downloaded via Nominatim:
https://nominatim.openstreetmap.org/lookup?osm_ids=R15580081&format=json&polygon_geojson=1&polygon_threshold=0.0001

The source export was saved as GeoJSON in the SDM exercise with an English
label, source and OSM relation ID. The service simplifies geometry using a
0.0001 degree tolerance. The bundled `ala_archa.shp` is this geometry reprojected
from WGS84 longitude/latitude to WGS84 / UTM zone 43N (EPSG:32643).
This is a community-mapped outline suitable for this teaching exercise, not an
assertion about the park's authoritative legal boundary or current area.

## Elevation and derived slope

Terrain Tiles was accessed on 18 November 2026 from:
https://registry.opendata.aws/terrain-tiles/

Source tile (Skadi HGT, elevation in metres):
https://s3.amazonaws.com/elevation-tiles-prod/skadi/N42/N42E074.hgt.gz

Provider documentation:
https://github.com/tilezen/joerd/blob/master/docs/use-service.md

Data-source attribution and terms:
https://github.com/tilezen/joerd/blob/master/docs/attribution.md

Global GMTED2010 and SRTM terrain data courtesy of the U.S. Geological Survey;
Terrain Tiles assembled by Mapzen. Terrain Tiles merges multiple elevation
sources, so this tile is described as Terrain Tiles rather than as unmodified
SRTM observations.

Original processing in `04_sdms/class_task/instructor/prepare_geography.R` (already done;
not needed to run this exercise): crop with a margin around the park,
reproject to UTM 43N at 100 m using bilinear interpolation, derive slope in
degrees at that scale, average elevation and slope to 500 m, and mask by park
cell centres. No missing terrain values are replaced by simulated covariates.
CSV values are rounded to 0.001 km elevation and 0.1 degree slope.

This folder includes the resulting `environment_grid.csv` and the complete
park shapefile. The source terrain raster and cell polygon shapefile remain
in the SDM exercise and are not required here. The CSV contains both real
terrain covariates for all 1,037 retained cells. `instructor/simulate_data.R` uses these
covariates to generate new occupancy states and repeated camera detections.
