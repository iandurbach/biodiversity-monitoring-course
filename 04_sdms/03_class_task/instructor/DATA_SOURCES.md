# Geographic data sources

Retrieved 18 November 2026. Species records are simulated; geography is sourced
as follows. These third-party data retain their own terms and attribution.

## Park outline

© OpenStreetMap contributors, ODbL 1.0:
https://www.openstreetmap.org/copyright

Source feature: https://www.openstreetmap.org/relation/15580081

Boundary name in the source: Аларча улуттук табият паркы (Ala-Archa Nature Park).
Downloaded via Nominatim:
https://nominatim.openstreetmap.org/lookup?osm_ids=R15580081&format=json&polygon_geojson=1&polygon_threshold=0.0001

The polygon returned by that service is saved in `instructor/ala_archa.geojson` with an
English label, source and OSM relation ID. The service simplifies geometry
using a 0.0001 degree tolerance. `ala_archa.shp` is this geometry reprojected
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

Processing in `instructor/prepare_geography.R`: crop with a margin around the park,
reproject to UTM 43N at 100 m using bilinear interpolation, derive slope in
degrees at that scale, average elevation and slope to 500 m, and mask by park
cell centres. No missing terrain values are replaced by simulated covariates.
CSV values are rounded to 0.001 km elevation and 0.1 degree slope.

`instructor/terrain_cells.shp` includes `elev_km` and `slope_deg` for each 500 m cell;
`instructor/terrain.tif` stores those same two layers at full processing precision.
The shapefile cell edges are retained as full squares, including at park edges;
the outline and selected cell centres define the exercise's prediction domain.
