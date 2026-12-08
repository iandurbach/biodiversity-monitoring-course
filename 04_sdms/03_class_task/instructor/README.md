# Ala-Archa ibex SDM class task

Open `../sdm_task.R` in RStudio and run from the course repository root, one
numbered section at a time. Required package: `terra`. Students need no downloads
and do not run the preparation scripts.

The question is: **which cells have habitat associated with ibex records?**
The park outline and terrain are real; all ibex records and the assumed habitat
relationship are simulated. The outline is from OpenStreetMap, not a verified
legal boundary. See `../DATA_SOURCES.md` for provenance and attribution.

The worked example reads two CSVs, generates 200 background points, reserves
an eastern spatial test block, fits a GLM using elevation, calculates test AUC,
plots an elevation response curve, and maps scores with the park outline.
The final task asks students to repeat the analysis with elevation AND slope.
No solution code for that task is included in the student script.

## Files

Student input files and the analysis script are in the parent `class_task/`
folder. Preparation scripts, source/intermediate geography, simulation truth,
legacy data and reference outputs are in this `instructor/` folder.
Run all R scripts from the repository root.

- `sdm_task.R`: student walkthrough and final task.
- `ibex_presences.csv`: 253 simulated presence cells and their covariates.
- `environment_grid.csv`: 1,037 study cells and their covariates.
- `ala_archa.shp`: park outline; keep its `.shx`, `.dbf`, `.prj` and `.cpg`
  companions together when sharing.
- `terrain_cells.shp`: 500 m cell polygons with elevation and slope attributes;
  keep its companion files together too. This can be opened in QGIS.
- `terrain.tif`: the same two covariates as raster layers.
- `ala_archa.geojson`: source boundary geometry, before projection.
- `simulate_data.R`: instructor script; generates presences from both terrain
  covariates using the supplied environmental CSV. No downloads required.
- `prepare_geography.R`: instructor script; recreates the terrain CSV, raster
  and shapefiles from the supplied GeoJSON and a downloaded elevation tile.
- Earlier map previews, where present, are instructor reference outputs.

## Data columns

`cell_id` identifies a raster cell. `x` and `y` are UTM zone 43N easting and
northing in metres (EPSG:32643). `elev_km` is mean elevation in kilometres and
`slope_deg` is mean terrain slope in degrees. Both come from a real DEM.
Slope is calculated at 100 m resolution, then averaged to 500 m cells.
Cells are retained when their centres fall inside the mapped park boundary.

Students create `pb`: 1 = recorded presence, 0 = background where occurrence is
unknown. A background cell may also have a presence record. All labels for a
shared cell stay on the same side of the spatial split.

## Instructor notes

The simulation assumes constant recording effort, an elevation optimum around
3.2 km, and an increasing slope association. These are invented teaching
assumptions, not established local ibex habitat relationships.

With the supplied seeds, held-out AUC is approximately 0.718 for elevation only
and 0.749 after adding slope. The elevation-only curve peaks around 3.16 km.
Do not promise that adding a variable always improves test predictions.
AUC describes ranking against sampled background, not percent correct.
Scores are not occupancy probabilities or animal counts.

Use the same training/test split and background when comparing the two models.
One planned comparison illustrates the procedure; repeated model tuning needs
validation within training and independent final evaluation.

The walkthrough follows the GLM workflow in `../../01_sdms.qmd` and
`../../02_sdm_practical.qmd`, retaining the simplified GLM-only version of the task.
Older files such as `ibex_records.csv` and other output previews are from the
previous rectangular, synthetic-terrain example and are not used by this script.
