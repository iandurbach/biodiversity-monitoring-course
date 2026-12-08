# Ibex occupancy in Ala-Archa

Open `../occupancy_task.R` in RStudio and run from the course repository root, one
numbered section at a time. Install `unmarked` and `terra` once using the command
at the top of the script. No downloads or simulation are required for students.
Allow about 45–60 minutes.

This exercise follows `../../01_occupancy.qmd`, `../../02_occupancy_practical.qmd` and
`../../game/cup_analysis.R`. It uses the same real park outline and terrain as the
SDM class task, with a new simulated repeated-survey dataset. Everything needed
is included here; the analysis does not read from the SDM folder or use helpers.

## Survey scenario

A hypothetical camera survey samples 240 distinct 500 m cells within the mapped
park. Each camera operates for five consecutive seven-day occasions in one short
season. The same camera type stays at each site throughout. Types A, B and C
are fictional brands assigned randomly, with 80 sites per type. Type B has better
detection; A and C have equal true detection probability.

Occupancy is simulated as a function of elevation and slope. For mobile ibex in
small cells, interpret this as seasonal site use under the model's assumptions,
not permanent residence, abundance or fraction of time spent in a cell.
The assumed habitat effects and camera performance are invented for teaching.

## Files

Student input files and the analysis script are in the parent `class_task/`
folder. Preparation scripts, source/intermediate geography, simulation truth,
legacy data and reference outputs are in this `instructor/` folder.
Run all R scripts from the repository root.

- `occupancy_task.R`: student analysis; reads CSVs, examines naive occupancy,
  fits and compares four models, interprets detection and habitat relationships,
  and plots occupancy, thresholded occupancy and uncertainty maps.
- `simulate_data.R`: separate instructor simulation; rerun from the repository
  root to regenerate the survey CSV and simulation truth. No packages needed.
- `ibex_surveys.csv`: one row per camera site, including five detection columns.
- `environment_grid.csv`: elevation and slope for all 1,037 prediction cells.
- `ala_archa.shp`: park outline; keep its `.dbf`, `.shx`, `.prj` and `.cpg`
  companion files together when distributing it.
- `simulation_truth.csv`: instructor reference; not read by the analysis.
- `../DATA_SOURCES.md`: geographic provenance, terms and attribution.
- `output/occupancy_predictions.csv`: reference predictions from the original
  walkthrough; retained for instructors.
- `output/occupancy_maps.png`: preview of occupancy and the 0.5 threshold map.
- `output/occupancy_plots.pdf`: reference plots from the original walkthrough.

## Data and modelling

`site_id` identifies a camera; `cell_id` identifies its map cell. `x` and `y`
are UTM zone 43N coordinates in metres (EPSG:32643). `elev_km` is elevation in
kilometres and `slope_deg` is slope in degrees, both averaged to 500 m cells.
`camera_type` is a categorical detection covariate. `visit1`–`visit5` are 1
when ibex were photographed that week and 0 when an operating camera recorded
none. Failed-camera occasions would be `NA`; all cameras work in this simulation.

The analysis centres elevation at 3.2 km (`elev_c`) for numerical stability and
adds its square to allow an intermediate optimum. Camera type belongs in the
first (detection) formula, and elevation and slope in the second (occupancy)
formula. Camera type is stored in `siteCovs` because it is constant within a
site; site covariates can be used to model detection as well as occupancy.

The four candidate models range from constant occupancy/detection to the full
camera, elevation and slope model. The walkthrough maps the full model as a
planned example and asks students to inspect the AIC support for it.
AIC compares these models on the same data; it is not independent predictive
validation or a test of all occupancy assumptions.

The probability map uses habitat-based `type="state"` predictions for every
cell. It does not condition individual surveyed-cell probabilities on their
observed histories. Camera type is not needed to predict the occupancy surface.
The confidence-interval width map accompanies these predictions; intervals
condition on the fitted model and do not include all uncertainty.

## Instructor reference and discussion

With the supplied seed, 120 of the 240 sites truly have simulated use. Naive
occupancy after five occasions is about 0.454; the fitted mean probability at
surveyed sites is about 0.527. The full model has the lowest AIC (about 931.5),
followed by the model without slope (about 933.9). Detection estimates are
approximately A = 0.305, B = 0.761 and C = 0.264. Sampling variation means
A and C estimates differ even though their generating probabilities are equal.

Ask students to explain why all-zero histories remain informative, distinguish
occupancy from detection, plot the slope response at fixed elevation, and change
the map threshold from 0.5 to 0.3 and 0.7. The threshold is a decision rule;
below-threshold cells are not verified absences or a proven range boundary.

The simulation fixes one latent state for each site throughout the season,
assumes no false positives, and makes states/detections conditionally independent.
Real ibex movement can link nearby cameras and weeks, so this is a teaching
design rather than a recommended field spacing or closure period. Representative
sampling, comparable effort, reliable identification, environmental coverage and
independent model evaluation need consideration in a real survey.
