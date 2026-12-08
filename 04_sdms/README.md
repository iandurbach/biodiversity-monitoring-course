# Species distribution models — Module 4

- `01_sdms.qmd` / `01_sdms.pdf`: theory lecture.
- `02_sdm_practical.qmd` / `02_sdm_practical.pdf`: practical with otter and desert-monitor examples.

All analysed species records, predictors and boundaries are simulated. The
practical teaches presence–background modelling, not occupancy estimation.
The otter raster exercise is separate from the theory's occupancy transects.

## Student materials

Distribute `output/student_sdm/`. Open its `SDM_practical.Rproj`, then work through
`code/sdm_practical.R` alongside the PDF. Required package: `terra`; optional
MaxEnt extension: `maxnet`. Install before class; analysis needs no downloads.
The student walkthrough does not require `knitr`.

The otter CSV contains 156 prepared autumn 2025 presence locations, one per
500 m cell, with projected coordinates in metres (EPSG:32643). Preparation,
raw otter records, exclusion logs and simulation truth are omitted from the
student pack. Outputs go to `output/practical/` within the working folder.

## Instructor workflow

Run from `04_sdms`:

```sh
Rscript further_reading/course_notes/instructor/prepare_otter_sdm.R  # only when otter inputs change
Rscript code/extract_practical.R             # after changing practical chunks
Rscript code/check_analysis.R                # run the workflow and integrity checks
quarto render 02_sdm_practical.qmd
Rscript further_reading/course_notes/instructor/build_student_pack.R
```

PDF rendering needs Quarto, knitr and XeLaTeX/Metropolis. The module-local
`code/R-library` is an optional maxnet installation for the author's machine,
not a portable package installation for student distribution.

Instructor-only review, facilitation advice and preparation source are in
`further_reading/course_notes/instructor/`. `code/exercises.R` contains suggested exercise solutions.
`data/README.md` documents the otter inputs; `data/monitor_sdm/README.txt`
documents the monitor simulation. Earlier design notes are historical references; use the current files
listed above. Superseded v2 scripts have been removed.

## Interpretation and pacing

Otter held-out AUC is 0.58; the deliberately clearer monitor simulation gives
about 0.91. The maps are presence–background scores, not animal counts or
verified occupied habitat. Spatial separation does not remove recording bias.
Range-extrapolation screens do not flag every novel predictor combination.

Use the otter workflow as the core guided exercise, monitors as a repeat
exercise and MaxEnt as an optional extension. Allow about 90–120 minutes for
both cases with discussion; in a 60-minute session, prioritise the otter
workflow and interpretation. Detailed review is in
`further_reading/course_notes/instructor/practical_review.md`.
