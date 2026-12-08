# Introduction to statistical modelling in R

Open `Introduction.Rproj` in RStudio. The teaching examples use paths relative to this folder. Install `dplyr` and `testthat` once; the notes include installation instructions. The regression examples use base R.

- `02_intro_to_stat_r_notes.qmd`: self-study notes, rendered as a self-contained HTML file.
- `02_intro_to_stat_r.qmd`: 44-slide Metropolis Beamer deck, with acknowledgements and licensing on slide 2; rendered as PDF.
- `data/penguin_dat.csv`: teaching data derived from `palmerpenguins` (344 records).

Render from this folder:

```sh
quarto render 02_intro_to_stat_r_notes.qmd
quarto render 02_intro_to_stat_r.qmd
```

Rendering the slides requires a LaTeX distribution with XeLaTeX and the Metropolis Beamer theme. Rendering executes the examples, but examples that save learner outputs are marked `eval: false`. Learner outputs belong under `output/`; rendering creates figures under `figures/` and Quarto's document support folders. No other course module is needed to run these examples.

The notes retain the R Essentials order, including its overview, AI guidance, practice prompts, consolidation exercise, and wrap-up. Dates are omitted and all graphics examples use base R. Additions cover dataframe indexing, column summaries, and a regression section drawn from Stats Essentials Topic 7 and Practical 7, placed before Summary and Exercise. The worked example relates penguin body mass (g) to flipper length (mm), using the same penguin data as the earlier sections, with base R graphics and short additions explaining formulas, coefficients, missing values, and prediction. Summary and Exercise also include linear regression. Referenced graphics are retained in `figures/`; HTML styles are in `images/styles/`.

Suggested timing for the slides: overview and AI guidance 4 minutes; R/RStudio and projects 8; calculations and data structures 10; functions and packages 8; data import, indexing and plotting 10; regression 18; summary and exercise introduction 2. The full consolidation exercise is for subsequent self-study.

## Acknowledgements and distribution

The notes draw on R Essentials and Stats Essentials, developed by the University of St Andrews. The source notes credit Tiago Marques, Theoni Photopoulou, and Lindesay Scott-Hayward.

For this module, follow the conditions supplied by the course organiser: the notes, including translations, may be disseminated to workshop staff and participants, must not be made freely available online, and must not be adapted or shared without credit to the University of St Andrews. This applies to both the adapted QMD and rendered HTML notes.

The slides, including translations, are issued under CC BY 4.0 and may be freely distributed or adapted for future versions of this course with attribution to the University of St Andrews. Slide 2 states the separate conditions for slides and notes. Third-party material retains its original attribution requirements.
