# Abundance and confidence intervals for the 25-plot training patch.
# Counts agree with the sampled-cell diagrams in 02_plot_sampling_practical.qmd.
# Complete detection within each sampled plot is assumed.
# Install once if needed: install.packages("survey")
# M counts available plots, not trees; w is the expansion weight.
# Systematic uncertainty uses the SRS calculation as an approximation.
# https://search.r-project.org/CRAN/refmans/survey/html/svydesign.html
# https://search.r-project.org/CRAN/refmans/survey/html/surveysummary.html
# Run with source("code/plot_sampling_confidence_intervals.R", echo = TRUE).

# practical-ci-srs
library(survey)
srs <- data.frame(
  count = c(2, 2, 1, 1, 0),
  M = 25, w = 25/5)
d_srs <- svydesign(ids = ~1,
  weights = ~w, fpc = ~M, data = srs)
fit_srs <- svytotal(~count, d_srs)
coef(fit_srs)
confint(fit_srs, df = degf(d_srs))

# practical-ci-stratified
strat <- data.frame(
  habitat = rep(c("W", "O"), c(6, 4)),
  count = c(1, 2, 1, 1, 1, 1,
            1, 1, 0, 5),
  M = rep(c(15, 10), c(6, 4)))
strat$w <- strat$M / rep(c(6, 4), c(6, 4))
d_strat <- svydesign(ids = ~1,
  strata = ~habitat, weights = ~w,
  fpc = ~M, data = strat)
fit_strat <- svytotal(~count, d_strat)
coef(fit_strat)
confint(fit_strat, df = degf(d_strat))

# practical-ci-systematic
systematic <- data.frame(
  id = c(1, 3, 5, 11, 13, 15, 21, 23, 25),
  count = c(1, 1, 1, 1, 1, 1, 0, 3, 1),
  M = 25, w = 25/9)
d_sys <- svydesign(ids = ~1,
  weights = ~w, fpc = ~M,
  data = systematic)
fit_sys <- svytotal(~count, d_sys)
coef(fit_sys)
confint(fit_sys, df = degf(d_sys))

