# Desert monitor survey: Task B — stratified random sampling with equal effort
# Run each section in RStudio to work through your own counts.
# Same survey-package workflow as the main plot-sampling practical:
# 02_plot_sampling/code/plot_sampling_confidence_intervals.R
# Install once if necessary: install.packages("survey")

# 1. In RStudio, choose your team's CSV or a completed example from data/.
# From 03_game: Rscript code/task_B_stratified.R data/task_B_set_A.csv
library(survey)
args <- commandArgs(trailingOnly = TRUE)
csv_file <- if (length(args)) args[1] else file.choose()
counts <- read.csv(csv_file, stringsAsFactors = FALSE, check.names = FALSE)
stopifnot(identical(names(counts), c("plot_id", "habitat", "count")),
          nrow(counts) == 20, !anyNA(counts), !anyDuplicated(counts$plot_id),
          all(grepl("^[A-J](0[1-9]|10)$", counts$plot_id)),
          all(counts$habitat == ifelse(grepl("^[A-E]", counts$plot_id), "open", "green")),
          is.numeric(counts$count), all(is.finite(counts$count)),
          all(counts$count >= 0 & counts$count == floor(counts$count)))
stopifnot(sum(counts$habitat == "green") == 10)

strat <- counts

# 2. Work through the habitat calculations by hand.
strat1 <- strat[strat$habitat == "open", ]
strat1_sum_count <- sum(strat1$count)
strat1_p_c <- 10 / 50
strat1_abundance <- strat1_sum_count / strat1_p_c
strat1_abundance

strat2 <- strat[strat$habitat == "green", ]
strat2_sum_count <- sum(strat2$count)
strat2_p_c <- 10 / 50
strat2_abundance <- strat2_sum_count / strat2_p_c
strat2_abundance

strat1_abundance + strat2_abundance

# 3. Estimate habitat totals and combine them using the sampling design.
# This is the practical's stratified svydesign/svytotal/confint workflow.
strat$M <- 50
strat$Msmp <- ave(strat$count, strat$habitat, FUN = length)
strat$w <- strat$M / strat$Msmp

d_strat <- svydesign(ids = ~1,
  strata = ~habitat, weights = ~w,
  fpc = ~M, data = strat)
fit_strat <- svytotal(~count, d_strat)
coef(fit_strat)
SE(fit_strat)
confint(fit_strat, df = degf(d_strat))
# Optional: see the two estimated habitat totals separately.
svyby(~count, ~habitat, d_strat, svytotal)


