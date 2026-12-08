# Desert monitor survey: Task A — simple random sampling
# Run each section in RStudio to work through your own counts.
# Same survey-package workflow as the main plot-sampling practical:
# 02_plot_sampling/code/plot_sampling_confidence_intervals.R
# Install once if necessary: install.packages("survey")

# 1. In RStudio, choose your team's CSV or a completed example from data/.
# From 03_game: Rscript code/task_A_srs.R data/task_A_set_A.csv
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

srs <- counts

# 2. Work through the calculation by hand.
sum_count <- sum(srs$count)
p_c <- 20 / 100
abundance <- sum_count / p_c
abundance

# 3. Expand to the whole landscape, accounting for sampling design.
# fpc supplies the finite-population correction for sampling without replacement.
srs$M <- 100
srs$w <- srs$M / nrow(srs)  # Each sampled plot represents five plots.
d_srs <- svydesign(ids = ~1,
  weights = ~w, fpc = ~M, data = srs)
fit_srs <- svytotal(~count, d_srs)
coef(fit_srs)
SE(fit_srs)
confint(fit_srs, df = degf(d_srs))

