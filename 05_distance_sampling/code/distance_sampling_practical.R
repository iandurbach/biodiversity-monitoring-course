# Companion analysis for 02_distance_sampling_practical.qmd.
# All data and numerical results are simulated teaching examples.
# Run from the course root or 05_distance_sampling. No working directory change.
suppressPackageStartupMessages(library(Distance))
module_dir <- if (file.exists("01_distance_sampling.qmd")) {
  "."
} else if (file.exists("05_distance_sampling/01_distance_sampling.qmd")) {
  "05_distance_sampling"
} else stop("Run from the course root or 05_distance_sampling.")

# One flat-file row per detection; a row with object/distance missing records
# a completed sample with no detections. Effort repeats for each detection.
# Do not sum Effort over all rows, or discard all rows with missing distance.
monitors <- read.csv(file.path(module_dir, "data", "monitor_line_transects.csv"))
eagles <- read.csv(file.path(module_dir, "data", "golden_eagle_point_transects.csv"))
monitors$habitat <- factor(monitors$habitat, levels = c("Open", "Shrubby"))

validate_survey <- function(x, type) {
  required <- c("Region.Label", "Area", "Sample.Label", "Effort", "object",
                "distance", "status")
  stopifnot(all(required %in% names(x)), all(x$status == "complete"),
            !anyNA(x[c("Region.Label", "Area", "Sample.Label", "Effort")]),
            all(x$Area > 0), all(x$Effort > 0),
            identical(is.na(x$distance), is.na(x$object)),
            !anyDuplicated(x$object[!is.na(x$object)]),
            all(x$distance[!is.na(x$distance)] >= 0))
  samples <- unique(x[c("Region.Label", "Sample.Label", "Effort", "habitat")])
  stopifnot(!anyDuplicated(samples$Sample.Label),
            nrow(unique(x[c("Region.Label", "Area")])) == 1L)
  for (rows in split(x, x$Sample.Label)) {
    # A missing-distance placeholder must be the only row for that sample.
    stopifnot(!anyNA(rows$distance) || nrow(rows) == 1L)
  }
  if (type == "point") stopifnot(all(samples$Effort == 1))
  samples
}
monitor_samples <- validate_survey(monitors, "line")
eagle_samples <- validate_survey(eagles, "point")

w_monitor <- 30 # metres on each side of the line; searched to 40 m
w_eagle <- 1000 # metres radius; searched to 1200 m
line_units <- convert_units("meter", "kilometer", "square kilometer")
point_units <- convert_units("meter", NULL, "square kilometer")

monitor_hn <- ds(monitors, transect = "line", truncation = w_monitor,
                 key = "hn", adjustment = NULL, convert_units = line_units,
                 optimizer = "R", quiet = TRUE)
monitor_hr <- ds(monitors, transect = "line", truncation = w_monitor,
                 key = "hr", adjustment = NULL, convert_units = line_units,
                 optimizer = "R", quiet = TRUE)
monitor_cov <- ds(monitors, transect = "line", truncation = w_monitor,
                  key = "hn", adjustment = NULL, formula = ~habitat,
                  convert_units = line_units, optimizer = "R", quiet = TRUE)
eagle_hn <- ds(eagles, transect = "point", truncation = w_eagle,
               key = "hn", adjustment = NULL, convert_units = point_units,
               optimizer = "R", quiet = TRUE)

# Relative model support and absolute fit answer different questions.
monitor_aic <- AIC(monitor_hn, monitor_hr, monitor_cov)
monitor_gof <- gof_ds(monitor_hn, plot = FALSE)
monitor_cov_gof <- gof_ds(monitor_cov, plot = FALSE)
eagle_gof <- gof_ds(eagle_hn, plot = FALSE)

# Retain the simple half-normal for the main walkthrough; discuss alternatives
# using the actual AIC and diagnostics. Do not label it best without evidence.
monitor_D <- monitor_hn$dht$individuals$D
monitor_N <- monitor_hn$dht$individuals$N
eagle_D <- eagle_hn$dht$individuals$D
eagle_N <- eagle_hn$dht$individuals$N
n_monitor_retained <- sum(monitors$distance <= w_monitor, na.rm = TRUE)
naive_monitor_D <- n_monitor_retained /
  (2 * w_monitor / 1000 * sum(monitor_samples$Effort))

cat("\nSIMULATED MONITOR DATA\n")
cat(nrow(monitor_samples), "lines;", sum(monitor_samples$Effort), "km effort\n")
print(monitor_aic)
print(monitor_D)
print(monitor_N)
cat("Habitat detection model density and abundance:\n")
print(monitor_cov$dht$individuals$D)
print(monitor_cov$dht$individuals$N)
cat("Uncorrected available-animal density:", naive_monitor_D, "per km2\n")
cat("\nSIMULATED EAGLE DATA\n")
cat(nrow(eagle_samples), "completed snapshot surveys\n")
print(eagle_D)
print(eagle_N)

# Optional plots: run these interactively. Rendering code in the slides executes
# the same analyses and creates its own figure files.
# plot(monitor_hn, showpoints = FALSE)
# gof_ds(monitor_hn)
# plot(monitor_cov)
# gof_ds(monitor_cov)
# plot(eagle_hn, showpoints = FALSE)
# plot(eagle_hn, pdf = TRUE, showpoints = FALSE)
# gof_ds(eagle_hn)
