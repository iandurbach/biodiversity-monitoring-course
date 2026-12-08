library(Distance)

# 1. Read detections
args <- commandArgs(trailingOnly = TRUE)
data_file <- "monitor_game_results.csv"
if (length(args) > 0) {
  data_file <- args[1]
} else if (!file.exists(data_file)) {
  data_file <- file.path("05_distance_sampling", "03_game", data_file)
}
if (!file.exists(data_file)) stop("Data file not found: ", data_file)
monitors <- read.csv(data_file)
if (all(c("detected", "distance_mm") %in% names(monitors))) {
  monitors <- subset(monitors, detected == 1)
  monitors$distance <- monitors$distance_mm
}
head(monitors)

# 2. Inspect distances
hist(monitors$distance, breaks = seq(0, 100, 20),
     xlab = "Distance (mm)", main = "Game detections")

# 3. Fit half-normal and hazard-rate models
monitor_hn <- ds(monitors, key = "hn", adjustment = NULL, truncation = 81)
monitor_hr <- ds(monitors, key = "hr", adjustment = NULL, truncation = 81)

# 4. Compare AIC 
aic <- AIC(monitor_hn, monitor_hr)
print(aic)

# 5. Plot detection functions
plot(monitor_hn, showpoints = FALSE, nc = 6, main = "Half-normal")
plot(monitor_hr, showpoints = FALSE, nc = 6, main = "Hazard-rate")

# 6. Estimate abundance and 95% CI from best model
models <- list(monitor_hn, monitor_hr)
best_model <- models[[which.min(aic$AIC)]]
monitor_N <- best_model$dht$individuals$N
if (!is.null(monitor_N)) {
  print(monitor_N[, c("Estimate", "lcl", "ucl", "cv")])
}

