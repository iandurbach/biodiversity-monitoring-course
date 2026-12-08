# Simulated desert monitors: a simple line-transect analysis.
library(Distance)

# 1. Read the survey data -------------------------------------------------
monitors <- read.csv("05_distance_sampling/class_task/monitor_line_transects.csv")
head(monitors)
# Usually one row = one animal seen. distance is perpendicular distance (km).
# NA means a completed transect with no sightings. Keep these rows!
# A distance of 0 means an animal was seen on the line.
sum(!is.na(monitors$distance))  # number of animals seen
# Effort is line length (km), repeated beside every sighting.
# Count each transect's length only once.
transects <- unique(monitors[, c("Sample.Label", "Effort")])
sum(transects$Effort)

# 2. Inspect the distances ------------------------------------------------
hist(monitors$distance, breaks = seq(0, 0.04, 0.005),
     xlab = "Perpendicular distance (km)", main = "Simulated monitor sightings")
# Do we see fewer animals farther from the line? Why might that happen?
# Use sightings within 30 m of either side of the line for both models.
width <- 0.03  # 0.03 km = 30 m
abline(v = width, col = "red", lty = 2)

# 3. Fit two detection curves --------------------------------------------
# Distances and line lengths are in km; region area is in km2.
# ds() excludes sightings beyond width but keeps the survey effort.
# "hn" = half-normal; "hr" = hazard-rate. No adjustment terms are added.
monitor_hn <- ds(monitors, truncation = width, key = "hn",
                 adjustment = NULL, optimizer = "R")
monitor_hr <- ds(monitors, truncation = width, key = "hr",
                 adjustment = NULL, optimizer = "R")

# 4. Compare the models and plot their curves -----------------------------
AIC(monitor_hn, monitor_hr)  # lower AIC = more support among these two models
plot(monitor_hn, showpoints = FALSE, nc = 6, main = "Half-normal")
plot(monitor_hr, showpoints = FALSE, nc = 6, main = "Hazard-rate")
# Which curve follows the observed distance pattern better?

# 5. Read abundance and its 95% confidence interval ------------------------
# Start with the half-normal model. If hazard-rate has lower AIC,
# change monitor_hn below to monitor_hr and run this section again.
monitor_N <- monitor_hn$dht$individuals$N
monitor_N[, c("Estimate", "lcl", "ucl")]
# Estimate = estimated number in the whole 100 km2 region.
# lcl and ucl = lower and upper 95% confidence limits.
# This estimates animals available to be seen, not animals hidden in burrows.
# The models assume available animals on the line are always detected.

# 6. Your task -----------------------------------------------------------
# 1. Write one sentence reporting abundance and its 95% confidence interval.
#    Why is this estimate larger than the number of animals seen?
# 2. Change width from 0.03 to 0.025 (25 m) and run sections 3-5 again.
#    Compare AIC only between models fitted with the SAME width.
#    Which model is preferred now? How much does abundance change?
# 3. Would this analysis count monitors that stayed underground throughout
#    the survey? Discuss with your neighbour.
