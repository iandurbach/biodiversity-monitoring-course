# Simulated teaching data only: these are NOT records of animals in Kyrgyzstan.
# Run from the course root or from 05_distance_sampling.
module_dir <- if (file.exists("01_distance_sampling.qmd")) {
  "."
} else if (file.exists("05_distance_sampling/01_distance_sampling.qmd")) {
  "05_distance_sampling"
} else stop("Run from the course root or 05_distance_sampling.")
data_dir <- file.path(module_dir, "data")
dir.create(data_dir, showWarnings = FALSE)
set.seed(2026)

# For each completed sample, simulate animals available for visual observation
# within the searched area. The simulation does not model animals in burrows,
# obscured birds, movement, nesting territories, or actual local population size.
# Each sample is a snapshot from an idealised homogeneous available population.
simulate_survey <- function(type, n_samples, effort, area, density,
                            search_distance, scales, habitat, prefix) {
  result <- vector("list", n_samples)
  next_object <- 1L
  for (j in seq_len(n_samples)) {
    covered_km2 <- if (type == "line") {
      2 * search_distance / 1000 * effort[j]
    } else pi * (search_distance / 1000)^2
    n_available <- rpois(1, density * covered_km2)
    # Equal-width strips have equal areas; ring area increases with radius.
    distances <- if (type == "line") runif(n_available, 0, search_distance) else
      search_distance * sqrt(runif(n_available))
    detection <- exp(-distances^2 / (2 * scales[j]^2))
    distances <- distances[rbinom(n_available, 1, detection) == 1]
    n <- length(distances)
    result[[j]] <- data.frame(
      Region.Label = paste0(prefix, "_region"), Area = area,
      Sample.Label = sprintf("%s%03d", prefix, j), Effort = effort[j],
      object = if (n) seq.int(next_object, length.out = n) else NA_integer_,
      distance = if (n) round(distances, 2) else NA_real_,
      habitat = habitat[j], status = "complete")
    next_object <- next_object + n
  }
  do.call(rbind, result)
}

habitats <- rep(c("Open", "Shrubby"), each = 20)
monitors <- simulate_survey("line", 40, rep(2, 40), 100, 30, 40,
                            ifelse(habitats == "Open", 16, 9), habitats, "M")
eagles <- simulate_survey("point", 100, rep(1, 100), 1000, 0.5, 1200,
                          rep(600, 100), rep("Open valley", 100), "E")
write.csv(monitors, file.path(data_dir, "monitor_line_transects.csv"),
          row.names = FALSE, na = "")
write.csv(eagles, file.path(data_dir, "golden_eagle_point_transects.csv"),
          row.names = FALSE, na = "")
cat("Simulated monitor detections:", sum(!is.na(monitors$distance)), "\n")
cat("Simulated eagle detections:", sum(!is.na(eagles$distance)), "\n")
