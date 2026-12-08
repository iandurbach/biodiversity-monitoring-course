# Instructor only: simulate ibex presences using TWO real terrain covariates.
# Run from the course repository root. Students read the supplied CSV files.
# prepare_geography.R creates the environmental CSV; no downloads needed here.
grid <- read.csv("04_sdms/class_task/environment_grid.csv")
set.seed(42)
# Hypothesis for teaching: intermediate elevations and steeper terrain.
# These effects are invented, not estimated relationships for Ala-Archa ibex.
# Constant recording effort; these are record probabilities, not abundance.
record_probability <- plogis(-2 + 0.07 * grid$slope_deg -
                             3 * (grid$elev_km - 3.2)^2)
presence <- grid[rbinom(nrow(grid), 1, record_probability) == 1, ]
write.csv(presence, "04_sdms/class_task/ibex_presences.csv", row.names = FALSE)
