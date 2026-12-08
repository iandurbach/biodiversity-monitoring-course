# Instructor only: simulate ibex camera surveys in Ala-Archa Nature Park.
# Run from the course repository root. Students read the supplied CSV files.
# Real elevation, slope and park outline are copied from the SDM exercise.
grid <- read.csv("03_occupancy/class_task/environment_grid.csv")
set.seed(42)

# Select 240 different 500 m cells without using past ibex records.
surveys <- grid[sample(nrow(grid), 240), ]
surveys$site_id <- seq_len(nrow(surveys))
# Assign one camera per site, kept in place for five consecutive weeks.
# Random assignment prevents camera type being tied to particular habitat.
surveys$camera_type <- sample(rep(c("A", "B", "C"), each = 80))

# Occupancy (seasonal site use) depends on BOTH elevation and slope.
# These are invented teaching relationships, not local ibex estimates.
psi <- plogis(-1 + 0.065 * surveys$slope_deg -
                2.5 * (surveys$elev_km - 3.2)^2)
z <- rbinom(240, 1, psi)  # one fixed state per site for the whole season

# Camera B is better; A and C have the same true detection probability.
# Probabilities are per week, conditional on site use. All cameras operate
# for seven days each week; there are no false positives or failed cameras.
p <- ifelse(surveys$camera_type == "B", 0.75, 0.30)
surveys$visit1 <- rbinom(240, 1, z * p)
surveys$visit2 <- rbinom(240, 1, z * p)
surveys$visit3 <- rbinom(240, 1, z * p)
surveys$visit4 <- rbinom(240, 1, z * p)
surveys$visit5 <- rbinom(240, 1, z * p)
write.csv(surveys, "03_occupancy/class_task/ibex_surveys.csv", row.names = FALSE)
# Keep simulation truth separate from the student data.
truth <- data.frame(site_id = surveys$site_id, psi = psi, z = z, p = p)
write.csv(truth, "03_occupancy/class_task/instructor/simulation_truth.csv", row.names = FALSE)
