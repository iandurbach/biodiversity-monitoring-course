# Instructor preparation; run from the 06_spatial_capture_recapture folder.
# Students need only secr, the practical CSVs and the prepared survey-region RDS.
# Local camera coordinates and raster TRI; simulated single-occasion counts.
library(secr)
library(terra)
dir.create("data/practical", recursive = TRUE, showWarnings = FALSE)
td <- read.csv("data/traps.csv")[, c("trapID", "x", "y")]
names(td)[1] <- "trap"
# Reproducible detector covariates and camera-day effort.
set.seed(20261021)
td$effort <- 90L
short_effort <- sample(seq_len(nrow(td)), 6)
td$effort[short_effort] <- sample(70:89, length(short_effort))
td$camera_type <- sample(rep(c("A", "B"), length.out = nrow(td)))
td$d2water <- sample(100:10000, nrow(td))
tr <- read.traps(data = td[, c("trap", "x", "y", "effort")],
                 trapID = "trap", detector = "count", binary.usage = FALSE)
covariates(tr) <- data.frame(camera_type = factor(td$camera_type),
                             d2water = td$d2water)
# Extend the state space to suit the larger movement scale (sigma = 6.5 km).
ma <- make.mask(tr, buffer = 30000, spacing = 1500)
r <- rast("data/spatial_covs/tri_KYRG.tif")
stopifnot(same.crs(r, "EPSG:32643"))
# Actual raster cell values at mask points, without aggregation or imputation.
tri_raw <- extract(r, as.data.frame(ma))[, 2]
stopifnot(all(is.finite(tri_raw)))
tri_mean <- mean(tri_raw)
tri_sd <- sd(tri_raw)
covariates(ma) <- data.frame(tri = tri_raw)
# lambda0 is per camera-day: 4 expected centre encounters over 90 days.
# Exactly 30 animals in the full mask. Relative density increases with TRI.
# Standardization is used only to define simulation weights, not student data.
weights <- exp(1.0 * (tri_raw - tri_mean) / tri_sd)
density <- 30 * weights / sum(weights) / attr(ma, "area")
pop <- sim.popn(D = density, core = ma, model2D = "IHP", Ndist = "fixed", Nbuffer = 30,
                covariates = NULL, seed = 20261019)
stopifnot(nrow(pop) == 30)
ch <- sim.capthist(tr, popn = pop, detectfn = "HHN",
                  detectpar = list(lambda0 = 4 / 90, sigma = 6500),
                  noccasions = 1, binomN = 0, renumber = FALSE, seed = 20261020)
idx <- which(ch > 0, arr.ind = TRUE)
# One CSV row per encounter, including repeat encounters at the same camera.
idx <- idx[rep(seq_len(nrow(idx)), times = ch[idx]), , drop = FALSE]
cd <- data.frame(session = 1, id = sprintf("SL%02d", as.integer(dimnames(ch)[[1]][idx[, 1]])),
                 occasion = 1, trap = rownames(tr)[idx[, 3]])
# Check CSV reconstruction preserves every count and its animal/camera identity.
check <- make.capthist(cd, tr, fmt = "trapID", noccasions = 1)
stopifnot(identical(unname(as.vector(ch)), unname(as.vector(check))))
write.csv(td, "data/practical/snow_leopard_traps.csv", row.names = FALSE)
write.csv(cd, "data/practical/snow_leopard_captures.csv", row.names = FALSE)
write.csv(data.frame(ma, tri = tri_raw),
          "data/practical/snow_leopard_mask.csv", row.names = FALSE)
write.csv(data.frame(mean = tri_mean, sd = tri_sd),
          "data/practical/tri_scaling.csv", row.names = FALSE)
write.csv(data.frame(id = sprintf("SL%02d", seq_len(nrow(pop))), pop),
          "data/practical/simulated_activity_centres.csv",
          row.names = FALSE)
write.csv(data.frame(population = nrow(pop), detected = nrow(ch),
                     encounters = sum(ch), lambda0 = 4 / 90, sigma = 6500,
                     covariate_seed = 20261021,
                     buffer = 30000, spacing = 1500,
                     population_seed = 20261019, encounter_seed = 20261020),
          "data/practical/simulation_settings.csv", row.names = FALSE)
print(summary(ch))
cat("Full-mask population:", nrow(pop), "\n")
print(summary(tri_raw))

# Full Pamir-Alai reporting region, prepared separately from the fitting mask.
# Retain the original raster scale used by the fitted D ~ tri model.
survey_area <- sf::st_read(
  "data/survey_area/pamir_alai_kyrgyzstan_utm43.gpkg", quiet = TRUE)
stopifnot(sf::st_crs(survey_area)$epsg == 32643)
pamir_alai_region <- make.mask(tr, type = "polygon", poly = survey_area,
                               spacing = 1500)
region_tri <- extract(r, as.data.frame(pamir_alai_region))[, 2]
stopifnot(all(is.finite(region_tri)))
covariates(pamir_alai_region) <- data.frame(tri = region_tri)
saveRDS(pamir_alai_region, "data/practical/pamir_alai_region.rds")
cat("Full Pamir-Alai reporting region:", nrow(pamir_alai_region),
    "mask points;", nrow(pamir_alai_region) * attr(pamir_alai_region, "area") / 100,
    "km2\n")
