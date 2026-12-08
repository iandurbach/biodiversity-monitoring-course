# Script # 2 / 5
# ###################################################
# The purpose of this script is to create an secr mask that covers the survey region.
# This script builds a general mask from the union of the Pamir-Alai survey area and a
# buffer around the camera locations, then adds spatial covariates to that mask.
# It also creates the buffered single-session mask used for model fitting.
# Script to run before this one: 01_make_capthist.R
# Script to run after this one: 04_model_fitting.R
# ###################################################

# Packages needed 
library(dplyr)
library(terra)
library(secr)
library(sf)
library(here)
here::i_am("06_spatial_capture_recapture/code/02_make_masks.R")

capthist_file <- here("06_spatial_capture_recapture", "output", "pamir_alai_secr_inputs_capthist.RData")
output_file <- here("06_spatial_capture_recapture", "output", "pamir_alai_secr_inputs_mask.RData")
survey_area_file <- here("06_spatial_capture_recapture", "data", "survey_area", "pamir_alai_kyrgyzstan_utm43.gpkg")
tri_file <- here("06_spatial_capture_recapture", "data", "spatial_covs", "tri_KYRG.tif")

# Load the traps object created in script 01
load(capthist_file)

# User settings for mask spacing and trap buffer distance
mask_spacing <- 1500
mask_buffer <- 25000

###################################################
# 1. Read the survey area and trap data
###################################################

# Read the Pamir-Alai boundary and project it to the UTM CRS used in the analysis
survey_area <- st_read(survey_area_file, quiet = TRUE) %>%
  st_zm() %>%
  st_transform(my_crs) %>%
  st_geometry()

# Turn traps into spatial points and create a buffer around all camera locations
traps_sf <- st_as_sf(traps, coords = c("x", "y"), crs = my_crs)
traps_buffer <- traps_sf %>%
  st_buffer(mask_buffer) %>%
  st_union() %>%
  st_geometry()

# The full region is the union of the Pamir-Alai boundary and the trap buffer
full_region <- st_union(survey_area, traps_buffer)

# Plot to check everything is correct
plot(full_region, border = "white")
plot(survey_area, border = "red", add = TRUE) 
plot(traps_sf, add = TRUE, col = "gray")
plot(full_region, border = "blue", add =TRUE, lty = 2, lwd = 2)

###################################################
# 2. Create the full secr mask
###################################################

# Create a regular grid of candidate mask points over the full region
mask_grid <- st_make_grid(
  st_buffer(full_region, 10000),
  cellsize = c(mask_spacing, mask_spacing),
  what = "centers"
)

# Keep only the grid points falling inside the full region
mask_points <- mask_grid[full_region] %>%
  st_as_sf() %>%
  cbind(st_coordinates(.)) %>%
  st_drop_geometry() %>%
  dplyr::select(x = X, y = Y)

# Convert the point coordinates to a secr mask object
mask <- read.mask(data = mask_points, spacing = mask_spacing)

###################################################
# 3. Add spatial covariates to the mask
###################################################

# Crop before projecting to avoid processing the entire raster.
tri <- rast(tri_file)
crop_region <- project(vect(st_buffer(full_region, mask_spacing * 2)), crs(tri))
tri <- project(crop(tri, crop_region), y = my_crs)
aggregate_factor <- max(1, floor(mask_spacing / max(res(tri))))
tri <- aggregate(tri, fact = aggregate_factor)
names(tri) <- "tri"
mask <- addCovariates(mask, tri)
mask_sf <- st_as_sf(mask, coords = c("x", "y"), crs = my_crs)

# Print missing-value counts and proportions for mask covariates
covariate_missing <- data.frame(
  covariate = names(covariates(mask)),
  n_missing = sapply(covariates(mask), function(x) sum(is.na(x))),
  prop_missing = sapply(covariates(mask), function(x) mean(is.na(x)))
)
print(covariate_missing)
write.csv(covariate_missing, here("06_spatial_capture_recapture", "output", "mask_covariate_missing.csv"),
          row.names = FALSE)

# Stop if more than 20% missing on any covariate
if (any(covariate_missing$prop_missing > 0.2)) {
  stop("At least one mask covariate has more than 20% missing values.")
}

# Fill missing ruggedness values and limit extreme values before standardising.
tri_values <- covariates(mask)$tri
tri_values[is.na(tri_values)] <- mean(tri_values, na.rm = TRUE)
limits <- quantile(tri_values, c(0.005, 0.995))
tri_values <- pmin(pmax(tri_values, limits[1]), limits[2])
scaling_df <- data.frame(cov = "tri", mean = mean(tri_values), sd = sd(tri_values))
covariates(mask)$tri <- tri_values
covariates(mask)$std_tri <- (tri_values - scaling_df$mean) / scaling_df$sd

###################################################
# 4. Create the masks used later in the workflow
###################################################

# Keep a version of the mask restricted to the Pamir-Alai survey area
inside_survey_area <- lengths(st_intersects(mask_sf, survey_area)) > 0
mask_survey_area <- subset(mask, subset = inside_survey_area)

# For model fitting, keep all points within the trap buffer, including those outside Pamir-Alai
inside_buffer <- lengths(st_intersects(mask_sf, traps_buffer)) > 0
mask_model <- subset(mask, subset = inside_buffer)

# Save the trap buffer separately because it is useful for later plotting
all_sess_masks <- traps_buffer

# Save all mask objects needed by later scripts
save(
  mask, mask_survey_area, mask_model,
  mask_spacing, mask_buffer,
  scaling_df,
  survey_area, traps_buffer, all_sess_masks, full_region,
  file = output_file
)
