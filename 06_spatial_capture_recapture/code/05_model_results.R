# Script # 5 / 5
# ###################################################
# The purpose of this script is to summarise fitted models and make simple maps
# of the survey region and predicted activity-centre density.
# Script to run before this one: 04_model_fitting.R
# Script to run after this one: none
# ###################################################

# Packages needed 
library(dplyr)
library(secr)
library(sf)
library(ggplot2)
library(MASS)
library(here)
here::i_am("06_spatial_capture_recapture/code/05_model_results.R")

source(here("06_spatial_capture_recapture", "code", "more-utilities.R"))

results_dir <- here("06_spatial_capture_recapture", "output", "results")
capthist_file <- here("06_spatial_capture_recapture", "output", "pamir_alai_secr_inputs_capthist.RData")
mask_file <- here("06_spatial_capture_recapture", "output", "pamir_alai_secr_inputs_mask.RData")
models_file <- here("06_spatial_capture_recapture", "output", "pamir_alai_fitted_models.RData")

dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

###################################################
# 1. Load fitted models and masks
###################################################

# Load the objects created in earlier scripts
load(capthist_file)
load(mask_file)
load(models_file)

# Put fitted models in one named list for easy looping
fitted_models <- list(
  m0 = m0,
  m1 = m1,
  m3 = m3,
  m4 = m4
)

# Record convergence and covariance diagnostics for this illustrative subset.
model_diagnostics <- bind_rows(lapply(names(fitted_models), function(n) {
  fit <- fitted_models[[n]]
  data.frame(model = n, optimiser_code = fit$fit$code,
             covariance_positive_definite = all(is.finite(fit$beta.vcv)) &&
               min(eigen(fit$beta.vcv, symmetric = TRUE, only.values = TRUE)$values) > 0)
}))
model_diagnostics$uncertainty_reliable <- with(model_diagnostics,
  optimiser_code %in% c(1, 2) & covariance_positive_definite)
write.csv(model_diagnostics, file.path(results_dir, "pamir_alai_model_diagnostics.csv"),
          row.names = FALSE)

# Mask to use when estimating abundance and density, and maps
extrap_mask <- mask_survey_area

# `mask_model` was used for fitting, but abundance is extrapolated to `extrap_mask`
survey_area_km2 <- nrow(extrap_mask) * attr(extrap_mask, "area") / 100

###################################################
# 2. Write a descriptive survey summary
###################################################

# Use the model-fitting mask, including its buffer, not the reporting mask.
session_ch <- ch
session_mask <- mask_model
start_date <- survey_start
end_date <- survey_end

# Sum over occasions to get an individual-by-camera count matrix.
detections_by_camera <- apply(session_ch, c(1, 3), sum)
detections_per_individual <- rowSums(detections_by_camera)
# Each additional camera visited contributes one spatial recapture.
spatial_recaptures <- rowSums(detections_by_camera > 0) - 1

# For example, "1(3), 2(5)" means three animals detected once and five twice.
detection_frequencies <- table(detections_per_individual)
detection_summary <- paste0(
  names(detection_frequencies), "(", as.integer(detection_frequencies), ")",
  collapse = ", "
)

# Count cameras with positive usage; effort is in camera-days.
camera_effort <- rowSums(usage(traps(session_ch)))
n_cameras <- sum(camera_effort > 0)
total_effort <- sum(camera_effort)
survey_days <- as.numeric(end_date - start_date) + 1

# Equal-area mask cells: their centroid is the mean of their UTM coordinates.
# Transform that point to WGS84 and report latitude, longitude.
centroid <- st_sfc(
  st_point(c(mean(session_mask$x), mean(session_mask$y))), crs = my_crs
) %>% st_transform(4326) %>% st_coordinates()

# secr stores mask-cell area in hectares. ORL uses straight-line distances
# in metres, including zero for animals seen at only one camera location.
survey_summary <- data.frame(
  "Session" = as.character(unique(capts$session)),
  "Location" = sprintf("%.5f, %.5f", centroid[1, 2], centroid[1, 1]),
  "Start date" = start_date,
  "End date" = end_date,
  "Number of cameras" = n_cameras,
  "Total effort" = total_effort,
  "% active" = 100 * total_effort / (n_cameras * survey_days),
  "Habitat mask area (km2)" = nrow(session_mask) * attr(session_mask, "area") / 100,
  "Number of individuals" = nrow(session_ch),
  "Number of detections" = sum(detections_per_individual),
  "Number of spatial recaptures" = sum(spatial_recaptures),
  "Proportion with spatial recaptures" = mean(spatial_recaptures > 0),
  "Detections per individual" = detection_summary,
  "Mean ORL (km)" = mean(ORL(session_ch)$ORL) / 1000,
  check.names = FALSE
)
print(survey_summary)
write.csv(survey_summary,
          here("06_spatial_capture_recapture", "output", "pamir_alai_descriptive_summary.csv"),
          row.names = FALSE)

###################################################
# 3. Make a table of AIC, abundance, and density
###################################################

# Function to extract abundance estimates from secr's region.N
# abundance = E.N (expected abundance) or R.N (realised abundance)
extract_abundance = function(model_name, abundance = c("E.N")) {
  rn <- region.N(fitted_models[[model_name]], region = extrap_mask)
  data.frame(
    modelname = model_name,
    estimate = rn[abundance, "estimate"],
    SE.estimate = rn[abundance, "SE.estimate"],
    lcl = rn[abundance, "lcl"],
    ucl = rn[abundance, "ucl"]
  )
}

# Estimate abundance for each fitted model over the survey area
abundance_table <- lapply(
  names(fitted_models),
  extract_abundance
) %>%
  bind_rows() 

# Add density = abundance / area
abundance_table <- abundance_table %>%
  mutate(
    D = estimate / survey_area_km2,
    Dlcl = lcl / survey_area_km2,
    Ducl = ucl / survey_area_km2,
    CV = 100 * SE.estimate / estimate
  )

# Add AIC results and combine them with abundance and density
aic_table <- AIC(m0, m1, m3, m4, criterion = "AICc") %>%
  mutate(modelname = row.names(.)) %>%
  left_join(abundance_table, by = "modelname")

# Flag unstable fits and suppress their unsupported confidence intervals.
aic_table <- aic_table %>%
  left_join(model_diagnostics, by = c("modelname" = "model"))
for (col in c("lcl", "ucl", "Dlcl", "Ducl", "CV")) {
  aic_table[[col]][!aic_table$uncertainty_reliable] <- NA_real_
}

# Save the combined summary table
write.csv(
  aic_table %>%
    dplyr::select(modelname, model, AIC, AICc, dAICc, AICcwt, estimate, lcl, ucl, D, Dlcl, Ducl, CV, optimiser_code, covariance_positive_definite, uncertainty_reliable),
  file = file.path(results_dir, "pamir_alai_results_abundance_AIC.csv"),
  row.names = FALSE
)

# Use the model with the lowest AICc for the density surface map
best_model_name <- aic_table$modelname[which.min(aic_table$AICc)]
best_model <- fitted_models[[best_model_name]]

###################################################
# 4. Make a map of the survey region
###################################################

# Convert traps and the survey area boundary to sf objects for plotting
traps_sf <- st_as_sf(traps, coords = c("x", "y"), crs = my_crs)
survey_area_sf <- st_as_sf(survey_area)

# Plot the Pamir-Alai boundary, the trap-buffer region, and the camera locations
survey_region_plot <- ggplot() +
  geom_sf(data = survey_area_sf, fill = NA, colour = "black", linewidth = 0.5) +
  geom_sf(data = st_as_sf(all_sess_masks), fill = NA, colour = "firebrick", linewidth = 0.4, linetype = 2) +
  geom_sf(data = traps_sf, colour = "black", size = 1.1) +
  labs(x = NULL, y = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid = element_blank())

###################################################
# 5. Predict and map density over Pamir-Alai
###################################################

# User sets the model to make plot for
# Use the AICc-preferred model for the selected TRI teaching example.
map_model <- best_model

# Predict density over the Pamir-Alai survey area
pred_surface <- predictDsurface(map_model, mask = extrap_mask, cl.D = FALSE)

# Convert mask points to square cells so the predicted density is easier to plot
density_cells <- st_as_sf(data.frame(extrap_mask), coords = c("x", "y"), crs = my_crs)
density_cells <- st_buffer(
  density_cells,
  dist = attr(extrap_mask, "spacing") / 2,
  endCapStyle = "SQUARE",
  nQuadSegs = 1
)

# Convert density from animals per hectare to animals per 100 km2
density_cells$D_per_100km2 <- covariates(pred_surface)[, "D.0"] * 10000

# Plot predicted density together with the survey boundary and trap locations
density_plot <- ggplot() +
  geom_sf(data = density_cells, aes(fill = D_per_100km2), colour = NA, alpha = 0.85) +
  geom_sf(data = survey_area_sf, fill = NA, colour = "black", linewidth = 0.5) +
  geom_sf(data = traps_sf, colour = "black", size = 0.8) +
  scale_fill_viridis_c(name = expression("Density / 100 km"^2), option = "D") +
  labs(x = NULL, y = NULL, title = "Predicted density") +
  theme_bw(base_size = 12) +
  theme(panel.grid = element_blank(), legend.position = "bottom")

# Save survey and density maps
ggsave(
  filename = file.path(results_dir, "pamir_alai_survey_region.png"),
  plot = survey_region_plot,
  width = 7,
  height = 5,
  dpi = 200
)

ggsave(
  filename = file.path(results_dir, "pamir_alai_predicted_density.png"),
  plot = density_plot,
  width = 7,
  height = 5,
  dpi = 200
)

# Save the predicted density surface as a shapefile for later mapping
st_write(
  density_cells %>% dplyr::select(D_per_100km2),
  dsn = file.path(results_dir, "pamir_alai_predicted_density.shp"),
  delete_layer = TRUE,
  quiet = TRUE
)

###################################################
# 6. Plot effects of any covariate on density
###################################################

# User sets the model to make plot for
# Use the same AICc-preferred model for covariate-effect plots.
covplot_model <- best_model

# Identify which covariates appear in the density part of the chosen model
model_covs <- covplot_model$betanames
dens_covs <- sub("^D\\.", "", model_covs[grepl("^D\\.", model_covs)])
dens_covs

# User sets the density covariate to plot.
# Any other density covariates in the same model will be held constant.
focal_cov = "std_tri"
focal_cov_full_name = "Terrain ruggedness index"

# Stop if the chosen covariate is not actually used in the density model
if (!(focal_cov %in% dens_covs)) {
  stop("focal_cov must be a density covariate in chosen model.")
}

# Build a sequence of values for the focal covariate across its range in the
# extrapolation mask. These values will form the x-axis of the plot.
newdata <- data.frame(
  focal_values = seq(
    min(covariates(extrap_mask)[, focal_cov], na.rm = TRUE),
    max(covariates(extrap_mask)[, focal_cov], na.rm = TRUE),
    length.out = min(500, nrow(extrap_mask))
  )
)
names(newdata)[1] <- focal_cov

# Keep track of both the model-scale covariate name and the version to display
# on the plot. If the model uses a standardized covariate, the plot can still
# show the original unstandardized values for easier interpretation.
focal_cov_unstd <- sub("^std_", "", focal_cov)
plot_cov <- focal_cov

# If the focal covariate is standardized, also create the original-scale
# version so the x-axis is easier to interpret.
if (startsWith(focal_cov, "std_") && focal_cov_unstd %in% scaling_df$cov) {
  focal_mean <- scaling_df[scaling_df$cov == focal_cov_unstd, "mean"]
  focal_sd <- scaling_df[scaling_df$cov == focal_cov_unstd, "sd"]
  newdata[[focal_cov_unstd]] <- newdata[[focal_cov]] * focal_sd + focal_mean
  plot_cov <- focal_cov_unstd
}

# For any additional density covariates in the model, hold them constant across
# the plot. Continuous covariates are set to their mean and lower-cardinality
# covariates are set to their most common value.
other_dens_covs <- setdiff(dens_covs, focal_cov)
  
for (covname in other_dens_covs) {
  x <- covariates(extrap_mask)[, covname]
  x <- x[!is.na(x)]
  
  # Use the mean for continuous covariates
  if (is.numeric(x) && length(unique(x)) > 5) {
    newdata[[covname]] <- mean(x)
  } else {
    # Use the mode for categorical or low-cardinality covariates
    x_unique <- unique(x)
    x_mode <- x_unique[which.max(tabulate(match(x, x_unique)))]
    newdata[[covname]] <- x_mode
  }
}

# Predicted densities at different levels of focal covariate.
# Use a temporary mask so predictDsurface can evaluate the density model
# using the same type of object as in the fitted analysis.
pred_mask <- subset(extrap_mask, subset = 1:nrow(newdata))

# Replace the covariate values in the temporary mask with the values we want
# to predict over
for (covname in names(newdata)) {
  covariates(pred_mask)[, covname] <- newdata[[covname]]
}

# Predict density and convert to animals per 100 km2 for plotting
valid_uncertainty <- all(is.finite(covplot_model$beta.vcv)) &&
  min(eigen(covplot_model$beta.vcv, symmetric = TRUE, only.values = TRUE)$values) > 0 &&
  (is.null(covplot_model$fit$code) || covplot_model$fit$code %in% c(1, 2))
tmp <- predictDsurface(covplot_model, mask = pred_mask, cl.D = valid_uncertainty)
newdata$est <- 10000 * covariates(tmp)[, "D.0"]
if (valid_uncertainty) {
  newdata$lcl <- 10000 * covariates(tmp)[, "lcl.0"]
  newdata$ucl <- 10000 * covariates(tmp)[, "ucl.0"]
} else {
  warning("Density-effect model has unreliable uncertainty; drawing point estimates only.")
  newdata$lcl <- newdata$ucl <- NA_real_
}

# Set an upper y-axis limit for the plot
ymax = if (valid_uncertainty) min(max(newdata$est * 2), max(newdata$ucl)) else max(newdata$est * 2)

# Extract covariate values on mask and extrapolation region to see if you 
# are extrapolating into new covariate spaces
x_surveyed <- data.frame(xt = c(covariates(mask_model)[, plot_cov]))
x_full <- data.frame(xt = c(covariates(extrap_mask)[, plot_cov]))

# Plot fitted density against the focal covariate. Rugs at the top and bottom
# show where covariate values occur in the fitting mask and full extrapolation
# mask, which helps identify extrapolation beyond the sampled covariate range.
pD = newdata %>% 
  ggplot(aes(x = .data[[plot_cov]], y = est)) + 
  geom_line(colour = "black") +
  geom_ribbon(aes(ymin = lcl, ymax = ucl), fill = "grey70", colour = NA, alpha = 0.5, na.rm = TRUE) + 
  geom_rug(data = x_full, inherit.aes = FALSE, aes(x = xt), sides = "b", alpha = 0.1, size = 0.25) +
  geom_rug(data = x_surveyed, inherit.aes = FALSE, aes(x = xt), sides = "t", alpha = 0.1, size = 0.25) +
  labs(x = focal_cov_full_name, y = bquote("Density / 100km"^2),
       caption = if (!valid_uncertainty) "Illustrative point estimates only: camera-type fit is unstable.") +
  theme_bw(base_size = 14) +
  coord_cartesian(ylim = c(0, ymax)) +
  theme(panel.grid = element_blank(), 
        strip.background = element_rect(fill = "white")
  )

# Display the density covariate plot in the plotting window
pD

# Save the density covariate plot for later reference
ggsave(file.path(results_dir, "pamir_alai_Dcovs.png"), pD, width=9, height=3.5, dpi = 300)

###################################################
# 7. Plot effects of any covariates on detection
###################################################

# Keep the camera-type demonstration even if the preferred density model is m1.
detplot_model <- m4
model_covs <- detplot_model$betanames

# Identify which covariates appear in the encounter rate part of the chosen model
lam0_covs <- sub("^lambda0\\.", "", model_covs[grepl("^lambda0\\.", model_covs)])
lam0_covs

# User sets possible values for any lambda0 covariates
# In same order as lam0_covs
# For m4, 0 = B (reference), 1 = A.
# First baseline plot
lam0_covs_vals <- c(0)

# Stop if the user has not supplied one value per lambda0 covariate
if (length(lam0_covs_vals) != length(lam0_covs)) {
  stop("lam0_covs_vals must be the same length as lam0_covs.")
}

# Calculate the encounter rate function for the chosen
# model and the user-specified lambda0 covariate values
ecd <- plot_detfunction(
  model = detplot_model,
  nd = 100,
  nbins = 25,
  lam0_covs_vals = lam0_covs_vals
)

# Plot fitted encounter rate curve and its confidence interval
ec1 = ggplot() +
  geom_line(data = ecd$detfun,
            aes(x = d/1000, y = e.est), linewidth = 1.1) +
  geom_ribbon(data = ecd$detfun,
              aes(x = d/1000, ymin = e.lcl, ymax = e.ucl),
              alpha = .2, na.rm = TRUE) +
  xlab("Distance (km)") + ylab("Encounters per day") +
  labs(caption = if (all(is.na(ecd$detfun$e.lcl)))
    "Illustrative point estimates only: camera-type fit is unstable.") + 
  theme_bw(base_size = 14) +
  theme(panel.grid = element_blank(),
        strip.background = element_rect(fill = "white"))

# Display the plot in the plotting window
ec1

# Save the detection covariate plot for later reference
ggsave(file.path(results_dir, "pamir_alai_Ecovs_B.png"), ec1, width=9, height=4.5, dpi = 300)

# Now camera type A
lam0_covs_vals <- c(1)

# Stop if the user has not supplied one value per lambda0 covariate
if (length(lam0_covs_vals) != length(lam0_covs)) {
  stop("lam0_covs_vals must be the same length as lam0_covs.")
}

# Calculate the encounter-rate function for the chosen
# model and the user-specified lambda0 covariate values
ecd <- plot_detfunction(
  model = detplot_model,
  nd = 100,
  nbins = 25,
  lam0_covs_vals = lam0_covs_vals
)

# Plot fitted encounter-rate curve and its confidence interval
ec1 = ggplot() +
  geom_line(data = ecd$detfun,
            aes(x = d/1000, y = e.est), linewidth = 1.1) +
  geom_ribbon(data = ecd$detfun,
              aes(x = d/1000, ymin = e.lcl, ymax = e.ucl),
              alpha = .2, na.rm = TRUE) +
  xlab("Distance (km)") + ylab("Encounters per day") +
  labs(caption = if (all(is.na(ecd$detfun$e.lcl)))
    "Illustrative point estimates only: camera-type fit is unstable.") + 
  theme_bw(base_size = 14) +
  theme(panel.grid = element_blank(),
        strip.background = element_rect(fill = "white"))

# Display the plot in the plotting window
ec1

# Save the detection covariate plot for later reference
ggsave(file.path(results_dir, "pamir_alai_Ecovs_A.png"), ec1, width=9, height=4.5, dpi = 300)
