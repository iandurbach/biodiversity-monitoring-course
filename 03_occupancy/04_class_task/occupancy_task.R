# Simulated ibex camera surveys in real terrain: Ala-Archa Nature Park.
# Run from the course repository root, one numbered section at a time.
# Install once if needed: install.packages(c("unmarked", "terra"))
library(unmarked)
library(terra)
dir.create("03_occupancy/class_task", recursive = TRUE, showWarnings = FALSE)

# 1. Read the camera surveys and environmental covariates ------------------
surveys <- read.csv("03_occupancy/class_task/ibex_surveys.csv")
grid <- read.csv("03_occupancy/class_task/environment_grid.csv")
park <- vect("03_occupancy/class_task/ala_archa.shp")
surveys$camera_type <- factor(surveys$camera_type, levels = c("A", "B", "C"))
y <- as.matrix(surveys[, c("visit1", "visit2", "visit3", "visit4", "visit5")])
# Centre elevation at 3.2 km to make the quadratic model easier to fit.
# This changes coefficient interpretation, not the fitted habitat curve.
surveys$elev_c <- surveys$elev_km - 3.2
grid$elev_c <- grid$elev_km - 3.2
head(surveys)
table(surveys$camera_type)
# One site = a 500 m cell with a camera; one visit = seven operating days.
# 1 = ibex photographed; 0 = camera operated but no ibex photographed.
# A failed camera would be NA, not 0. All cameras work in these data.

# 2. Inspect detection histories and naive occupancy -----------------------
mean(y[, 1])
mean(rowSums(y[, 1:2]) > 0)
mean(rowSums(y[, 1:3]) > 0)
mean(rowSums(y[, 1:4]) > 0)
mean(rowSums(y) > 0)
# More weeks can reveal previously missed sites. All-zero histories can
# still represent sites used by ibex. Keep them in the analysis.
plot(park, col = "grey95", main = "Simulated camera surveys: Ala-Archa")
points(surveys$x, surveys$y, pch = 16, cex = 0.6,
       col = ifelse(rowSums(y) > 0, "red", "grey50"))
legend("topright", c("Detected at least once", "No detections"),
       col = c("red", "grey50"), pch = 16, bty = "n", cex = 0.7)

# 3. Create an unmarkedFrameOccu object -----------------------------------
# Camera type is fixed at each site, so it can go in siteCovs even though
# we use it to model detection. Elevation and slope model occupancy.
umf <- unmarkedFrameOccu(
  y = y,
  siteCovs = data.frame(camera_type = surveys$camera_type,
                       elev_c = surveys$elev_c,
                       slope_deg = surveys$slope_deg)
)
summary(umf)
round(cor(surveys[, c("elev_km", "slope_deg")]), 2)

# 4. Fit and compare occupancy models ------------------------------------
# First formula = detection; second formula = occupancy.
# I(elev_c^2) allows an intermediate elevation optimum.
m1 <- occu(~1           ~1, data = umf)
m2 <- occu(~camera_type ~1, data = umf)
m3 <- occu(~camera_type ~elev_c + I(elev_c^2), data = umf)
m4 <- occu(~camera_type ~elev_c + I(elev_c^2) + slope_deg, data = umf)
fl <- fitList(
  "p(.) psi(.)" = m1,
  "p(camera) psi(.)" = m2,
  "p(camera) psi(elevation)" = m3,
  "p(camera) psi(elevation+slope)" = m4
)
ms <- modSel(fl)
ms  # smaller AIC indicates greater support within this candidate set
# Continue with the full habitat model for the planned mapping exercise.
# Check whether the AIC table supports retaining both habitat covariates.
topmod <- m4
summary(topmod)

# 5. Which camera type detects ibex best? ---------------------------------
cameras <- data.frame(camera_type = factor(c("A", "B", "C"),
                                           levels = c("A", "B", "C")))
detection <- predict(topmod, type = "det", newdata = cameras, appendData = TRUE)
detection
plot(1:3, detection$Predicted, ylim = c(0, 1), xaxt = "n", pch = 16,
     xlab = "Camera type", ylab = "Weekly detection probability, given use")
axis(1, at = 1:3, labels = c("A", "B", "C"))
arrows(1:3, detection$lower, 1:3, detection$upper,
       angle = 90, code = 3, length = 0.05)
# These are p estimates, not occupancy. Camera brands are fictional.

# 6. Interpret the occupancy-elevation relationship -----------------------
curve <- data.frame(elev_km = seq(min(surveys$elev_km), max(surveys$elev_km),
                                 length.out = 100),
                    slope_deg = median(surveys$slope_deg))
curve$elev_c <- curve$elev_km - 3.2
occupancy <- predict(topmod, type = "state", newdata = curve)
plot(curve$elev_km, occupancy$Predicted, type = "l", lwd = 2, ylim = c(0, 1),
     xlab = "Elevation (km)", ylab = "Probability of seasonal site use")
lines(curve$elev_km, occupancy$lower, lty = 2)
lines(curve$elev_km, occupancy$upper, lty = 2)
rug(surveys$elev_km)
# Slope is held at its median. Dashed lines are 95% confidence limits.

# 7. Predict occupancy across the park -----------------------------------
# Use type="state" for psi. No camera type is needed for habitat predictions.
# These are habitat-based predictions, not predictions conditioned on each
# surveyed site's detection history. For mobile ibex, interpret psi as use.
predictions <- predict(topmod, type = "state", newdata = grid)
grid$psi <- predictions$Predicted
grid$lower <- predictions$lower
grid$upper <- predictions$upper
mean(rowSums(y) > 0)  # naive occupancy at the surveyed sites
mean(predict(topmod, type = "state")$Predicted)  # fitted mean at those sites
# Raster coordinates: UTM zone 43N, metres; cells are 500 m.
psi_map <- rast(grid[, c("x", "y", "psi")], type = "xyz", crs = "EPSG:32643")
psi_map <- mask(psi_map, park, touches = FALSE)
plot(psi_map, range = c(0, 1), main = "Ala-Archa: ibex site-use probability")
lines(park, lwd = 2)

# 8. Apply an illustrative threshold -------------------------------------
threshold <- 0.5
range_map <- psi_map >= threshold
plot(range_map, col = c("grey90", "darkgreen"),
     main = "Predicted site use >= 0.5 (simulated)")
lines(park, lwd = 2)
# This threshold is a teaching choice, not a verified range boundary.
# Below-threshold cells are NOT confirmed absences. Keep the probability map.

# 9. Keep an uncertainty map and save the predictions ----------------------
grid$CI_width <- grid$upper - grid$lower
uncertainty <- rast(grid[, c("x", "y", "CI_width")],
                    type = "xyz", crs = "EPSG:32643")
uncertainty <- mask(uncertainty, park, touches = FALSE)
plot(uncertainty, main = "Uncertainty: width of 95% confidence interval")
lines(park, lwd = 2)
