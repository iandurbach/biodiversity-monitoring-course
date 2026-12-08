# Simulated ibex records in real terrain: Ala-Archa Nature Park, Kyrgyzstan.
# Run from the course repository root, one section at a time.
# Install once if needed: install.packages("terra")
library(terra)   # turn our CSV grid into maps
dir.create("04_sdms/class_task", recursive = TRUE, showWarnings = FALSE)

# 1. Read the presence records and environmental covariates ----------------
presence <- read.csv("04_sdms/class_task/ibex_presences.csv")
grid <- read.csv("04_sdms/class_task/environment_grid.csv")
park <- vect("04_sdms/class_task/ala_archa.shp")
head(presence)
head(grid)
plot(park)

# 2. Generate background points and combine with presences -----------------
# Sample 200 cells from the study area; some may also contain presences.
set.seed(42)
background <- grid[sample(nrow(grid), 200), ]
presence$pb <- 1
background$pb <- 0  # background is NOT a surveyed absence
dat <- rbind(presence, background)
table(dat$pb)
plot(dat$x, dat$y, col = ifelse(dat$pb == 1, "red", "grey75"),
     pch = 16, cex = 0.5, asp = 1, xlab = "Easting (m)", ylab = "Northing (m)",
     main = "Simulated records: red = presence; grey = background")

lines(park)

# 3. Split geographically BEFORE fitting ---------------------------------
# West = training; east = test; leave a 500 m gap between them.
# Both labels for a shared cell therefore stay on the same side.
train <- subset(dat, x < 457000)
test <- subset(dat, x >= 457500)
rbind(training = table(train$pb), test = table(test$pb))
abline(v = c(457000, 457500), lty = 2)

# 4. Fit a binomial GLM ---------------------------------------------------
# A squared elevation term allows an intermediate elevation optimum.
glm_fit <- glm(pb ~ elev_km + I(elev_km^2),
               family = binomial(), data = train)
summary(glm_fit)

# 5. Check predictions at withheld locations ------------------------------
test$glm_score <- predict(glm_fit, test, type = "response")

# AUC = fraction of presence/background pairs ranked correctly (ties = half).
p <- test$glm_score[test$pb == 1]
b <- test$glm_score[test$pb == 0]
glm_auc <- mean(outer(p, b, ">") + 0.5 * outer(p, b, "=="))
round(glm_auc, 3)

boxplot(glm_score ~ pb, data = test, names = c("Background", "Presence"),
        main = "GLM: withheld data", ylab = "GLM score")
# AUC 0.5 = chance ranking; 1 = perfect ranking, NOT percent correct.

# 6. Interpret the GLM: vary elevation ------------------------------------
curve <- data.frame(elev_km = seq(min(train$elev_km), max(train$elev_km),
                                 length.out = 100))
curve$score <- predict(glm_fit, curve, type = "response")
plot(curve$elev_km, curve$score, type = "l", lwd = 2,
     xlab = "Elevation (km)", ylab = "GLM presence-background score")
rug(train$elev_km[train$pb == 1])
# Where is the peak? This is an association, not proof of a causal effect.

# 7. Predict for every grid cell and plot the generated map ----------------
grid$glm_score <- predict(glm_fit, grid, type = "response")

# Turn the CSV grid into a raster, then mask to the park boundary.
# Coordinates are UTM zone 43N (EPSG:32643), in metres; cells are 500 m.
maps <- rast(grid[, c("x", "y", "glm_score")],
             type = "xyz", crs = "EPSG:32643")
maps <- mask(maps, park, touches = FALSE)
plot(maps, main = "Ala-Archa: simulated ibex habitat score")
lines(park, lwd = 2)

# Scores describe relative suitability, not occupancy probability or abundance.
# Discuss: where would you survey next to check these maps?

# 8. Your task: fit the model again using BOTH covariates -------------------
# Presences were simulated using elevation AND slope. The worked model
# above only uses elevation; slope_deg is already in train, test and grid.
# 1. Check the correlation between elev_km and slope_deg in train.
# 2. Fit a second GLM, adding slope_deg to the existing formula.
#    Keep the elevation terms and use the same training/background records.
# 3. Predict on the same test data and calculate AUC for the second model.
#    Compare its score boxplot with the elevation-only model.
# 4. Plot an elevation response curve, holding slope at its training median.
# 5. Predict over grid and plot the new map with the park outline.
#    Where does adding slope change the predictions? Did test ranking improve?
