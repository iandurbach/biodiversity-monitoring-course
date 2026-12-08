# Simulated snow leopard encounters. Run from the course repository root.
# Install once if needed: install.packages("secr")
library(secr)

# 1. Read the data -------------------------------------------------------
sl_cap_data <- read.csv("06_spatial_capture_recapture/class_task/snow_leopard_captures.csv")
sl_trap_data <- read.csv("06_spatial_capture_recapture/class_task/snow_leopard_traps.csv")
head(sl_cap_data)
head(sl_trap_data)
length(unique(sl_cap_data$id))  # individuals detected

# 2. Create the traps and capture-history objects ------------------------
# Coordinates are metres; effort is active camera-days.
sl_traps <- read.traps(
  data = sl_trap_data[, c("trap", "x", "y", "effort")],
  trapID = "trap", detector = "count", binary.usage = FALSE)
sl_ch <- make.capthist(captures = sl_cap_data, traps = sl_traps,
                       fmt = "trapID", noccasions = 1)
summary(sl_ch)
plot(sl_ch, tracks = TRUE)

# 3. Make the fitting mask ----------------------------------------------
sl_mask <- make.mask(traps = sl_traps, buffer = 30000,
                     spacing = 1500, type = "trapbuffer")
plot(sl_mask)
plot(sl_traps, add = TRUE)

# 4. Fit a constant model -----------------------------------------------
sl_mod <- secr.fit(capthist = sl_ch,
                   model = list(D~1, lambda0~1, sigma~1),
                   mask = sl_mask, detectfn = "HHN", trace = FALSE)
sl_mod

# 5. Read the estimates -------------------------------------------------
predict(sl_mod)
# D: animals per hectare; lambda0: encounters per camera-day at the centre;
# sigma: spatial scale in metres. lcl and ucl are 95% confidence limits.
region.N(sl_mod)  # abundance within the fitting mask
# E.N = expected abundance; R.N = estimated realised abundance.
plot(x = sl_mod, limits = TRUE, xval = seq(0, 30000, length = 60))

# 6. Your task ----------------------------------------------------------
# Report density and its 95% interval. Multiply by 10,000 for animals/100 km2.
# Compare R.N with the number of individuals detected. Why do they differ?
# Find an individual detected at several cameras on the capture-history map.
# Why are these spatial recaptures useful?
