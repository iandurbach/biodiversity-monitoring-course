# Otter occupancy practical: single-season analysis and multi-season extension
# Companion to 02_occupancy_practical.qmd; all data are hypothetical.
# Run from the repository root or from the 03_occupancy directory.
# Install once if needed: install.packages("unmarked")
#
# SECTION 1 simulates three seasons and saves the input CSV files.
# If the CSV files are supplied/already saved, SKIP SECTION 1 and run SECTION 2.
# When running the whole script, set simulate_data <- FALSE to skip simulation.
# SECTION 2 reads the CSV files and analyses season 1 only.
# SECTION 3 uses all three seasons. Neither analysis needs simulated true states.

library(unmarked)
data_dir <- if (dir.exists("03_occupancy")) "03_occupancy" else "."
survey_file <- file.path(data_dir, "data/otter_surveys_simulated.csv")
network_file <- file.path(data_dir, "data/otter_network_simulated.csv")
simulate_data <- TRUE

# SECTION 1: OPTIONAL -- simulate data and save the inputs -------------------
if (simulate_data) {
  set.seed(1) # same data as the slide deck
  M <- 100   # fixed 600 m shoreline transects
  J <- 3     # repeat visits within one short season

  # True seasonal site use increases with riparian cover (%).
  beta0 <- -3
  beta1 <- 0.06
  cover <- sort(round(runif(M, 0, 100), 1))
  psi <- plogis(beta0 + beta1 * cover)
  z <- rbinom(M, 1, psi)

  # High-flow days in the preceding week reduce sign detection.
  alpha0 <- 1.5
  alpha1 <- -0.86
  highFlow <- array(round(runif(M * J, 0, 7)), dim=c(M, J))
  p <- plogis(alpha0 + alpha1 * highFlow)
  y <- matrix(NA, nrow=M, ncol=J)
  for (j in 1:J) {
    y[, j] <- rbinom(M, 1, z * p[, j])
  }

  # Additional seasons: keep season 1 exactly as simulated above.
  # Restore the RNG afterwards so existing jittered figures also stay unchanged.
  rng.season1 <- .Random.seed
  set.seed(42)
  nseasons <- 3
  gamma <- 0.20   # gain of site use between seasons
  epsilon <- 0.10 # loss of site use between seasons
  z.ms <- matrix(NA, nrow=M, ncol=nseasons)
  z.ms[, 1] <- z
  y.ms <- matrix(NA, nrow=M, ncol=J * nseasons)
  flow.ms <- matrix(NA, nrow=M, ncol=J * nseasons)
  y.ms[, 1:J] <- y
  flow.ms[, 1:J] <- highFlow
  for (season in 2:nseasons) {
    previous <- z.ms[, season - 1]
    prob.use <- previous * (1 - epsilon) + (1 - previous) * gamma
    z.ms[, season] <- rbinom(M, 1, prob.use)
    for (visit in 1:J) {
      column <- (season - 1) * J + visit
      flow.ms[, column] <- round(runif(M, 0, 7))
      p.visit <- plogis(alpha0 + alpha1 * flow.ms[, column])
      y.ms[, column] <- rbinom(M, 1, z.ms[, season] * p.visit)
    }
  }
  season.visit <- paste0("S", rep(1:nseasons, each=J), "V", rep(1:J, nseasons))
  colnames(y.ms) <- colnames(flow.ms) <- season.visit
  .Random.seed <- rng.season1

  # One row per site: three detection columns, cover, three flow columns.
  # 1 = confirmed fresh otter signs; 0 = completed search without signs.
  # A missed visit would be NA, not 0 (all visits are completed here).
  occdata <- data.frame(y=y, cover=cover, highFlow=highFlow)
  # Preserve the first-season columns and append clearly named later seasons.
  surveys <- occdata
  for (season in 2:nseasons) {
    for (visit in 1:J) {
      column <- (season - 1) * J + visit
      surveys[[paste0("y.S", season, "V", visit)]] <- y.ms[, column]
      surveys[[paste0("highFlow.S", season, "V", visit)]] <- flow.ms[, column]
    }
  }
  write.csv(surveys, survey_file, row.names=FALSE)

  # Schematic network: each segment is one fixed-length river site.
  network <- do.call(rbind, lapply(1:5, function(branch) {
    t <- seq(0, 1, length.out = 41)
    if (branch == 1) {
      x <- 10 * t
      yy <- 2 + 0.25 * sin(x)
    } else {
      junction <- c(2, 4, 6, 8)[branch - 1]
      side <- c(1, -1, 1, -1)[branch - 1]
      x <- junction + 1.5 * (1 - t)
      yy <- 2 + 0.25 * sin(junction) + side * 3 * (1 - t) +
        0.2 * sin(pi * t)
    }
    data.frame(x = x[-41], yy = yy[-41],
               xend = x[-1], yend = yy[-1])
  }))
  # Hypothetical habitat coverage, confined to the sampled range.
  network$cover <- min(cover) + diff(range(cover)) *
    (rank(network$x + sin(network$yy), ties.method = "first") - 1) /
    (nrow(network) - 1)
  # Link the existing simulated survey rows to 100 distinct network sites.
  # Spread their locations across the habitat gradient; no new survey data.
  survey.rows <- order(network$cover)[round(seq(1, nrow(network), length.out=M))]
  network$surveyed <- FALSE
  network$surveyed[survey.rows] <- TRUE
  network$cover[survey.rows] <- cover
  # Relate survey-data row numbers to network segments; NA = not surveyed.
  network$survey_row <- NA_integer_
  network$survey_row[survey.rows] <- seq_len(M)
  write.csv(network, network_file, row.names=FALSE)
  cat("Saved simulated surveys and network to", data_dir, "\n")
  cat("True occupied sites (simulation only):", sum(z), "\n")
}

# SECTION 2: ANALYSIS -- start here when input CSV files are supplied ---------
# These reads are required even when you have just run the simulation.
surveys <- read.csv(survey_file)
# Extract season 1 in exactly the same format as the original practical.
occdata <- surveys[, c("y.1", "y.2", "y.3", "cover",
                      "highFlow.1", "highFlow.2", "highFlow.3")]
network <- read.csv(network_file)
print(head(occdata))

# Observed (naive) occupancy does not account for missed detections.
y <- as.matrix(occdata[, c("y.1", "y.2", "y.3")])
cover <- occdata$cover
highFlow <- as.matrix(occdata[, c("highFlow.1", "highFlow.2", "highFlow.3")])
detected <- rowSums(y, na.rm=TRUE) > 0
completed <- rowSums(!is.na(y)) > 0
cat("Sites with detected signs:", sum(detected), "\n")
cat("Naive occupancy:", mean(detected[completed]), "\n")

# Organise observations, site covariates and visit covariates.
umf <- unmarkedFrameOccu(
  y=y,
  siteCovs=data.frame(cover=cover),
  obsCovs=list(highFlow=highFlow)
)
print(summary(umf))

# Fit the four candidate models: detection formula first, occupancy second.
m1 <- occu(~1        ~1,     data=umf)
m2 <- occu(~highFlow ~1,     data=umf)
m3 <- occu(~1        ~cover, data=umf)
m4 <- occu(~highFlow ~cover, data=umf)

# Compare models with AIC and select the first-ranked model.
fl <- fitList(
  "p(.)    psi(.)"=m1,
  "p(flow) psi(.)"=m2,
  "p(.)    psi(cover)"=m3,
  "p(flow) psi(cover)"=m4
)
ms <- modSel(fl)
print(ms)
topmod <- fl@fits[[as(ms, "data.frame")$model[1]]]
print(summary(topmod))
print(coef(topmod))

# Predict occupancy across the observed riparian-cover range.
# Predictions include standard errors and 95% confidence intervals.
pred.psi.df <- data.frame(cover=seq(min(cover), max(cover), length.out=30))
pred.psi <- predict(topmod, type="state", newdata=pred.psi.df,
                    appendData=TRUE)
print(head(pred.psi))

# Predict detection across the observed high-flow range.
pred.p.df <- data.frame(highFlow=seq(min(highFlow, na.rm=TRUE),
                                    max(highFlow, na.rm=TRUE), length.out=30))
pred.p <- predict(topmod, type="det", newdata=pred.p.df,
                  appendData=TRUE)
print(head(pred.p))

# Predict seasonal site use for all 200 river segments, without plotting.
# These are habitat-based probabilities, not confirmed presence or
# conditional estimates based on each surveyed site's detection history.
network.pred <- predict(topmod, type="state", newdata=network,
                        appendData=TRUE)
network.pred$CIwidth <- network.pred$upper - network.pred$lower
print(head(network.pred[, c("cover", "surveyed", "Predicted", "lower",
                           "upper", "CIwidth")]))


# SECTION 3: MULTI-SEASON EXTENSION -- now use all three seasons -------------
# Same sites, three visits per season; seasons are defined by column ordering.
# Input comes from the saved CSV, including when simulation was skipped.
nseasons <- 3
J <- 3
y.columns <- c(paste0("y.", 1:J),
               paste0("y.S", rep(2:nseasons, each=J), "V", rep(1:J, nseasons-1)))
flow.columns <- c(paste0("highFlow.", 1:J),
                  paste0("highFlow.S", rep(2:nseasons, each=J),
                         "V", rep(1:J, nseasons-1)))
y.ms <- as.matrix(surveys[, y.columns])
flow.ms <- as.matrix(surveys[, flow.columns])
season.visit <- paste0("S", rep(1:nseasons, each=J), "V", rep(1:J, nseasons))
colnames(y.ms) <- colnames(flow.ms) <- season.visit
# Assemble the combined input data frame shown in the slides.
# Columns 1:9 = detections; column 10 = cover; columns 11:19 = high-flow days.
msdata <- data.frame(y=y.ms, cover=cover, highFlow=flow.ms)
print(head(msdata, 2))

# The detection and flow columns must have identical season/visit ordering.
umf.ms <- unmarkedMultFrame(y = msdata[, 1:9],
                           siteCovs = data.frame(cover = msdata$cover),
                           obsCovs = list(highFlow = msdata[, 11:19]),
                           numPrimary = 3)

# Unlike occu(), colext() has separate formulas for four processes.
mod.ms <- colext(
  psiformula=~cover, gammaformula=~1,
  epsilonformula=~1, pformula=~highFlow, data=umf.ms
)
print(summary(mod.ms))

# Back-transform estimates and intervals to the probability scale.
initial.use <- backTransform(linearComb(mod.ms, c(1, 50), type="psi"))
gain.use <- backTransform(mod.ms, type="col")
loss.use <- backTransform(mod.ms, type="ext")
ms.estimates <- list(initial.use, gain.use, loss.use)
ms.results <- data.frame(
  Process=c("Initial use at 50% cover", "Gain of use (colonisation)",
            "Loss of use (local extinction)"),
  Estimate=vapply(ms.estimates, function(x) unname(coef(x)), numeric(1)),
  Lower=vapply(ms.estimates, function(x) confint(x)[1], numeric(1)),
  Upper=vapply(ms.estimates, function(x) confint(x)[2], numeric(1))
)
print(ms.results, row.names=FALSE)

# Colonisation is conditional on previous non-use; extinction on previous use.
# For otters these mean gains/losses of site use, not births or deaths.
# Cover models initial use only. Later use follows from the transition model.
# Closure applies within each season; states may change between seasons.
