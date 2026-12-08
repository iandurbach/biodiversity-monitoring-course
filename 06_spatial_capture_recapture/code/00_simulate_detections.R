# Optional instructor preparation: replace encounters with a selected teaching simulation.
# Requires the cleaned traps and mask from scripts 01/02. Run once before 01.
# Repeated animal/trap rows are legitimate counts and must not be deduplicated.
library(secr)
library(here)
here::i_am("06_spatial_capture_recapture/code/00_simulate_detections.R")
root <- here("06_spatial_capture_recapture")
t <- read.csv(file.path(root, "data/traps.csv"), stringsAsFactors = FALSE)
load(file.path(root, "output", "pamir_alai_secr_inputs_mask.RData"))

# Preserve the current observed inputs once; do not replace these on reruns.
for (name in c("detections", "traps")) {
  original <- file.path(root, "data", paste0(name, "_observed_filtered.csv"))
  if (!file.exists(original)) {
    stopifnot(file.copy(file.path(root, "data", paste0(name, ".csv")), original))
  }
}
# Anonymous teaching labels; this does not assert a real brand performance effect.
t$camera_type <- ifelse(t$camera_type %in% c("reconyx", "A"), "A", "B")
tr <- read.traps(data = t[c("trapID", "x", "y", "usage")],
                 detector = "count", trapID = "trapID", binary.usage = FALSE)
covariates(tr)$camera_type <- factor(t$camera_type, levels = c("B", "A"))

# Inhomogeneous Poisson activity centres, positive density--TRI relationship.
# HHN encounters are Poisson, scaled by real effort and distance to each camera.
beta_tri <- 3
sigma <- 3000
camera_rate_ratio <- 4
expected_animals <- 12
expected_detections <- 40
d2 <- outer(mask_model$x, t$x, "-")^2 + outer(mask_model$y, t$y, "-")^2
kernel <- exp(-d2 / (2 * sigma^2))
exposure <- t$usage * ifelse(t$camera_type == "A", camera_rate_ratio, 1)
unit_mean <- as.vector(kernel %*% exposure)
w <- exp(beta_tri * covariates(mask_model)$std_tri)
# Choose the baseline encounter rate to give ~40 encounters/~12 detected animals.
ratio <- function(rate) sum(w * rate * unit_mean) /
  sum(w * (-expm1(-rate * unit_mean)))
lambda0_B <- uniroot(function(rate) ratio(rate) - expected_detections / expected_animals,
                      c(1e-7, 1))$root
cell_intensity <- expected_animals * w /
  sum(w * (-expm1(-lambda0_B * unit_mean)))

# Select a didactic realisation, not an unbiased simulation experiment.
# Require useful recaptures, both types, positive effects, stable fits,
# and a model with D ~ std_tri (m1 or m4) preferred by AICc.
accepted <- FALSE
for (attempt in seq_len(5000)) {
  seed <- 20261019L + attempt - 1L
  set.seed(seed)
  n <- rpois(1, sum(cell_intensity))
  centres <- sample.int(nrow(mask_model), n, replace = TRUE, prob = cell_intensity)
  mu <- sweep(kernel[centres, , drop = FALSE], 2, lambda0_B * exposure, "*")
  counts <- matrix(rpois(length(mu), as.vector(mu)), nrow = n)
  detected <- rowSums(counts) > 0
  counts <- counts[detected, , drop = FALSE]
  centres <- centres[detected]
  nd <- sum(counts)
  ni <- nrow(counts)
  spatial_recaptures <- sum(rowSums(counts > 0) - 1)
  by_type <- tapply(colSums(counts), t$camera_type, sum)
  if (nd < 38 || nd > 42 || ni < 8 || ni > 15 || spatial_recaptures < 6 ||
      any(by_type < 5) || by_type['A'] <= by_type['B'] ||
      by_type['A']/sum(t$usage[t$camera_type == 'A']) <=
        by_type['B']/sum(t$usage[t$camera_type == 'B'])) next
  ix <- which(counts > 0, arr.ind = TRUE)
  captures <- data.frame(session = 1, ID = sprintf("SIM%02d", ix[, 1]),
                         occasion = 1, trapID = t$trapID[ix[, 2]])
  captures <- captures[rep(seq_len(nrow(captures)), counts[ix]), ]
  rownames(captures) <- NULL
  ch_sim <- make.capthist(captures, tr)
  fits <- tryCatch({
    f0 <- secr.fit(ch_sim, mask = mask_model, detectfn = "HHN", trace = FALSE,
                   model = list(D ~ 1, lambda0 ~ 1, sigma ~ 1))
    f1 <- secr.fit(ch_sim, mask = mask_model, detectfn = "HHN", trace = FALSE,
                   model = list(D ~ std_tri, lambda0 ~ 1, sigma ~ 1), start = f0)
    f4 <- secr.fit(ch_sim, mask = mask_model, detectfn = "HHN", trace = FALSE,
                   model = list(D ~ std_tri, lambda0 ~ camera_type, sigma ~ 1), start = f1)
    # Reject unhelpful teaching realisations before fitting the remaining models.
    preliminary <- AIC(f0, f1, f4, criterion = "AICc")
    message("Seed ", seed, ": preliminary preferred ", rownames(preliminary)[which.min(preliminary$AICc)],
            "; m4 TRI = ", round(stats::coef(f4)["D.std_tri", "beta"], 3))
    if (!(rownames(preliminary)[which.min(preliminary$AICc)] %in% c("f1", "f4"))) {
      return_value <- NULL
    } else {
      f3 <- secr.fit(ch_sim, mask = mask_model, detectfn = "HHN", trace = FALSE,
                     model = list(D ~ 1, lambda0 ~ camera_type, sigma ~ 1), start = f0)
      return_value <- list(m0 = f0, m1 = f1, m3 = f3, m4 = f4)
    }
    return_value
  }, error = function(e) NULL)
  if (is.null(fits)) next
  suitable <- vapply(fits, function(f) {
    b <- setNames(stats::coef(f)[, 'beta'], rownames(stats::coef(f)))
    f$fit$code %in% c(1, 2) && all(is.finite(f$beta.vcv)) &&
      min(eigen(f$beta.vcv, symmetric = TRUE, only.values = TRUE)$values) > 0 &&
      (!('D.std_tri' %in% names(b)) || b['D.std_tri'] > 0) &&
      (!('lambda0.camera_typeA' %in% names(b)) || b['lambda0.camera_typeA'] > 0)
  }, logical(1))
  if (!isTRUE(all(suitable))) {
    message("Seed ", seed, ": rejected convergence/covariance/effect checks")
    next
  }
  ranking <- AIC(f0, f1, f3, f4,
                 criterion = "AICc")
  rownames(ranking) <- sub("^f", "m", rownames(ranking))
  message("Seed ", seed, ": full preferred ", rownames(ranking)[which.min(ranking$AICc)])
  preferred_model <- rownames(ranking)[which.min(ranking$AICc)]
  if (!(preferred_model %in% c("m1", "m4"))) next
  accepted <- TRUE
  break
}
if (!accepted) stop("No suitable realisation found; current detections left unchanged.")
write.csv(t, file.path(root, "data/traps.csv"), row.names = FALSE)
write.csv(captures, file.path(root, "data/detections.csv"), row.names = FALSE)
truth <- data.frame(ID = sprintf("SIM%02d", seq_along(centres)),
                    x = mask_model$x[centres], y = mask_model$y[centres],
                    std_tri = covariates(mask_model)$std_tri[centres])
write.csv(truth, file.path(root, "output", "simulated_activity_centres.csv"), row.names = FALSE)
settings <- data.frame(seed, attempt, beta_tri, sigma, camera_rate_ratio, lambda0_B,
                       lambda0_A = lambda0_B * camera_rate_ratio,
                       expected_animals, expected_detections,
                       detections = nd, animals = ni, spatial_recaptures,
                       preferred_model = preferred_model,
                       detections_A = unname(by_type['A']), detections_B = unname(by_type['B']))
write.csv(settings, file.path(root, "output", "simulation_settings.csv"), row.names = FALSE)
write.csv(ranking, file.path(root, "output", "simulation_selection_AICc.csv"))
print(settings)
print(ranking)
