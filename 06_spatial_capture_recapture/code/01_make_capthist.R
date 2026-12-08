# Script # 1 / 5
# ###################################################
# The purpose of this script is to create the input objects for secr.fit.
# This consists of a "capthist" object containing capture histories and trap locations.
# This script reads the Pamir-Alai camera and detection data from csv files and
# creates a single-session secr "capthist" object.
# Script to run before this one: none.
# Script to run after this one: 02_make_masks.R
# ###################################################

# Packages needed 
library(dplyr)
library(secr)
library(tidyr)
library(stringr)
library(ggplot2)
library(patchwork)
library(here)
here::i_am("06_spatial_capture_recapture/code/01_make_capthist.R")

# Coordinate reference system used later in the workflow
my_crs <- "+proj=utm +zone=43 +datum=WGS84 +units=m +no_defs"

# File paths used later in the workflow
traps_file <- here("06_spatial_capture_recapture", "data/traps.csv")
detections_file <- here("06_spatial_capture_recapture", "data/detections.csv")
output_file <- here("06_spatial_capture_recapture", "output", "pamir_alai_secr_inputs_capthist.RData")
fig_dir <- here("06_spatial_capture_recapture", "output", "fig")

dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

###################################################
# 1. Read and prepare camera trap data
###################################################

# Read trap data
cameras <- read.csv(traps_file, stringsAsFactors = FALSE, check.names = FALSE) 

# Trap IDs must identify exactly one location and effort value.
# Input CSVs were deduplicated for this illustrative example; see ADAPTATION_NOTES.md.
if (anyDuplicated(cameras$trapID)) {
  stop("Repeated trap IDs in traps.csv: resolve locations and effort before fitting.")
}
stopifnot(all(cameras$session == 1), all(is.finite(cameras$usage)),
          all(cameras$usage > 0), all(is.finite(cameras$x)),
          all(is.finite(cameras$y)), !anyNA(cameras$camera_type))

# Synthetic operation dates for teaching plots only; retain real camera-days.
# 130 days accommodates the largest supplied effort (about four months).
set.seed(444)
survey_start <- as.Date("2022-06-01")
survey_end <- survey_start + max(cameras$usage) - 1
cameras$start_date <- survey_start + vapply(cameras$usage, function(effort) {
  sample.int(as.integer(survey_end - survey_start) + 2L - effort, 1) - 1L
}, integer(1))
cameras$end_date <- cameras$start_date + cameras$usage - 1

# Preserve the single count occasion and camera-day usage of the original example.
traps_df <- cameras %>%
  transmute(session, trapID, x, y, effort = usage,
            camera_type = factor(camera_type, levels = c("B", "A"))) %>%
  as.data.frame()
traps <- read.traps(
  data = traps_df |> dplyr::select(trapID, x, y, effort),
  detector = "count",
  trapID = "trapID",
  binary.usage = FALSE
)
covariates(traps)$camera_type <- traps_df$camera_type

# Check
names(covariates(traps))

###################################################
# 2. Read and prepare detection data
###################################################

# Read detections, standardise IDs, and keep only detections within the survey period
capts_raw <- read.csv(detections_file, stringsAsFactors = FALSE, check.names = FALSE) 

# Retain all encounter counts, including repeated simulated animal-camera rows.
stopifnot(all(capts_raw$session == 1), all(capts_raw$occasion == 1),
          all(capts_raw$trapID %in% cameras$trapID))
capts_raw <- capts_raw %>% rename(animalID = ID)
capts_raw$source_row <- seq_len(nrow(capts_raw))

# Synthetic dates lie within each camera's synthetic operation period.
# They affect diagnostic plots only, not the single-occasion likelihood.
capts_raw$date <- cameras$start_date[match(capts_raw$trapID, cameras$trapID)]
for (i in seq_len(nrow(capts_raw))) {
  j <- match(capts_raw$trapID[i], cameras$trapID)
  capts_raw$date[i] <- cameras$start_date[j] + sample.int(cameras$usage[j], 1) - 1L
}
capts_raw <- capts_raw %>% arrange(date, source_row)
write.csv(cameras, here("06_spatial_capture_recapture", "output", "traps_with_simulated_dates.csv"),
          row.names = FALSE)
write.csv(capts_raw, here("06_spatial_capture_recapture", "output", "detections_with_simulated_dates.csv"),
          row.names = FALSE)

# Sex is unavailable; use only the four required secr columns.
capts <- capts_raw %>%
  dplyr::select(session, animalID, occasion, trapID) %>%
  as.data.frame()

###################################################
# 3. Create and save the secr capthist object
###################################################

ch <- make.capthist(captures = capts, traps = traps)
verify(ch)
summary(ch)
summary(ch, terse = TRUE)

# Save key inputs for later scripts
save(
  cameras, traps_df, traps, capts_raw, capts, ch,
  survey_start, survey_end, my_crs,
  file = output_file
)

###################################################
# 4. Make descriptive plots of capture histories
###################################################

# Midpoint of the survey, shown as a visual reference on plots
mid_survey <- survey_start + floor(as.numeric(survey_end - survey_start) / 2)

# Summarise detections by day for a simple capture-history diagnostic plot
daily_detections <- capts_raw %>%
  mutate(
    ndets = 1,
    first_appearance = !duplicated(animalID)
  ) %>%
  complete(date = seq.Date(survey_start, survey_end, by = "day")) %>%
  mutate(
    ndets = replace_na(ndets, 0),
    first_appearance = replace_na(first_appearance, FALSE)
  ) %>%
  arrange(date) %>%
  mutate(
    cumdets = cumsum(ndets),
    cumn = cumsum(first_appearance)
  ) %>%
  dplyr::select(date, ndets, cumdets, cumn) %>%
  pivot_longer(cols = c(cumn, cumdets), names_to = "measure", values_to = "value") %>%
  mutate(
    measure = recode(measure, cumn = "New animals", cumdets = "Detections"),
    measure = factor(measure, levels = c("New animals", "Detections"))
  )

# Plot cumulative detections and cumulative number of animals over time
capture_history_plot <- ggplot(daily_detections, aes(x = date, y = value, colour = measure)) +
  geom_line(linewidth = 0.6) +
  geom_vline(xintercept = mid_survey, colour = "grey50", linetype = 2) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  scale_colour_manual(values = c("New animals" = "firebrick", "Detections" = "black")) +
  labs(x = NULL, y = "Cumulative encounters", colour = NULL) +
  theme_bw(base_size = 12) +
  theme(panel.grid = element_blank(), legend.position = "bottom")

# Order cameras by installation date for the trap operation plot
cameras_for_plot <- cameras %>%
  mutate(plot_order = rank(start_date, ties.method = "first")) %>%
  arrange(plot_order)

# Mark the first detection of each animal differently from later recaptures
detections_for_plot <- capts_raw |> 
  arrange(animalID, date) |> 
  mutate(
    detection_type = if_else(!duplicated(animalID), "New animal", "Recapture")
  ) %>%
  left_join(
    cameras_for_plot %>% dplyr::select(trapID = trapID, plot_order),
    by = "trapID"
  )

# Plot when each camera was operating and when detections occurred at that camera
camera_operation_plot <- ggplot(
  cameras_for_plot,
  aes(
    xmin = pmax(start_date, survey_start),
    xmax = pmin(end_date, survey_end),
    y = plot_order
  )
) +
  geom_linerange(linewidth = 0.5) +
  geom_point(
    data = detections_for_plot,
    aes(x = date, y = plot_order, colour = detection_type),
    inherit.aes = FALSE,
    size = 1.8,
    alpha = 0.9
  ) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  scale_colour_manual(values = c("New animal" = "firebrick", "Recapture" = "black")) +
  labs(x = NULL, y = "Camera", colour = NULL) +
  theme_bw(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "top"
  )

# Combine the two diagnostic plots into one summary figure
combined_plot <- camera_operation_plot / capture_history_plot + plot_layout(heights = c(3, 1))

# Save the plots for checking and later tutorial use
ggsave(
  filename = file.path(fig_dir, "pamir_alai_capture_history_over_time.png"),
  plot = capture_history_plot,
  width = 8,
  height = 3.5,
  dpi = 200
)

ggsave(
  filename = file.path(fig_dir, "pamir_alai_camera_operation_dates.png"),
  plot = camera_operation_plot,
  width = 8,
  height = 5.5,
  dpi = 200
)

ggsave(
  filename = file.path(fig_dir, "pamir_alai_capture_history_summary.png"),
  plot = combined_plot,
  width = 8,
  height = 7,
  dpi = 200
)
