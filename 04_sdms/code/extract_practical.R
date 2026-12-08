# Run from 04_sdms after editing 02_sdm_practical.qmd.
# Extract the student analysis without slide-rendering or instructor preparation.
lines <- readLines("02_sdm_practical.qmd")
script <- c(
 "# Run from 04_sdms (or the supplied student folder):",
 "# Rscript code/sdm_practical.R",
 "# Generated from 02_sdm_practical.qmd. All data are simulated.",
 "# Run blocks in order. Instructor preparation is not part of this script.",
 "# terra is required; maxnet is optional. No knitr dependency for analysis.",
 "if (dir.exists('code/R-library'))",
 "  .libPaths(c(normalizePath('code/R-library'), .libPaths()))",
 "dir.create('output/practical', recursive=TRUE, showWarnings=FALSE)",
 "pdf('output/practical/walkthrough_plots.pdf', width=7, height=4)")
in_chunk <- FALSE
for (line in lines) {
 if (!in_chunk && grepl("^```\\{r[ ,}]", line)) {
  label <- sub("^```\\{r[ ]*([^,} ]+).*", "\\1", line)
  include <- !label %in% c("setup", "local-library")
  optional <- label %in% c("maxnet-fit", "maxnet-test")
  in_chunk <- TRUE
  if (include) {
   script <- c(script, "", paste0("# ---- ", label, " ----"))
   if (optional) script <- c(script,
     'if (requireNamespace("maxnet", quietly=TRUE)) {')
  }
 } else if (in_chunk && grepl("^```[ ]*$", line)) {
  if (include && optional) script <- c(script,
    '} else { message("Optional MaxEnt block skipped: maxnet is not installed.") }')
  in_chunk <- FALSE
 } else if (in_chunk && include) {
  script <- c(script, if (optional) paste0("  ", line) else line)
 }
}
stopifnot(!in_chunk)
writeLines(c(script, "", "dev.off()"), "code/sdm_practical.R")
cat("Updated code/sdm_practical.R from the current practical.\n")
