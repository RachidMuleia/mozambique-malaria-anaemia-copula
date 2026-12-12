# Reproduce the tables and figures in the manuscript.
#
# From the repository root:
#   Rscript run_analysis.R
#
# The six copula fits, and the extra fit used for the maps, are slow.
# Expect several hours. Set RUN_MAPS <- FALSE in config.R to stop after
# the tables and the age-effect figure.

options(survey.lonely.psu = "average")

needed <- c("rio", "haven", "survey", "dplyr", "GJRM", "sf", "ggplot2", "patchwork")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  stop(
    "Install the missing packages before running:\n  install.packages(c(",
    paste0('"', missing, '"', collapse = ", "), "))"
  )
}
invisible(lapply(needed, library, character.only = TRUE))

script_path <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_path) == 1) {
  setwd(dirname(normalizePath(sub("^--file=", "", script_path))))
}

if (!file.exists("config.R")) {
  stop("config.R was not found. Copy config.example.R to config.R and edit the paths.")
}

source("config.R")
source("R/helpers.R")
source("R/01_prepare_data.R")
source("R/02_descriptive.R")
source("R/03_select_covariates.R")
source("R/04_fit_models.R")
source("R/05_figures.R")

if (!dir.exists(OUTPUT_DIR)) {
  dir.create(OUTPUT_DIR, recursive = TRUE)
}

analysis <- prepare_analysis_data(DHS_KR, DHS_HR, DHS_PR, DHS_GPS)
write_descriptive_tables(analysis, OUTPUT_DIR)

selected <- screen_covariates(analysis)
rio::export(selected$screen, file.path(OUTPUT_DIR, "covariate_screen.csv"))

fitted <- fit_copula_models(analysis, selected, OUTPUT_DIR)
write_model_tables(fitted, OUTPUT_DIR)
write_smooth_figure(fitted, OUTPUT_DIR)

if (isTRUE(RUN_MAPS)) {
  write_probability_maps(fitted, OUTPUT_DIR, BOUNDARY_SHP, MAP_GRID_N)
}

writeLines(capture.output(sessionInfo()), file.path(OUTPUT_DIR, "session_info.txt"))
message("Finished. Results are in ", normalizePath(OUTPUT_DIR))
