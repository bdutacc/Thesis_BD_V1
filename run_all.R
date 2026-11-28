# Run the whole pipeline in order ----------------------------------------------

# Open Thesis_BD_V1.Rproj, then source("run_all.R"). Output goes to output/.

steps <- c(
  "R/01_sessions.R",       # participants, files, start times
  "R/02_surveys.R",        # questionnaire scores and donations
  "R/03_video.R",          # Tobii -> 100 Hz grid
  "R/04_vr.R",             # Unity + iMotions -> 100 Hz grid
  "R/05_qc.R",             # inclusion and exclusion
  "R/06_measures.R",       # dwell, visits, transitions
  "R/07_analysis_data.R",  # analysis tables
  "R/08_models.R",         # hypothesis tests
  "R/08b_profiles.R",      # exploratory profiles
  "R/09_figures.R",        # figures
  "R/11_method_checks.R",  # method facts and descriptives
  "R/12_sensitivity.R"     # sensitivity analyses (about 12 min)
)

run_step <- function(step) {
  message("\n==== ", step, " ====")
  start <- Sys.time()
  source(step)
  message(sprintf(
    "     done in %.0f s",
    as.numeric(Sys.time() - start, units = "secs")
  ))
}

invisible(lapply(steps, run_step))
