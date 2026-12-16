# =============================================================================
# RideWise | 04_Analysis_Pipeline.R   (REQUIRED primary script)
#
# Runs the whole analysis in order, from raw data to every table, figure and
# model that the dashboard and the R Markdown report read from outputs/.
#
# How to run (from the project folder):
#   source("04_Analysis_Pipeline.R")          # in R / RStudio
#   Rscript 04_Analysis_Pipeline.R            # from a terminal
#
# Each step runs in its own environment so scripts cannot accidentally depend
# on leftover objects from an earlier step: they communicate only through the
# files they save (the "single source of truth" in outputs/ and data/processed/).
# =============================================================================

source(here::here("R", "00_setup.R"))

pipeline_steps <- c(
  "R/01_clean.R",          # A. import, validate, clean, audit, data dictionary
  "R/02_eda.R",            # B. descriptive statistics and EDA charts
  "R/03_inference.R",      # C. ANOVA, t-test, chi-square        
  "R/04_regression.R",     # D. simple and multiple regression   
  "R/05_classification.R", # E. logistic regression              
  "R/06_ancova.R",         # F. ANCOVA and factorial ANOVA       
  "R/07_timeseries.R",     # G. STL decomposition and forecasting
  "R/08_recommendations.R" #    recommendations, key findings, limitations
)

run_step <- function(script) {
  path <- here::here(script)
  if (!file.exists(path)) {
    message("-- Skipping ", script, " (not written yet)")
    return(invisible(NA_real_))
  }
  cat("\n", strrep("=", 70), "\n RUNNING ", script, "\n", strrep("=", 70), "\n", sep = "")
  started <- Sys.time()
  tryCatch(
    source(path, local = new.env(parent = globalenv()), echo = FALSE),
    error = function(e) {
      stop("Pipeline stopped in ", script, ": ", conditionMessage(e), call. = FALSE)
    }
  )
  secs <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  cat(sprintf("-- %s finished in %.1f s\n", script, secs))
  invisible(secs)
}

pipeline_start <- Sys.time()
timings <- vapply(pipeline_steps, run_step, numeric(1))

cat("\n", strrep("=", 70), "\n PIPELINE COMPLETE\n", strrep("=", 70), "\n", sep = "")
print(data.frame(step = names(timings),
                 status = ifelse(is.na(timings), "skipped", "ok"),
                 seconds = round(timings, 1)), row.names = FALSE)
cat(sprintf("Total time: %.1f s\n",
            as.numeric(difftime(Sys.time(), pipeline_start, units = "secs"))))
