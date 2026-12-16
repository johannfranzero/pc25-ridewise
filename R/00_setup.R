# =============================================================================
# RideWise | R/00_setup.R
# Shared setup for every script: packages, project paths, the random seed,
# colours/theme, input validation and small helper functions.
#
# Every other script starts with:
#   if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))
# so each script can also be run on its own.
# =============================================================================

# ---- 1. Packages -------------------------------------------------------------
# Core packages used in every phase. Phase-specific packages (car, emmeans,
# pROC, forecast, ...) are loaded inside the script that needs them.
core_packages <- c("here", "dplyr", "tidyr", "readr", "ggplot2", "lubridate",
                   "stringr", "forcats", "purrr", "tibble", "janitor", "scales")

# Stop with a clear message if a package is not installed, instead of a
# cryptic "there is no package called ..." error halfway through a script.
require_packages <- function(pkgs) {
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing) > 0) {
    stop("Missing R package(s): ", paste(missing, collapse = ", "),
         ".\nRun renv::restore() in the project folder to install them.",
         call. = FALSE)
  }
  invisible(lapply(pkgs, library, character.only = TRUE))
}
suppressPackageStartupMessages(require_packages(core_packages))

# ---- 2. Project paths (always project-relative, via here) ------------------
# here::i_am() confirms we are inside the RideWise project; it errors early if
# the working directory is somewhere else.
here::i_am("R/00_setup.R")

PATHS <- list(
  raw_hour      = here::here("data", "raw", "hour.csv"),
  raw_day       = here::here("data", "raw", "day.csv"),
  clean_hour    = here::here("data", "processed", "05_Cleaned_Dataset.csv"),
  clean_day     = here::here("data", "processed", "cleaned_day.csv"),
  dictionary    = here::here("data", "06_Data_Dictionary.csv"),
  figures       = here::here("outputs", "figures"),
  tables        = here::here("outputs", "tables"),
  models        = here::here("outputs", "models")
)

# Create output folders if they do not exist yet (raw data is never touched).
for (d in c(PATHS$figures, PATHS$tables, PATHS$models,
            here::here("data", "processed"))) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# ---- 3. Reproducibility -----------------------------------------------------
SEED <- 2026   # used with set.seed(SEED) wherever randomness affects results
set.seed(SEED)

# ---- 4. Colours and ggplot theme (matches the dashboard style guide) -------
RW_COLS <- list(
  navy   = "#0E1A2B",
  bg     = "#F4F6F9",
  border = "#E3E8EF",
  blue   = "#1F4FD1",   # primary series
  orange = "#C2410C",   # accent / comparison series (colourblind-safe pair)
  green  = "#0F766E",   # positive
  muted  = "#5B6B82"    # muted text
)

theme_ridewise <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title       = element_text(face = "bold", colour = RW_COLS$navy),
      plot.subtitle    = element_text(colour = RW_COLS$muted),
      plot.caption     = element_text(colour = RW_COLS$muted, size = rel(0.8)),
      axis.title       = element_text(colour = RW_COLS$muted),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = RW_COLS$border),
      legend.position  = "top",
      plot.background  = element_rect(fill = "white", colour = NA)
    )
}

# ---- 5. Factor levels (one place, so CSV re-reads keep the same coding) -----
# Season coding follows the UCI variable table and is confirmed by the data
# itself (code 1 = late Dec to late Mar); 01_clean.R saves a month x season
# check table as evidence.
LEVELS <- list(
  season     = c("Winter", "Spring", "Summer", "Fall"),
  year       = c("2011", "2012"),
  month      = month.abb,
  weekday    = c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"),
  workingday = c("No", "Yes"),
  holiday    = c("No", "Yes"),
  weather    = c("Clear", "Mist/Cloudy", "Rain/Snow")
)

# Apply the labelled factor levels to a cleaned data frame (used after
# reading a cleaned CSV back in, e.g. in 02_eda.R and later phases).
apply_factor_levels <- function(df) {
  for (v in intersect(names(LEVELS), names(df))) {
    df[[v]] <- factor(as.character(df[[v]]), levels = LEVELS[[v]])
  }
  df
}

# ---- 6. Input validation ---------------------------------------------------
# Expected raw columns and their types. "numeric" must convert to a number;
# "date" must parse as YYYY-MM-DD.
RAW_SPEC_DAY <- c(
  instant = "numeric", dteday = "date", season = "numeric", yr = "numeric",
  mnth = "numeric", holiday = "numeric", weekday = "numeric",
  workingday = "numeric", weathersit = "numeric", temp = "numeric",
  atemp = "numeric", hum = "numeric", windspeed = "numeric",
  casual = "numeric", registered = "numeric", cnt = "numeric"
)
RAW_SPEC_HOUR <- append(RAW_SPEC_DAY, c(hr = "numeric"), after = 5)

# Read a raw CSV safely:
#   * stop if the file is missing,
#   * stop if an expected column is absent,
#   * stop if a column cannot be converted to its expected type.
# Everything is first read as text so that a wrong type is detected by us
# (with a clear message) rather than silently coerced by readr.
read_raw_validated <- function(path, spec) {
  rel <- sub(paste0("^", here::here(), "/?"), "", path)
  if (!file.exists(path)) {
    stop("Input file not found: ", rel,
         "\nPlace the UCI Bike Sharing Dataset file there (see README).",
         call. = FALSE)
  }
  raw <- readr::read_csv(path, col_types = readr::cols(.default = "c"),
                         na = c("", "NA"), progress = FALSE)

  absent <- setdiff(names(spec), names(raw))
  if (length(absent) > 0) {
    stop("File ", rel, " is missing expected column(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }

  for (col in names(spec)) {
    x       <- raw[[col]]
    present <- !is.na(x)
    converted <- switch(spec[[col]],
      numeric = suppressWarnings(as.numeric(x)),
      date    = as.Date(x, format = "%Y-%m-%d")
    )
    bad <- present & is.na(converted)
    if (any(bad)) {
      stop("Column '", col, "' in ", rel, " should be ", spec[[col]],
           " but ", sum(bad), " value(s) are not (first bad value: '",
           x[which(bad)[1]], "').", call. = FALSE)
    }
    raw[[col]] <- converted
  }
  raw
}

# Range checks on the coded / normalised fields documented by UCI.
check_ranges <- function(df, rel_name) {
  rules <- list(season = c(1, 4), yr = c(0, 1), mnth = c(1, 12),
                hr = c(0, 23), holiday = c(0, 1), weekday = c(0, 6),
                workingday = c(0, 1), weathersit = c(1, 4),
                temp = c(0, 1), atemp = c(0, 1), hum = c(0, 1),
                windspeed = c(0, 1), cnt = c(0, Inf))
  for (col in intersect(names(rules), names(df))) {
    r <- rules[[col]]
    out <- !is.na(df[[col]]) & (df[[col]] < r[1] | df[[col]] > r[2])
    if (any(out)) {
      stop("Column '", col, "' in ", rel_name, " has ", sum(out),
           " value(s) outside the documented range [", r[1], ", ", r[2], "].",
           call. = FALSE)
    }
  }
  invisible(TRUE)
}

# ---- 7. Loading the cleaned data (used by 02-07, the report, the dashboard) --
load_clean <- function(which = c("hour", "day")) {
  which <- match.arg(which)
  path  <- if (which == "hour") PATHS$clean_hour else PATHS$clean_day
  if (!file.exists(path)) {
    stop("Cleaned file not found: ", basename(path),
         ". Run R/01_clean.R (or 04_Analysis_Pipeline.R) first.", call. = FALSE)
  }
  df <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
  df$date <- as.Date(df$date)
  if ("datetime" %in% names(df)) {
    df$datetime <- as.POSIXct(df$datetime, tz = "UTC")
  }
  apply_factor_levels(df)
}

# ---- 8. Small helpers -------------------------------------------------------
# Sample skewness (moment estimator, same as e1071 type 1 / moments::skewness).
skewness <- function(x) {
  x <- x[!is.na(x)]
  m <- mean(x)
  mean((x - m)^3) / (mean((x - m)^2))^(3 / 2)
}

# Leakage-safe median imputation, in two steps:
#   1. learn_medians(train, vars): medians computed from the TRAINING set only
#   2. impute_medians(df, medians): fill NAs in ANY set (train or test) with
#      those training medians.
learn_medians <- function(train, vars) {
  vapply(vars, function(v) stats::median(train[[v]], na.rm = TRUE), numeric(1))
}
impute_medians <- function(df, medians) {
  for (v in names(medians)) {
    df[[v]] <- dplyr::coalesce(df[[v]], unname(medians[[v]]))
  }
  df
}

# What-if prediction from the saved regression bundle (04_regression.R).
# `newdata` needs the predictor columns; factor columns may be plain text.
# Missing humidity/windspeed are filled with the TRAINING medians.
# Returns the point prediction and a prediction interval for ONE new day.
predict_rentals <- function(bundle, newdata, model = c("final", "simple", "multiple", "quadratic"),
                            level = 0.95) {
  model <- match.arg(model)
  fit   <- if (model == "final") bundle$models[[bundle$final_model]] else bundle$models[[model]]
  nd    <- impute_medians(apply_factor_levels(tibble::as_tibble(newdata)), bundle$train_medians)
  pr    <- stats::predict(fit, newdata = nd, interval = "prediction", level = level)
  tibble::tibble(fit = pr[, "fit"], lwr = pr[, "lwr"], upr = pr[, "upr"],
                 lwr_floor0 = pmax(pr[, "lwr"], 0))  # rentals cannot be negative
}

# Format a p-value for text: "< 0.001" or 3 decimals.
fmt_p <- function(p) ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p))
# Same, for use inside sentences: "p < 0.001" or "p = 0.110".
p_txt <- function(p) ifelse(p < 0.001, "p < 0.001", sprintf("p = %.3f", p))

# Save a table to outputs/tables/<name>.csv and return it invisibly.
save_table <- function(df, name) {
  readr::write_csv(df, file.path(PATHS$tables, paste0(name, ".csv")))
  invisible(df)
}

# Save a ggplot to outputs/figures/<name>.png at a consistent size.
save_figure <- function(plot, name, width = 8, height = 4.5, dpi = 150) {
  ggplot2::ggsave(file.path(PATHS$figures, paste0(name, ".png")), plot,
                  width = width, height = height, dpi = dpi, bg = "white")
  invisible(plot)
}

# Print a visible step header in the console log.
log_step <- function(...) cat("\n==>", ..., "\n")

RW_SETUP_DONE <- TRUE
