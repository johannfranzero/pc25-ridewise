# =============================================================================
# RideWise | R/01_clean.R   (Guide part A: reproducible data pipeline)
#
# Input : data/raw/hour.csv, data/raw/day.csv   (read only; never modified)
# Output: data/processed/05_Cleaned_Dataset.csv (hourly, cleaned)
#         data/processed/cleaned_day.csv        (daily, cleaned)
#         data/06_Data_Dictionary.csv
#         outputs/tables/quality_summary.csv     (audit numbers)
#         outputs/tables/cleaning_log.csv        (every rule applied)
#         outputs/tables/missing_hours.csv       (absent calendar hours)
#         outputs/tables/season_coding_check.csv (season code x month)
#
# Important: nothing here is "learned" from the data in a way that feeds a
# model. Windspeed zeros become NA here, but they are imputed LATER with the
# TRAINING-set median only (inside the modelling scripts), to avoid leakage.
# =============================================================================

if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))

# ---- 1. Import and validate --------------------------------------------------
log_step("01_clean: reading and validating raw files")
raw_hour <- read_raw_validated(PATHS$raw_hour, RAW_SPEC_HOUR)
raw_day  <- read_raw_validated(PATHS$raw_day,  RAW_SPEC_DAY)
check_ranges(raw_hour, "hour.csv")
check_ranges(raw_day,  "day.csv")
cat("hour.csv:", nrow(raw_hour), "rows x", ncol(raw_hour), "cols\n")
cat("day.csv: ", nrow(raw_day),  "rows x", ncol(raw_day),  "cols\n")

# A running log of every cleaning rule: what it does and how many rows it hit.
cleaning_log <- tibble::tibble(
  step = integer(), dataset = character(), rule = character(),
  rows_affected = integer(), action = character()
)
add_log <- function(dataset, rule, rows_affected, action) {
  cleaning_log <<- dplyr::add_row(
    cleaning_log, step = nrow(cleaning_log) + 1L, dataset = dataset,
    rule = rule, rows_affected = as.integer(rows_affected), action = action
  )
}

# ---- 2. Audit the RAW data (before any change) ------------------------------
log_step("01_clean: quality audit")

# 2a. Missing cells and duplicate rows
audit_basic <- function(df, key_cols) {
  list(
    rows           = nrow(df),
    cols           = ncol(df),
    missing_cells  = sum(is.na(df)),
    duplicate_rows = sum(duplicated(dplyr::select(df, -instant))),
    duplicate_keys = sum(duplicated(df[key_cols]))
  )
}
a_hour <- audit_basic(raw_hour, c("dteday", "hr"))
a_day  <- audit_basic(raw_day,  "dteday")

# 2b. Calendar completeness.
# The study period is 2011-01-01 to 2012-12-31 = 731 days = 17,544 hours.
# Clock hours are kept as recorded (local D.C. time) and stored with a UTC
# label so that daylight-saving changes do not create artificial gaps.
all_days  <- seq(as.Date("2011-01-01"), as.Date("2012-12-31"), by = "day")
all_hours <- tidyr::expand_grid(dteday = all_days, hr = 0:23)
missing_hours <- dplyr::anti_join(all_hours, raw_hour, by = c("dteday", "hr")) |>
  dplyr::mutate(datetime = format(as.POSIXct(dteday, tz = "UTC") + hr * 3600,
                                  "%Y-%m-%d %H:00"))
missing_days <- setdiff(all_days, raw_day$dteday)

# Which days are affected, and are any whole days absent from hour.csv?
missing_by_day <- dplyr::count(missing_hours, dteday, name = "hours_missing")
save_table(missing_hours, "missing_hours")

# 2c. Consistency checks
# casual + registered should equal cnt (they are the two user types).
sum_mismatch_hour <- sum(raw_hour$casual + raw_hour$registered != raw_hour$cnt)
sum_mismatch_day  <- sum(raw_day$casual  + raw_day$registered  != raw_day$cnt)
# weekday code should match the actual calendar day (0 = Sunday).
wd_mismatch_hour <- sum(raw_hour$weekday != lubridate::wday(raw_hour$dteday) - 1)
wd_mismatch_day  <- sum(raw_day$weekday  != lubridate::wday(raw_day$dteday)  - 1)
# daily cnt should equal the sum of the hourly counts for that day.
day_vs_hour <- raw_hour |>
  dplyr::group_by(dteday) |>
  dplyr::summarise(hour_sum = sum(cnt), .groups = "drop") |>
  dplyr::inner_join(dplyr::select(raw_day, dteday, cnt), by = "dteday")
daily_sum_mismatch <- sum(day_vs_hour$hour_sum != day_vs_hour$cnt)

# 2d. Season coding evidence: which months fall under each season code?
season_check <- raw_day |>
  dplyr::count(season, mnth) |>
  dplyr::arrange(mnth) |>
  tidyr::pivot_wider(names_from = mnth, values_from = n, values_fill = 0,
                     names_prefix = "month_") |>
  dplyr::mutate(label = LEVELS$season[season], .after = season)
save_table(season_check, "season_coding_check")

# ---- 3. Clean: one function used for both the hourly and the daily file ----
clean_bike <- function(raw, dataset) {
  df <- raw

  # 3a. Dates (and a datetime for the hourly file)
  df <- dplyr::mutate(df, date = dteday)
  if ("hr" %in% names(df)) {
    df <- dplyr::mutate(df, datetime = as.POSIXct(date, tz = "UTC") + hr * 3600)
  }
  add_log(dataset, "Parse dteday as Date (YYYY-MM-DD)", nrow(df),
          "Created `date`; hourly file also gets `datetime` = date + hr")

  # 3b. Undo UCI normalisation to real units (factors from the UCI readme)
  df <- dplyr::mutate(df,
    temp_c        = temp * 41,       # normalised by t_max = 41 C
    atemp_c       = atemp * 50,      # "feels-like", normalised by 50 C
    humidity      = hum * 100,       # percent
    windspeed_kmh = windspeed * 67   # normalised by max 67 km/h
  )
  add_log(dataset, "Convert normalised weather fields to real units",
          nrow(df), "temp_c = temp*41; atemp_c = atemp*50; humidity = hum*100; windspeed_kmh = windspeed*67")

  # 3c. Windspeed exactly 0 is treated as a missing sensor reading.
  #     It is flagged and set to NA; imputation happens later with the
  #     TRAINING median only (see 04/05 scripts).
  n_zero <- sum(df$windspeed == 0)
  df <- dplyr::mutate(df,
    windspeed_zero_flag = as.integer(windspeed == 0),
    windspeed_kmh       = dplyr::if_else(windspeed == 0, NA_real_, windspeed_kmh)
  )
  add_log(dataset, "Windspeed == 0 treated as missing", n_zero,
          "Flagged in windspeed_zero_flag; windspeed_kmh set to NA (imputed later with TRAINING median only)")

  # 3c-bis. Humidity exactly 0 % is physically implausible in Washington D.C.
  #     All such readings fall on a single day (2011-03-10), which points to
  #     a sensor failure. Same rule as windspeed: flag, set to NA, impute
  #     later with the TRAINING median only.
  n_hum0 <- sum(df$hum == 0)
  df <- dplyr::mutate(df,
    humidity_zero_flag = as.integer(hum == 0),
    humidity           = dplyr::if_else(hum == 0, NA_real_, humidity)
  )
  add_log(dataset, "Humidity == 0 treated as missing (sensor failure)", n_hum0,
          "Flagged in humidity_zero_flag; humidity set to NA (imputed later with TRAINING median only)")

  # 3d. Weather: code 4 (heavy rain/snow) is extremely rare, so it is merged
  #     into code 3 to keep every group large enough for the tests.
  n_w4 <- sum(df$weathersit == 4)
  df <- dplyr::mutate(df, weather_code = pmin(weathersit, 3))
  add_log(dataset, "Merge weathersit 4 (heavy rain/snow) into 3", n_w4,
          "weather: 1 Clear, 2 Mist/Cloudy, 3 Rain/Snow")

  # 3e. Labelled factors
  df <- dplyr::mutate(df,
    season     = factor(LEVELS$season[season],  levels = LEVELS$season),
    year       = factor(LEVELS$year[yr + 1],    levels = LEVELS$year),
    month      = factor(LEVELS$month[mnth],     levels = LEVELS$month),
    weekday    = factor(LEVELS$weekday[weekday + 1], levels = LEVELS$weekday),
    workingday = factor(dplyr::if_else(workingday == 1, "Yes", "No"),
                        levels = LEVELS$workingday),
    holiday    = factor(dplyr::if_else(holiday == 1, "Yes", "No"),
                        levels = LEVELS$holiday),
    weather    = factor(LEVELS$weather[weather_code], levels = LEVELS$weather)
  )
  add_log(dataset, "Recode numeric codes as labelled factors", nrow(df),
          "season 1-4 = Winter/Spring/Summer/Fall; yr 0/1 = 2011/2012; weekday 0 = Sun; workingday/holiday 0/1 = No/Yes")

  # 3f. IQR outliers in cnt: flagged, NOT removed (busy days/hours are real
  #     demand the operator must serve).
  q   <- stats::quantile(df$cnt, c(0.25, 0.75))
  iqr <- q[2] - q[1]
  lo  <- q[1] - 1.5 * iqr
  hi  <- q[2] + 1.5 * iqr
  df <- dplyr::mutate(df, cnt_outlier_flag = as.integer(cnt < lo | cnt > hi))
  add_log(dataset, sprintf("IQR outlier rule on cnt (below %.1f or above %.1f)", lo, hi),
          sum(df$cnt_outlier_flag), "Flagged in cnt_outlier_flag; rows kept")

  # 3g. Final column order. casual and registered are KEPT for description
  #     only: they sum to cnt, so using them as predictors would leak the target.
  id_cols <- c("instant", "date", if ("hr" %in% names(df)) c("hr", "datetime"))
  df |>
    dplyr::select(
      dplyr::all_of(id_cols),
      year, season, month, weekday, holiday, workingday, weather,
      temp_c, atemp_c, humidity, windspeed_kmh,
      casual, registered, cnt,
      windspeed_zero_flag, humidity_zero_flag, cnt_outlier_flag
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(intersect(c("date", "hr"), id_cols)))) |>
    structure(iqr_bounds = c(lower = unname(lo), upper = unname(hi)))
}

log_step("01_clean: cleaning")
clean_hour <- clean_bike(raw_hour, "hourly")
clean_day  <- clean_bike(raw_day,  "daily")

# Log the audit-only findings (no rows changed) so the log is complete.
add_log("hourly", "Absent calendar hours (expected 17,544)", nrow(missing_hours),
        "Recorded in outputs/tables/missing_hours.csv; NOT filled (no fabricated rows)")
add_log("daily", "Absent calendar days (expected 731)", length(missing_days),
        "None to record")
add_log("both", "Exact duplicate rows", a_hour$duplicate_rows + a_day$duplicate_rows,
        "None found; nothing removed")
hum_zero_days <- unique(c(raw_hour$dteday[raw_hour$hum == 0],
                          raw_day$dteday[raw_day$hum == 0]))
add_log("both", "Dates with humidity == 0 readings",
        length(hum_zero_days),
        paste0("Affected date(s): ", paste(format(hum_zero_days), collapse = ", ")))
add_log("both", "casual/registered excluded from predictors", 0,
        "Kept in files for description only; they sum to cnt (target leakage)")

# ---- 4. Quality summary table -----------------------------------------------
hour_bounds <- attr(clean_hour, "iqr_bounds")
day_bounds  <- attr(clean_day,  "iqr_bounds")

quality_summary <- tibble::tribble(
  ~metric,                          ~hourly,                         ~daily,
  "Rows (raw)",                     a_hour$rows,                     a_day$rows,
  "Columns (raw)",                  a_hour$cols,                     a_day$cols,
  "Missing cells (raw)",            a_hour$missing_cells,            a_day$missing_cells,
  "Duplicate rows",                 a_hour$duplicate_rows,           a_day$duplicate_rows,
  "Duplicate date/hour keys",       a_hour$duplicate_keys,           a_day$duplicate_keys,
  "Expected calendar periods",      nrow(all_hours),                 length(all_days),
  "Absent calendar periods",        nrow(missing_hours),             length(missing_days),
  "Days with at least one absent hour", nrow(missing_by_day),        NA,
  "Windspeed zero -> NA",           sum(clean_hour$windspeed_zero_flag), sum(clean_day$windspeed_zero_flag),
  "Weather code 4 merged into 3",   sum(raw_hour$weathersit == 4),   sum(raw_day$weathersit == 4),
  "Humidity zero -> NA",            sum(clean_hour$humidity_zero_flag), sum(clean_day$humidity_zero_flag),
  "cnt IQR outliers (flagged, kept)", sum(clean_hour$cnt_outlier_flag), sum(clean_day$cnt_outlier_flag),
  "cnt IQR upper bound",            hour_bounds[["upper"]],          day_bounds[["upper"]],
  "casual + registered != cnt",     sum_mismatch_hour,               sum_mismatch_day,
  "weekday code != calendar day",   wd_mismatch_hour,                wd_mismatch_day,
  "Daily cnt != sum of hourly cnt", daily_sum_mismatch,              daily_sum_mismatch,
  "Rows (cleaned)",                 nrow(clean_hour),                nrow(clean_day),
  "Columns (cleaned)",              ncol(clean_hour),                ncol(clean_day)
)
save_table(quality_summary, "quality_summary")
save_table(cleaning_log,    "cleaning_log")

# ---- 5. Save cleaned data ---------------------------------------------------
log_step("01_clean: saving cleaned datasets")
readr::write_csv(
  dplyr::mutate(clean_hour, datetime = format(datetime, "%Y-%m-%d %H:%M:%S")),
  PATHS$clean_hour, na = "NA"
)
readr::write_csv(clean_day, PATHS$clean_day, na = "NA")

# ---- 6. Data dictionary -----------------------------------------------------
# Descriptions/units are documentation; the type column is read from the
# actual cleaned data so it always matches the file.
dict_text <- tibble::tribble(
  ~field, ~unit, ~description, ~source, ~role, ~transformation,
  "instant", "-", "Row index from the source file", "UCI: instant", "ID", "None",
  "date", "YYYY-MM-DD", "Calendar date", "UCI: dteday", "Time index", "Parsed as Date",
  "hr", "hour 0-23", "Hour of day (hourly file only)", "UCI: hr", "Predictor (via hour block)", "None",
  "datetime", "YYYY-MM-DD HH:MM:SS", "Date + hour (local D.C. clock time, stored with UTC label to avoid DST artefacts; hourly file only)", "Derived", "Time index", "date + hr hours",
  "year", "category", "Year (2011, 2012)", "UCI: yr", "Predictor", "0/1 -> 2011/2012",
  "season", "category", "Season: Winter, Spring, Summer, Fall", "UCI: season", "Predictor", "1-4 -> Winter/Spring/Summer/Fall (checked against months)",
  "month", "category", "Month (Jan-Dec)", "UCI: mnth", "Descriptive", "1-12 -> month.abb",
  "weekday", "category", "Day of week (Sun-Sat)", "UCI: weekday", "Descriptive", "0-6 -> Sun-Sat (0 = Sunday)",
  "holiday", "category", "Public holiday (Yes/No)", "UCI: holiday", "Descriptive", "0/1 -> No/Yes",
  "workingday", "category", "Working day: not weekend and not holiday (Yes/No)", "UCI: workingday", "Predictor / group", "0/1 -> No/Yes",
  "weather", "category", "Weather: Clear, Mist/Cloudy, Rain/Snow", "UCI: weathersit", "Predictor / group", "1-3 labelled; code 4 merged into 3",
  "temp_c", "degrees C", "Air temperature", "UCI: temp", "Predictor / covariate", "temp x 41",
  "atemp_c", "degrees C", "Feels-like temperature", "UCI: atemp", "Excluded (collinear with temp_c)", "atemp x 50",
  "humidity", "percent", "Relative humidity; 0 readings set to NA", "UCI: hum", "Predictor", "hum x 100; 0 -> NA; imputed later with TRAINING median",
  "windspeed_kmh", "km/h", "Wind speed; 0 readings set to NA", "UCI: windspeed", "Predictor", "windspeed x 67; 0 -> NA; imputed later with TRAINING median",
  "casual", "rentals", "Rentals by casual (non-member) users", "UCI: casual", "Descriptive only (leaks target)", "None",
  "registered", "rentals", "Rentals by registered members", "UCI: registered", "Descriptive only (leaks target)", "None",
  "cnt", "rentals", "Total rentals in the hour/day (casual + registered)", "UCI: cnt", "Target / outcome", "None",
  "windspeed_zero_flag", "0/1", "1 if the raw windspeed was 0 (treated as missing)", "Derived", "Audit flag", "windspeed == 0",
  "humidity_zero_flag", "0/1", "1 if the raw humidity was 0 (treated as missing)", "Derived", "Audit flag", "hum == 0",
  "cnt_outlier_flag", "0/1", "1 if cnt is outside the IQR fences (Q1 - 1.5 IQR, Q3 + 1.5 IQR); computed separately for each file", "Derived", "Audit flag", "IQR rule; rows kept"
)

col_type <- function(x) {
  if (inherits(x, "Date")) "date" else if (inherits(x, "POSIXct")) "datetime"
  else if (is.factor(x)) "factor" else if (is.integer(x)) "integer"
  else if (is.numeric(x)) "numeric" else class(x)[1]
}
data_dictionary <- tibble::tibble(
  field = names(clean_hour),
  type  = vapply(clean_hour, col_type, character(1))
) |>
  dplyr::left_join(dict_text, by = "field") |>
  dplyr::mutate(in_daily_file = dplyr::if_else(field %in% names(clean_day), "Yes", "No"))

if (anyNA(data_dictionary$description)) {
  stop("Data dictionary is missing a description for: ",
       paste(data_dictionary$field[is.na(data_dictionary$description)], collapse = ", "),
       call. = FALSE)
}
readr::write_csv(data_dictionary, PATHS$dictionary)

# ---- 7. Console summary -----------------------------------------------------
log_step("01_clean: quality summary")
print(as.data.frame(quality_summary), row.names = FALSE)
cat("\nSaved:", basename(PATHS$clean_hour), "|", basename(PATHS$clean_day), "|",
    basename(PATHS$dictionary), "| quality_summary.csv | cleaning_log.csv\n")
