# =============================================================================
# RideWise | R/08_recommendations.R   (synthesis for the dashboard and report)
#
# Turns the results saved by 02-07 into recommendations for the operator's
# decision question:
#   "How should the operator size the active fleet, schedule rebalancing
#    crews and time maintenance so supply meets rental demand?"
#
# The wording is ours; EVERY number inside it is read from outputs/tables, so
# the recommendations update automatically if the analysis changes.
#
# Output: outputs/tables/recommendations.csv
#         outputs/tables/key_findings.csv     (4 headline findings, screen 01)
#         outputs/tables/model_status.csv     (3 model cards, screen 01)
#         outputs/tables/limitations.csv
# =============================================================================

if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))

tab <- function(name) {
  path <- file.path(PATHS$tables, paste0(name, ".csv"))
  if (!file.exists(path)) stop("Missing ", name, ".csv: run scripts 01-07 first.", call. = FALSE)
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
}

kpi      <- tab("kpi_overview")
profile  <- tab("eda_hourly_profile")
weather  <- tab("eda_daily_by_weather")
tests    <- tab("inference_tests")
chisq    <- tab("inference_chisq_table")
reg_m    <- tab("regression_metrics")
reg_c    <- tab("regression_coefficients")
cls_eval <- tab("classification_evaluation")
cls_sum  <- tab("classification_summary")
cls_or   <- tab("classification_odds_ratios")
anc_adj  <- tab("ancova_adjusted_means")
ts_acc   <- tab("ts_holdout_accuracy")
ts_fc    <- tab("ts_forecast")
quality  <- tab("quality_summary")
lims_inf <- tab("inference_limitations")
day      <- load_clean("day")

kv   <- function(k) kpi$value[kpi$kpi == k]
csum <- function(m) cls_sum$value[cls_sum$metric == m]
fmt  <- function(x) scales::comma(round(x))

# ---- Numbers used in the text ------------------------------------------------
wd <- dplyr::filter(profile, workingday == "Yes") |> dplyr::arrange(hr)
we <- dplyr::filter(profile, workingday == "No")  |> dplyr::arrange(hr)
wd_pm <- wd[which.max(wd$mean_cnt), ]
wd_am <- dplyr::filter(wd, hr < 12) |> dplyr::slice_max(mean_cnt, n = 1)
we_pk <- we[which.max(we$mean_cnt), ]
night_mean <- mean(wd$mean_cnt[wd$hr <= 5])
cutoff     <- csum("cutoff_cnt")
f1_thr     <- csum("f1_threshold")
auc        <- csum("auc")
f1_row     <- cls_eval[grepl("F1-optimal", cls_eval$threshold_rule), ]

final_reg  <- reg_m$model[reg_m$selected]
rain_coef  <- reg_c$estimate[reg_c$model == final_reg & reg_c$term == "weatherRain/Snow"]
mist_coef  <- reg_c$estimate[reg_c$model == final_reg & reg_c$term == "weatherMist/Cloudy"]
reg_row    <- reg_m[reg_m$selected, ]

winter_pct <- chisq$pct_high[chisq$season == "Winter"]
summer_pct <- chisq$pct_high[chisq$season == "Summer"]
month_means <- day |> dplyr::group_by(month) |> dplyr::summarise(m = mean(cnt), .groups = "drop")
low_months  <- as.character(month_means$month[order(month_means$m)][1:3])

ts_best   <- ts_acc[ts_acc$best, ]
fc_mean   <- mean(ts_fc$forecast)
fc_lo     <- mean(ts_fc$lo80_floor0)
fc_hi     <- mean(ts_fc$hi80)
growth    <- kv("growth_2012_vs_2011")
peak_hour_mean <- kv("peak_window_mean_per_hour")
adj_clear <- anc_adj$adjusted_mean[anc_adj$weather == "Clear"]
adj_rain  <- anc_adj$adjusted_mean[anc_adj$weather == "Rain/Snow"]

# ---- 4 recommendations ------------------------------------------------------
recommendations <- tibble::tribble(
  ~id, ~title, ~action, ~owner, ~when, ~evidence, ~evidence_page,
  1, "Size the active fleet for the working-day evening peak",
  sprintf("Have the full active fleet available from %02d:00 to %02d:00 on working days, when demand averages %s rentals/hour, and plan around the high-demand line of %s rentals/hour. Use the hourly model at threshold %.2f as a next-day alert for high-demand hours.",
          kv("peak_window_start_hr"), kv("peak_window_start_hr") + 2, fmt(peak_hour_mean), fmt(cutoff), f1_thr),
  "Operations manager", "Daily planning, the evening before",
  sprintf("Peak window from the hourly profile; classifier ROC AUC %.3f, recall %.2f at threshold %.2f on unseen hours.",
          auc, f1_row$recall, f1_thr),
  "03 Explore, 06 Classification",

  2, "Schedule rebalancing crews before each peak",
  sprintf("On working days, finish rebalancing before the %02d:00 morning peak (%s/hour) and the %02d:00 evening peak (%s/hour). On weekends and holidays, shift crews to late morning, ahead of the %02d:00 peak (%s/hour).",
          wd_am$hr, fmt(wd_am$mean_cnt), wd_pm$hr, fmt(wd_pm$mean_cnt), we_pk$hr, fmt(we_pk$mean_cnt)),
  "Field operations lead", "Every day: 06:00-08:00 and 15:00-17:00 (weekends 10:00-12:00)",
  sprintf("Working day vs weekend totals barely differ (t-test %s) but their hourly shapes do; evening-peak hours have %.1f times the odds of high demand vs midday.",
          tests$p_display[tests$test == "ttest_workingday"] |> (\(p) paste("p", ifelse(grepl("<", p), p, paste("=", p))))(),
          cls_or$odds_ratio[cls_or$term == "hour_blockEvening peak (16-19)"]),
  "03 Explore, 04 Hypothesis tests",

  3, "Time maintenance for low-demand windows",
  sprintf("Do heavy maintenance at night (00:00-05:00, about %s rentals/hour), on forecast Rain/Snow days and in the quietest months (%s). Rain/Snow days are associated with %s fewer rentals/day than Clear days, even at the same temperature.",
          fmt(night_mean), paste(low_months, collapse = ", "), fmt(abs(rain_coef))),
  "Maintenance supervisor", "Nightly; on rain/snow forecasts; Dec-Feb for major overhauls",
  sprintf("Regression (%s model) Rain/Snow coefficient %s; ANCOVA adjusted means Clear %s vs Rain/Snow %s; only %.1f%% of Winter days are high-demand vs %.1f%% in Summer.",
          final_reg, fmt(rain_coef), fmt(adj_clear), fmt(adj_rain), winter_pct, summer_pct),
  "05 Regression, 07 ANCOVA, 04 Hypothesis tests",

  4, "Plan the next 8 weeks with ranges, not single numbers",
  sprintf("Budget for about %s rentals/day over the next 8 weeks (80%% range roughly %s-%s on average). Keep part of the fleet in maintenance rotation during this low season, and plan the spring ramp-up early: demand grew %s from 2011 to 2012.",
          fmt(fc_mean), fmt(fc_lo), fmt(fc_hi), scales::percent(growth, accuracy = 0.1)),
  "Fleet planning / management", "Monthly review; re-forecast as new data arrive",
  sprintf("%s forecast; holdout MAPE %.1f%% (median APE %.1f%%) vs seasonal-naive baseline %.1f%%.",
          ts_best$description, ts_best$mape, ts_best$mdape,
          ts_acc$mape[ts_acc$model == "seasonal_naive"]),
  "08 Forecast"
)
save_table(recommendations, "recommendations")

# ---- 4 headline findings for the overview screen ----------------------------
anova <- tests[tests$test == "anova_weather", ]
key_findings <- tibble::tibble(
  id = 1:4,
  title = c("Weather matters", "Temperature and year drive volume",
            "Peaks are predictable", "Commuter rhythm"),
  text = c(
    sprintf("Mean daily rentals differ by weather (F = %.1f, %s, eta-squared %.2f): Clear %s vs Rain/Snow %s per day.",
            anova$statistic, ifelse(grepl("<", anova$p_display), paste("p", anova$p_display), paste("p =", anova$p_display)),
            anova$effect_value, fmt(weather$mean_cnt[weather$weather == "Clear"]),
            fmt(weather$mean_cnt[weather$weather == "Rain/Snow"])),
    sprintf("The %s regression explains %.0f%% of daily variation (test RMSE %s). 2012 is associated with %s more rentals/day than 2011.",
            final_reg, 100 * reg_row$r2, fmt(reg_row$test_rmse),
            fmt(reg_c$estimate[reg_c$model == final_reg & reg_c$term == "year2012"])),
    sprintf("A logistic model flags high-demand hours (> %s rentals) with ROC AUC %.3f on unseen hours.", fmt(cutoff), auc),
    sprintf("Working days peak at %02d:00 and %02d:00; weekends peak at %02d:00. Total demand is similar, timing is not.",
            wd_am$hr, wd_pm$hr, we_pk$hr)
  )
)
save_table(key_findings, "key_findings")

# ---- 3 model status cards ----------------------------------------------------
cls50 <- cls_eval[cls_eval$threshold_rule == "Default 0.50", ]
model_status <- tibble::tibble(
  model = c("Daily demand regression", "Peak-hour classifier", "8-week forecast"),
  method = c(sprintf("Linear regression (%s)", final_reg), "Logistic regression (glm)", ts_best$description),
  headline = c(sprintf("Test R² %.2f", reg_row$test_r2), sprintf("AUC %.3f", auc),
               sprintf("MdAPE %.1f%%", ts_best$mdape)),
  detail = c(sprintf("RMSE %s / MAE %s rentals per day on %d held-out days", fmt(reg_row$test_rmse),
                     fmt(reg_row$test_mae), reg_row$n_test),
             sprintf("F1 %.2f at 0.50, %.2f at %.2f; baseline accuracy %.3f", cls50$f1, f1_row$f1, f1_thr,
                     cls_eval$accuracy[cls_eval$model == "Majority-class baseline"]),
             sprintf("MAPE %.1f%% on the 56-day holdout vs %.1f%% baseline; illustrative beyond 2012", ts_best$mape,
                     ts_acc$mape[ts_acc$model == "seasonal_naive"])),
  status = c("Validated on test set", "Validated on test set", "Validated on holdout (illustrative)")
)
save_table(model_status, "model_status")

# ---- Limitations (one list used by dashboard + report) ----------------------
q <- function(m) quality$hourly[quality$metric == m]
limitations <- tibble::tibble(
  limitation = c("Observational data", "Autocorrelation", "Two years only", "Missing hours",
                 "Sensor zeros", "Single city", "Forecast horizon"),
  detail = c(
    "No variable was randomly assigned, so all results are associations, not causes.",
    lims_inf$note[lims_inf$limitation == "Autocorrelation"],
    "2011-2012 only: two yearly cycles are too few to estimate yearly seasonality reliably, and the system was still growing.",
    sprintf("%s of %s calendar hours are absent from the hourly file; they were recorded, not filled.",
            fmt(q("Absent calendar periods")), fmt(q("Expected calendar periods"))),
    sprintf("%s hourly windspeed zeros and %s humidity zeros were treated as missing and imputed with training medians.",
            fmt(q("Windspeed zero -> NA")), fmt(q("Humidity zero -> NA"))),
    "Capital Bikeshare (Washington D.C.) only; results may not transfer to other cities or to today's fleet.",
    "The data end on 31 Dec 2012, so the 8-week forecast cannot be validated and is illustrative."
  )
)
save_table(limitations, "limitations")

log_step("08_recommendations: saved")
for (i in seq_len(nrow(recommendations))) {
  cat(sprintf("%d. %s\n   %s\n", i, recommendations$title[i], recommendations$action[i]))
}
