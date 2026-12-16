# =============================================================================
# RideWise | R/07_timeseries.R   (Guide part G: time-series analytics)
#
# Q4 Outlook: what daily demand should we expect over the next 8 weeks?
#
# Steps
#   1. Daily rentals as a ts with frequency 7 (weekly cycle). 731 genuine
#      consecutive days, no gaps (checked in 01_clean.R).
#   2. STL decomposition: trend + weekly seasonality + remainder.
#   3. Chronological split: TRAIN 2011-01-01 to 2012-11-05 (675 days),
#      HOLDOUT the last 56 days (2012-11-06 to 2012-12-31). No shuffling.
#   4. Models on TRAIN: naive, seasonal naive (baseline), ETS, auto.arima.
#      Holdout MAE, RMSE, MAPE; best model by MAPE; Ljung-Box on residuals.
#   5. Refit the best model's specification on all 731 days and forecast
#      56 days (2013-01-01 to 2013-02-25) with 80% and 95% intervals.
#
# The forecast is ILLUSTRATIVE: the data end in December 2012, so "the next
# 8 weeks" are early 2013 and cannot be checked against real values here.
# =============================================================================

if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages(require_packages("forecast"))

ALPHA   <- 0.05
H       <- 56                     # 8 weeks
day     <- load_clean("day") |> dplyr::arrange(date)
TRAIN_END <- as.Date("2012-11-05")

# Guard: the series must be complete and daily, or ts() would be wrong.
if (any(diff(day$date) != 1)) stop("Daily series has gaps; time-series step cannot run.", call. = FALSE)

full_ts  <- stats::ts(day$cnt, frequency = 7)
n_train  <- sum(day$date <= TRAIN_END)
train_ts <- stats::ts(day$cnt[seq_len(n_train)], frequency = 7)
holdout  <- day[(n_train + 1):nrow(day), c("date", "cnt")]
if (n_train != 675 || nrow(holdout) != H) {
  stop("Expected 675 training days and a 56-day holdout; got ", n_train, " and ", nrow(holdout), call. = FALSE)
}
log_step(sprintf("07_timeseries: train %s to %s (%d days), holdout %s to %s (%d days)",
                 min(day$date), TRAIN_END, n_train, min(holdout$date), max(holdout$date), nrow(holdout)))

# =============================================================================
# 1. STL decomposition (full series)
# =============================================================================
stl_fit <- stats::stl(full_ts, s.window = "periodic", robust = TRUE)
comp <- tibble::tibble(
  date      = day$date,
  observed  = day$cnt,
  trend     = as.numeric(stl_fit$time.series[, "trend"]),
  seasonal  = as.numeric(stl_fit$time.series[, "seasonal"]),
  remainder = as.numeric(stl_fit$time.series[, "remainder"])
)
save_table(dplyr::mutate(comp, dplyr::across(trend:remainder, \(x) round(x, 1))), "ts_stl_components")

# Strength of trend and weekly seasonality (0 = none, 1 = very strong),
# as defined by Hyndman & Athanasopoulos (FPP3, section 4.3).
strength_trend    <- max(0, 1 - stats::var(comp$remainder) / stats::var(comp$trend + comp$remainder))
strength_seasonal <- max(0, 1 - stats::var(comp$remainder) / stats::var(comp$seasonal + comp$remainder))
weekly_pattern <- comp |>
  dplyr::mutate(weekday = factor(LEVELS$weekday[lubridate::wday(date)], levels = LEVELS$weekday)) |>
  dplyr::group_by(weekday) |>
  dplyr::summarise(seasonal_effect = round(mean(seasonal), 1), .groups = "drop")
save_table(weekly_pattern, "ts_weekly_pattern")

# =============================================================================
# 2. Candidate models on TRAIN, evaluated on the HOLDOUT
# =============================================================================
log_step("07_timeseries: fitting naive, seasonal naive, ETS, ARIMA")
fits <- list(
  naive          = forecast::naive(train_ts, h = H, level = c(80, 95)),
  seasonal_naive = forecast::snaive(train_ts, h = H, level = c(80, 95)),
  ets            = forecast::ets(train_ts),
  arima          = forecast::auto.arima(train_ts)
)
fcs <- list(
  naive          = fits$naive,
  seasonal_naive = fits$seasonal_naive,
  ets            = forecast::forecast(fits$ets,   h = H, level = c(80, 95)),
  arima          = forecast::forecast(fits$arima, h = H, level = c(80, 95))
)
model_desc <- c(
  naive          = "Naive (tomorrow = today)",
  seasonal_naive = "Seasonal naive (same weekday last week) - baseline",
  ets            = paste("ETS", fits$ets$method),
  arima          = paste("ARIMA", sub("ARIMA", "", forecast:::arima.string(fits$arima, padding = FALSE)))
)

accuracy_tab <- purrr::imap_dfr(fcs, function(fc, name) {
  pred <- as.numeric(fc$mean); act <- holdout$cnt
  tibble::tibble(model = name, description = model_desc[[name]],
                 mae  = mean(abs(act - pred)),
                 rmse = sqrt(mean((act - pred)^2)),
                 mape = 100 * mean(abs((act - pred) / act)),
                 # Median APE: not dominated by a few very low (holiday) days
                 mdape = 100 * stats::median(abs((act - pred) / act)),
                 worst_day = holdout$date[which.max(abs((act - pred) / act))],
                 worst_day_ape = 100 * max(abs((act - pred) / act)),
                 coverage_95 = 100 * mean(act >= fc$lower[, "95%"] & act <= fc$upper[, "95%"]))
})
best <- accuracy_tab$model[which.min(accuracy_tab$mape)]
baseline_mape <- accuracy_tab$mape[accuracy_tab$model == "seasonal_naive"]
accuracy_tab <- accuracy_tab |>
  dplyr::mutate(best = model == best,
                vs_baseline_mape = round(mape - baseline_mape, 1),
                dplyr::across(c(mae, rmse), \(x) round(x, 1)),
                dplyr::across(c(mape, mdape, worst_day_ape, coverage_95), \(x) round(x, 1)))
save_table(accuracy_tab, "ts_holdout_accuracy")

holdout_fc <- purrr::imap_dfr(fcs, function(fc, name) {
  tibble::tibble(model = name, date = holdout$date, actual = holdout$cnt,
                 forecast = as.numeric(fc$mean),
                 lo80 = fc$lower[, "80%"], hi80 = fc$upper[, "80%"],
                 lo95 = fc$lower[, "95%"], hi95 = fc$upper[, "95%"])
}) |> dplyr::mutate(dplyr::across(forecast:hi95, \(x) round(x, 1)))
save_table(holdout_fc, "ts_holdout_forecasts")

# Residual check (Ljung-Box, 14 lags = two weeks) for every model.
ljung <- purrr::imap_dfr(fcs, function(fc, name) {
  r  <- stats::residuals(fc)
  fitdf <- if (name == "arima") sum(forecast::arimaorder(fits$arima)[c(1, 3, 4, 6)], na.rm = TRUE) else 0
  bt <- stats::Box.test(r, lag = 14, type = "Ljung-Box", fitdf = fitdf)
  tibble::tibble(model = name, lags = 14, fitdf = fitdf, q_statistic = round(unname(bt$statistic), 2),
                 p_value = bt$p.value, p_display = fmt_p(bt$p.value),
                 result = ifelse(bt$p.value < ALPHA,
                                 "Residuals still autocorrelated: some pattern is not captured",
                                 "Residuals look like white noise"))
})
save_table(ljung, "ts_residual_checks")

# =============================================================================
# 3. Refit the best model's specification on all 731 days and forecast
# =============================================================================
log_step(sprintf("07_timeseries: refitting best model (%s) on all 731 days", best))
refit_best <- function(name) {
  switch(name,
    naive          = forecast::naive(full_ts, h = H, level = c(80, 95)),
    seasonal_naive = forecast::snaive(full_ts, h = H, level = c(80, 95)),
    ets = {
      # Same model form (error, trend, season, damping), parameters re-estimated.
      cmp <- fits$ets$components
      forecast::forecast(forecast::ets(full_ts, model = paste0(cmp[1:3], collapse = ""),
                                       damped = as.logical(cmp[4])),
                         h = H, level = c(80, 95))
    },
    arima = {
      ord <- forecast::arimaorder(fits$arima)
      has_const <- any(c("drift", "intercept") %in% names(stats::coef(fits$arima)))
      forecast::forecast(forecast::Arima(full_ts, order = ord[1:3],
                                         seasonal = if (length(ord) > 3) ord[4:6] else c(0, 0, 0),
                                         include.constant = has_const),
                         h = H, level = c(80, 95))
    })
}
final_fc <- refit_best(best)
fc_dates <- seq(max(day$date) + 1, by = "day", length.out = H)

forecast_tab <- tibble::tibble(
  date  = fc_dates,
  day_ahead = seq_len(H),
  forecast = as.numeric(final_fc$mean),
  lo80 = as.numeric(final_fc$lower[, "80%"]), hi80 = as.numeric(final_fc$upper[, "80%"]),
  lo95 = as.numeric(final_fc$lower[, "95%"]), hi95 = as.numeric(final_fc$upper[, "95%"])
) |>
  dplyr::mutate(dplyr::across(forecast:hi95, \(x) round(x, 1)),
                lo80_floor0 = pmax(lo80, 0), lo95_floor0 = pmax(lo95, 0),  # rentals cannot be negative
                model = best)
save_table(forecast_tab, "ts_forecast")

saveRDS(list(train_fits = fits, best = best, final_forecast = final_fc, stl = stl_fit,
             train_end = TRAIN_END, horizon = H),
        file.path(PATHS$models, "timeseries_models.rds"))

# =============================================================================
# 4. Figures
# =============================================================================
log_step("07_timeseries: figures")
stl_long <- comp |>
  tidyr::pivot_longer(observed:remainder, names_to = "component", values_to = "value") |>
  dplyr::mutate(component = factor(component, levels = c("observed", "trend", "seasonal", "remainder"),
                                   labels = c("Observed", "Trend", "Weekly seasonal", "Remainder")))
p_stl <- ggplot(stl_long, aes(date, value)) +
  geom_line(colour = RW_COLS$blue, linewidth = 0.4) +
  facet_wrap(~ component, ncol = 1, scales = "free_y") +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "STL decomposition of daily rentals (weekly period)",
       subtitle = sprintf("Strength of trend = %.2f, strength of weekly seasonality = %.2f (0 = none, 1 = strong)",
                          strength_trend, strength_seasonal),
       x = NULL, y = NULL) +
  theme_ridewise() +
  theme(strip.text = element_text(face = "bold", hjust = 0, colour = RW_COLS$navy))
save_figure(p_stl, "ts_01_stl", width = 10, height = 7)

recent <- dplyr::filter(day, date > TRAIN_END - 90, date <= TRAIN_END)
best_hold <- dplyr::filter(holdout_fc, model == best)
p_hold <- ggplot() +
  geom_ribbon(data = best_hold, aes(date, ymin = lo95, ymax = hi95), fill = RW_COLS$blue, alpha = 0.12) +
  geom_line(data = recent, aes(date, cnt), colour = "#9AA9C2") +
  geom_line(data = holdout, aes(date, cnt, linetype = "Actual (holdout)"), colour = RW_COLS$navy) +
  geom_line(data = holdout_fc, aes(date, forecast, colour = model), linewidth = 0.8) +
  geom_vline(xintercept = TRAIN_END, linetype = "dotted", colour = RW_COLS$muted) +
  scale_colour_manual(values = c(naive = "#9AA9C2", seasonal_naive = RW_COLS$orange,
                                 ets = RW_COLS$green, arima = RW_COLS$blue),
                      labels = function(x) paste0(x, ifelse(x == best, " (best)", ""))) +
  scale_linetype_manual(values = c("Actual (holdout)" = "solid")) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Holdout test: last 56 days (6 Nov - 31 Dec 2012)",
       subtitle = sprintf("Best by MAPE: %s (MAPE %.1f%% vs seasonal-naive baseline %.1f%%). Band = its 95%% interval",
                          best, min(accuracy_tab$mape), baseline_mape),
       x = NULL, y = "Rentals per day", colour = "Forecast", linetype = NULL) +
  theme_ridewise()
save_figure(p_hold, "ts_02_holdout_comparison", width = 10)

last_days <- dplyr::filter(day, date > max(date) - 120)
p_fc <- ggplot() +
  geom_ribbon(data = forecast_tab, aes(date, ymin = lo95_floor0, ymax = hi95, fill = "95% interval")) +
  geom_ribbon(data = forecast_tab, aes(date, ymin = lo80_floor0, ymax = hi80, fill = "80% interval")) +
  geom_line(data = last_days, aes(date, cnt), colour = RW_COLS$navy, linewidth = 0.4) +
  geom_line(data = forecast_tab, aes(date, forecast), colour = RW_COLS$blue, linewidth = 1) +
  scale_fill_manual(values = c("95% interval" = "#D6DEF7", "80% interval" = "#A9BAF0")) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = sprintf("8-week illustrative forecast (%s refit on all 731 days)", best),
       subtitle = "Data end on 31 Dec 2012, so this forecast of Jan-Feb 2013 cannot be validated; lower bounds floored at 0",
       x = NULL, y = "Rentals per day", fill = NULL) +
  theme_ridewise()
save_figure(p_fc, "ts_03_forecast_8weeks", width = 10)

# =============================================================================
# 5. Findings
# =============================================================================
b <- accuracy_tab[accuracy_tab$model == best, ]
lb_best <- ljung[ljung$model == best, ]
wk_hi <- weekly_pattern[which.max(weekly_pattern$seasonal_effect), ]
wk_lo <- weekly_pattern[which.min(weekly_pattern$seasonal_effect), ]
# The seasonal-naive baseline copies the LAST training week; record what
# that week looked like (an unusual week makes the baseline look worse).
last_week <- day[(n_train - 6):n_train, c("date", "cnt")]
lw_min    <- last_week[which.min(last_week$cnt), ]

findings <- tibble::tibble(
  topic = c("decomposition", "holdout", "baseline_note", "residuals", "forecast", "uncertainty"),
  finding = c(
    sprintf("STL shows a strong trend (strength %.2f) and a %s weekly cycle (strength %.2f): %s is the strongest weekday (%s vs average) and %s the weakest (%s).",
            strength_trend, ifelse(strength_seasonal < 0.3, "weak", ifelse(strength_seasonal < 0.6, "moderate", "strong")),
            strength_seasonal, wk_hi$weekday, sprintf("%+.0f", wk_hi$seasonal_effect),
            wk_lo$weekday, sprintf("%+.0f", wk_lo$seasonal_effect)),
    sprintf("On the 56-day holdout the best model is %s (MAPE %.1f%%, MAE %s, RMSE %s), compared with the seasonal-naive baseline at MAPE %.1f%%. %d%% of actual days fell inside its 95%% interval. MAPE is inflated by a few very low holiday-season days: the worst is %s (%.0f%% error), and the median absolute %% error is %.1f%%.",
            b$description, b$mape, scales::comma(b$mae), scales::comma(b$rmse), baseline_mape,
            round(b$coverage_95), format(b$worst_day, "%d %b %Y"), b$worst_day_ape, b$mdape),
    sprintf("The seasonal-naive baseline repeats the last training week (%s to %s), which contains an unusually low day (%s: %s rentals vs a week median of %s). Its weekly dips in the holdout come from that one week, so the baseline is somewhat penalised.",
            format(min(last_week$date), "%d %b"), format(max(last_week$date), "%d %b %Y"),
            format(lw_min$date, "%d %b"), scales::comma(lw_min$cnt),
            scales::comma(stats::median(last_week$cnt))),
    sprintf("Ljung-Box test on the %s residuals (14 lags): Q = %.1f, %s. %s.",
            best, lb_best$q_statistic, p_txt(lb_best$p_value), lb_best$result),
    sprintf("Refit on all 731 days, the model forecasts an average of %s rentals/day over the next 8 weeks (95%% interval on day 56: %s to %s).",
            scales::comma(round(mean(forecast_tab$forecast))),
            scales::comma(round(forecast_tab$lo95_floor0[H])), scales::comma(round(forecast_tab$hi95[H]))),
    "The forecast is illustrative: the data end in December 2012, the weekly ts cannot see the yearly cycle beyond its trend, and the intervals widen quickly. Use it for planning ranges, not exact numbers."
  )
)
save_table(findings, "ts_findings")

log_step("07_timeseries: results")
print(as.data.frame(dplyr::select(accuracy_tab, model, description, mae, rmse, mape, coverage_95, best)),
      row.names = FALSE)
cat("\n")
print(as.data.frame(dplyr::select(ljung, model, q_statistic, p_display)), row.names = FALSE)
cat("\n")
for (f in findings$finding) cat("-", f, "\n")
