# =============================================================================
# RideWise | R/02_eda.R   (Guide part B: descriptive analytics & EDA)
#
# Input : cleaned hourly and daily data (from 01_clean.R)
# Output: outputs/tables/descriptive_stats.csv   mean, sd, median, min, max, skew
#         outputs/tables/eda_daily_by_weather.csv
#         outputs/tables/eda_hourly_profile.csv
#         outputs/tables/eda_daily_trend.csv
#         outputs/tables/kpi_overview.csv        headline KPIs for the dashboard
#         outputs/tables/eda_findings.csv        interpretations built from numbers
#         outputs/figures/eda_01 ... eda_05 PNGs
#
# All numbers in the findings sentences are computed here, never typed in.
# =============================================================================

if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))

log_step("02_eda: loading cleaned data")
hour <- load_clean("hour")
day  <- load_clean("day")

# ---- 1. Descriptive statistics table ---------------------------------------
num_vars <- c("cnt", "casual", "registered", "temp_c", "atemp_c",
              "humidity", "windspeed_kmh")

describe <- function(df, dataset) {
  purrr::map_dfr(num_vars, function(v) {
    x <- df[[v]]
    tibble::tibble(
      dataset  = dataset,
      variable = v,
      n        = sum(!is.na(x)),
      missing  = sum(is.na(x)),
      mean     = mean(x, na.rm = TRUE),
      sd       = stats::sd(x, na.rm = TRUE),
      median   = stats::median(x, na.rm = TRUE),
      min      = min(x, na.rm = TRUE),
      max      = max(x, na.rm = TRUE),
      skew     = skewness(x)
    )
  })
}
desc_stats <- dplyr::bind_rows(describe(hour, "hourly"), describe(day, "daily")) |>
  dplyr::mutate(dplyr::across(mean:skew, \(x) round(x, 2)))
save_table(desc_stats, "descriptive_stats")

# ---- 2. Summary tables behind each chart -----------------------------------
# Mean daily rentals by weather, with a 95% confidence interval for the mean.
by_weather <- day |>
  dplyr::group_by(weather) |>
  dplyr::summarise(
    days      = dplyr::n(),
    mean_cnt  = mean(cnt),
    sd_cnt    = stats::sd(cnt),
    median_cnt = stats::median(cnt),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    se      = sd_cnt / sqrt(days),
    ci_low  = mean_cnt - stats::qt(0.975, days - 1) * se,
    ci_high = mean_cnt + stats::qt(0.975, days - 1) * se
  )
save_table(by_weather, "eda_daily_by_weather")

# Mean rentals for each hour of the day, working days vs weekends/holidays.
hourly_profile <- hour |>
  dplyr::group_by(workingday, hr) |>
  dplyr::summarise(mean_cnt = mean(cnt), hours = dplyr::n(), .groups = "drop") |>
  dplyr::mutate(day_type = dplyr::if_else(workingday == "Yes",
                                          "Working day", "Weekend / holiday"))
save_table(hourly_profile, "eda_hourly_profile")

# Daily series with a trailing 7-day moving average (first 6 days are NA).
daily_trend <- day |>
  dplyr::arrange(date) |>
  dplyr::transmute(date, cnt,
                   ma7 = as.numeric(stats::filter(cnt, rep(1 / 7, 7), sides = 1)))
save_table(daily_trend, "eda_daily_trend")

# ---- 3. Charts -------------------------------------------------------------
log_step("02_eda: building charts")

# 3.1 Distribution of hourly rentals
hour_median <- stats::median(hour$cnt)
p1 <- ggplot(hour, aes(cnt)) +
  geom_histogram(binwidth = 25, boundary = 0, fill = RW_COLS$blue,
                 colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = hour_median, colour = RW_COLS$orange,
             linewidth = 0.8, linetype = "dashed") +
  annotate("text", x = hour_median, y = Inf, vjust = 1.5, hjust = -0.08,
           label = paste0("Median = ", scales::comma(hour_median)),
           colour = RW_COLS$orange, size = 3.3) +
  scale_x_continuous(labels = scales::comma) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Distribution of hourly rentals",
       subtitle = sprintf("%s hours; right-skewed (skewness = %.2f): most hours are quiet, a few are very busy",
                          scales::comma(nrow(hour)), skewness(hour$cnt)),
       x = "Rentals per hour", y = "Number of hours",
       caption = "Source: UCI Bike Sharing Dataset (Capital Bikeshare, 2011-2012)") +
  theme_ridewise()
save_figure(p1, "eda_01_hist_hourly_cnt")

# 3.2 Mean daily rentals by weather (bars with 95% CI)
p2 <- ggplot(by_weather, aes(weather, mean_cnt)) +
  geom_col(fill = RW_COLS$blue, width = 0.6) +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.15,
                colour = RW_COLS$navy) +
  geom_text(aes(y = ci_high, label = paste0(scales::comma(round(mean_cnt)),
                                            "\n(n = ", days, " days)")),
            vjust = -0.3, size = 3.3, colour = RW_COLS$navy, lineheight = 0.9) +
  scale_y_continuous(labels = scales::comma,
                     expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Mean daily rentals by weather condition",
       subtitle = "Bars show the mean; error bars show the 95% confidence interval",
       x = NULL, y = "Mean rentals per day") +
  theme_ridewise()
save_figure(p2, "eda_02_daily_by_weather")

# 3.3 Temperature vs daily rentals with a LOESS smoother
p3 <- ggplot(day, aes(temp_c, cnt)) +
  geom_point(colour = RW_COLS$blue, alpha = 0.45, size = 1.6) +
  geom_smooth(method = "loess", formula = y ~ x, colour = RW_COLS$orange,
              fill = RW_COLS$orange, alpha = 0.15, linewidth = 1) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Daily rentals vs air temperature",
       subtitle = "Each point is one day; orange line = LOESS smoother with 95% band",
       x = "Air temperature (°C)", y = "Rentals per day") +
  theme_ridewise()
save_figure(p3, "eda_03_temp_vs_daily_loess")

# 3.4 Hourly profile: working days vs weekends/holidays
p4 <- ggplot(hourly_profile, aes(hr, mean_cnt, colour = day_type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.4) +
  scale_colour_manual(values = c("Working day" = RW_COLS$blue,
                                 "Weekend / holiday" = RW_COLS$orange)) +
  scale_x_continuous(breaks = seq(0, 23, 2)) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Mean rentals by hour of day",
       subtitle = "Working days peak at commute times; weekends peak around midday",
       x = "Hour of day", y = "Mean rentals per hour", colour = NULL) +
  theme_ridewise()
save_figure(p4, "eda_04_hourly_profile_workingday")

# 3.5 Daily time plot with 7-day average
p5 <- ggplot(daily_trend, aes(date)) +
  geom_line(aes(y = cnt, colour = "Daily rentals"), linewidth = 0.3, alpha = 0.6) +
  geom_line(aes(y = ma7, colour = "7-day average"), linewidth = 0.9, na.rm = TRUE) +
  scale_colour_manual(values = c("Daily rentals" = "#9AA9C2",
                                 "7-day average" = RW_COLS$blue)) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b %Y",
               expand = expansion(mult = 0.01)) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Daily rentals, 2011-2012",
       subtitle = "Clear yearly seasonality (summer high, winter low) and growth from 2011 to 2012",
       x = NULL, y = "Rentals per day", colour = NULL) +
  theme_ridewise()
save_figure(p5, "eda_05_daily_trend_7day", width = 10)

# ---- 4. Headline KPIs (used by dashboard screen 01) ------------------------
total_by_year <- day |>
  dplyr::group_by(year) |>
  dplyr::summarise(total = sum(cnt), .groups = "drop")
growth <- total_by_year$total[total_by_year$year == "2012"] /
          total_by_year$total[total_by_year$year == "2011"] - 1

# Peak window = the busiest consecutive 2-hour block on working days.
wd_profile <- dplyr::filter(hourly_profile, workingday == "Yes") |> dplyr::arrange(hr)
two_hour   <- wd_profile$mean_cnt + dplyr::lead(wd_profile$mean_cnt)
peak_start <- wd_profile$hr[which.max(two_hour)]
peak_label <- sprintf("%02d:00-%02d:00", peak_start, peak_start + 2)

kpi_overview <- tibble::tribble(
  ~kpi,                         ~value,                     ~display,
  "total_rentals",              sum(day$cnt),               scales::comma(sum(day$cnt)),
  "avg_per_day",                mean(day$cnt),              scales::comma(round(mean(day$cnt))),
  "growth_2012_vs_2011",        growth,                     scales::percent(growth, accuracy = 0.1),
  "peak_window_start_hr",       peak_start,                 paste(peak_label, "(working days)"),
  "peak_window_mean_per_hour",  max(two_hour, na.rm = TRUE) / 2,
                                scales::comma(round(max(two_hour, na.rm = TRUE) / 2)),
  "days_covered",               nrow(day),                  as.character(nrow(day)),
  "hours_covered",              nrow(hour),                 scales::comma(nrow(hour))
)
save_table(kpi_overview, "kpi_overview")

# ---- 5. Interpretations, built from the computed numbers ------------------
w <- setNames(by_weather$mean_cnt, as.character(by_weather$weather))
wd_peak  <- wd_profile[which.max(wd_profile$mean_cnt), ]
wd_am    <- dplyr::filter(wd_profile, hr < 12)
wd_am_peak <- wd_am[which.max(wd_am$mean_cnt), ]
we_prof  <- dplyr::filter(hourly_profile, workingday == "No")
we_peak  <- we_prof[which.max(we_prof$mean_cnt), ]
temp_cor <- stats::cor(day$temp_c, day$cnt)
# Where does the LOESS curve (same settings as the chart) reach its peak?
lo_fit   <- stats::loess(cnt ~ temp_c, data = day)
lo_grid  <- tibble::tibble(temp_c = seq(min(day$temp_c), max(day$temp_c), by = 0.1))
lo_grid$fit <- stats::predict(lo_fit, lo_grid)
lo_peak  <- lo_grid[which.max(lo_grid$fit), ]
lo_top   <- lo_grid$fit[nrow(lo_grid)]   # fitted value at the hottest day
share_outlier <- mean(hour$cnt_outlier_flag)

eda_findings <- tibble::tibble(
  chart = c("eda_01_hist_hourly_cnt", "eda_02_daily_by_weather",
            "eda_03_temp_vs_daily_loess", "eda_04_hourly_profile_workingday",
            "eda_05_daily_trend_7day"),
  finding = c(
    sprintf("Hourly rentals are strongly right-skewed (median %s, mean %s, skewness %.2f). %.1f%% of hours are IQR outliers on the high side; they are real peak demand and are kept.",
            scales::comma(stats::median(hour$cnt)), scales::comma(round(mean(hour$cnt))),
            skewness(hour$cnt), 100 * share_outlier),
    sprintf("Clear days average %s rentals, Mist/Cloudy days %s and Rain/Snow days %s (%.0f%% lower than Clear). Whether this difference is statistically significant is tested in 03_inference.R.",
            scales::comma(round(w["Clear"])), scales::comma(round(w["Mist/Cloudy"])),
            scales::comma(round(w["Rain/Snow"])), 100 * (1 - w["Rain/Snow"] / w["Clear"])),
    sprintf("Daily rentals are associated with temperature (Pearson r = %.2f). The LOESS curve peaks at about %.1f °C (%s rentals/day) and falls to %s at the hottest temperature (%.1f °C), so the relationship is not purely linear.",
            temp_cor, lo_peak$temp_c, scales::comma(round(lo_peak$fit)),
            scales::comma(round(lo_top)), max(day$temp_c)),
    sprintf("Working days peak at %02d:00 (%s rentals/hour on average) with a second peak at %02d:00 (%s/hour), a pattern consistent with commuting. Weekends and holidays peak at %02d:00 (%s/hour).",
            wd_peak$hr, scales::comma(round(wd_peak$mean_cnt)),
            wd_am_peak$hr, scales::comma(round(wd_am_peak$mean_cnt)),
            we_peak$hr, scales::comma(round(we_peak$mean_cnt))),
    sprintf("Total rentals grew %s from 2011 to 2012 (%s to %s), with a strong yearly cycle: demand is highest in summer and lowest in winter.",
            scales::percent(growth, accuracy = 0.1),
            scales::comma(total_by_year$total[1]), scales::comma(total_by_year$total[2]))
  )
)
save_table(eda_findings, "eda_findings")

# ---- 6. Console summary -----------------------------------------------------
log_step("02_eda: descriptive statistics")
print(as.data.frame(desc_stats), row.names = FALSE)
log_step("02_eda: findings")
for (f in eda_findings$finding) cat("-", f, "\n")
cat("\nSaved 5 figures to outputs/figures/ and 6 tables to outputs/tables/\n")
