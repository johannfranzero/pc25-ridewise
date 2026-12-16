# =============================================================================
# RideWise | R/03_inference.R   (Guide part C: inferential statistics)
#
# Q1 Weather: do mean daily rentals differ across weather conditions?
#
# Tests (all on the DAILY data, 731 days):
#   1. One-way ANOVA   cnt ~ weather   (+ Welch ANOVA if variances differ,
#                                       Tukey HSD, eta-squared)
#   2. Welch t-test    cnt by workingday (+ Cohen's d)
#   3. Chi-square      high_demand_day x season (+ Cramer's V, expected counts)
#
# Output: outputs/tables/inference_tests.csv        one row per test
#         outputs/tables/inference_assumptions.csv  normality / variance checks
#         outputs/tables/inference_tukey_weather.csv
#         outputs/tables/inference_group_summary.csv
#         outputs/tables/inference_chisq_table.csv  observed + expected counts
#         outputs/tables/inference_limitations.csv
#         outputs/figures/inf_01 ... inf_03 PNGs
#
# Wording rule: these are observational data. A significant result means the
# factor is ASSOCIATED WITH rentals, not that it causes them.
# =============================================================================

if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages(require_packages(c("car", "effectsize", "broom")))

ALPHA <- 0.05
day <- load_clean("day")

# Helper: one tidy row per test, so the dashboard and report read the same table.
test_row <- function(test, question, h0, h1, method, statistic_name, statistic,
                     df, p_value, effect_name, effect_value, effect_label,
                     interpretation) {
  tibble::tibble(test, question, h0, h1, method, statistic_name,
                 statistic = round(statistic, 3), df, p_value,
                 p_display = fmt_p(p_value),
                 decision = ifelse(p_value < ALPHA, "Reject H0", "Fail to reject H0"),
                 effect_name, effect_value = round(effect_value, 3), effect_label,
                 interpretation)
}

# =============================================================================
# 1. One-way ANOVA: daily rentals across weather conditions
# =============================================================================
log_step("03_inference: one-way ANOVA cnt ~ weather")

aov_fit <- stats::aov(cnt ~ weather, data = day)
aov_tab <- summary(aov_fit)[[1]]

# --- Assumption checks ---
# Normality of residuals (Shapiro-Wilk; n = 731 is within its 5,000 limit)
shapiro_aov <- stats::shapiro.test(stats::residuals(aov_fit))
# Equal variances (Levene's test, median-centred = Brown-Forsythe version)
levene_aov  <- car::leveneTest(cnt ~ weather, data = day, center = median)
levene_p    <- levene_aov[["Pr(>F)"]][1]
variances_equal <- levene_p >= ALPHA

# --- Main test: classic ANOVA if variances look equal, otherwise Welch ---
welch_aov <- stats::oneway.test(cnt ~ weather, data = day, var.equal = FALSE)
use_welch <- !variances_equal

# --- Effect size: eta-squared (share of variance in cnt linked to weather) ---
eta2 <- effectsize::eta_squared(aov_fit, partial = FALSE)
eta2_value <- eta2$Eta2[1]
eta2_label <- as.character(effectsize::interpret_eta_squared(eta2_value))

# --- Post-hoc: Tukey HSD for every pair of weather groups ---
tukey <- stats::TukeyHSD(aov_fit, "weather")$weather |>
  as.data.frame() |>
  tibble::rownames_to_column("comparison") |>
  tibble::as_tibble() |>
  dplyr::rename(diff = diff, ci_low = lwr, ci_high = upr, p_adj = `p adj`) |>
  dplyr::mutate(dplyr::across(c(diff, ci_low, ci_high), \(x) round(x, 1)),
                p_display   = fmt_p(p_adj),
                significant = p_adj < ALPHA)
save_table(tukey, "inference_tukey_weather")

group_summary <- day |>
  dplyr::group_by(group_var = "weather", group = weather) |>
  dplyr::summarise(n = dplyr::n(), mean = mean(cnt), sd = stats::sd(cnt),
                   median = stats::median(cnt), .groups = "drop") |>
  dplyr::bind_rows(
    day |>
      dplyr::group_by(group_var = "workingday", group = workingday) |>
      dplyr::summarise(n = dplyr::n(), mean = mean(cnt), sd = stats::sd(cnt),
                       median = stats::median(cnt), .groups = "drop")
  ) |>
  dplyr::mutate(group = as.character(group),
                dplyr::across(c(mean, sd, median), \(x) round(x, 1)))
save_table(group_summary, "inference_group_summary")

wmeans <- setNames(group_summary$mean[group_summary$group_var == "weather"],
                   group_summary$group[group_summary$group_var == "weather"])
n_sig_pairs <- sum(tukey$significant)

anova_stat <- if (use_welch) unname(welch_aov$statistic) else aov_tab$`F value`[1]
anova_df   <- if (use_welch) {
  sprintf("%.0f, %.1f", welch_aov$parameter[1], welch_aov$parameter[2])
} else {
  sprintf("%d, %d", aov_tab$Df[1], aov_tab$Df[2])
}
anova_p    <- if (use_welch) welch_aov$p.value else aov_tab$`Pr(>F)`[1]

anova_row <- test_row(
  test = "anova_weather",
  question = "Q1: Do mean daily rentals differ across weather conditions?",
  h0 = "Mean daily rentals are equal for Clear, Mist/Cloudy and Rain/Snow days.",
  h1 = "At least one weather group has a different mean daily rental count.",
  method = if (use_welch) "Welch one-way ANOVA (Levene showed unequal variances)"
           else "One-way ANOVA (equal variances)",
  statistic_name = "F", statistic = anova_stat, df = anova_df, p_value = anova_p,
  effect_name = "eta-squared", effect_value = eta2_value, effect_label = eta2_label,
  interpretation = sprintf(
    "Mean daily rentals %s across weather conditions (%sF = %.1f, p %s; Welch robustness check F = %.1f, p %s). Clear days average %s rentals, Mist/Cloudy %s and Rain/Snow %s. Weather is associated with %.1f%% of the day-to-day variation in rentals (eta-squared = %.3f, a %s effect). Tukey HSD finds %d of %d pairs significantly different.",
    ifelse(anova_p < ALPHA, "differ significantly", "do not differ significantly"),
    ifelse(use_welch, "Welch ", ""), anova_stat,
    ifelse(anova_p < 0.001, "< 0.001", paste("=", sprintf("%.3f", anova_p))),
    welch_aov$statistic,
    ifelse(welch_aov$p.value < 0.001, "< 0.001", paste("=", sprintf("%.3f", welch_aov$p.value))),
    scales::comma(round(wmeans["Clear"])), scales::comma(round(wmeans["Mist/Cloudy"])),
    scales::comma(round(wmeans["Rain/Snow"])), 100 * eta2_value, eta2_value, eta2_label,
    n_sig_pairs, nrow(tukey))
)

# =============================================================================
# 2. Welch two-sample t-test: working days vs weekends/holidays
# =============================================================================
log_step("03_inference: Welch t-test cnt ~ workingday")

ttest <- stats::t.test(cnt ~ workingday, data = day, var.equal = FALSE)
# Cohen's d with the non-pooled SD, consistent with the Welch test.
# Group order is No - Yes, so a positive d means weekends/holidays are higher.
cd <- effectsize::cohens_d(cnt ~ workingday, data = day, pooled_sd = FALSE)
d_value <- cd$Cohens_d[1]
d_label <- as.character(effectsize::interpret_cohens_d(abs(d_value)))

shapiro_wd <- day |>
  dplyr::group_by(workingday) |>
  dplyr::summarise(p = stats::shapiro.test(cnt)$p.value, .groups = "drop")
levene_wd <- car::leveneTest(cnt ~ workingday, data = day, center = median)

m_yes <- group_summary$mean[group_summary$group == "Yes"]
m_no  <- group_summary$mean[group_summary$group == "No"]

ttest_row <- test_row(
  test = "ttest_workingday",
  question = "Do mean daily rentals differ between working days and weekends/holidays?",
  h0 = "Mean daily rentals are equal on working days and on weekends/holidays.",
  h1 = "Mean daily rentals differ between working days and weekends/holidays.",
  method = "Welch two-sample t-test (unequal variances)",
  statistic_name = "t", statistic = unname(ttest$statistic),
  df = sprintf("%.1f", ttest$parameter), p_value = ttest$p.value,
  effect_name = "Cohen's d", effect_value = d_value, effect_label = d_label,
  interpretation = sprintf(
    paste0("Working days average %s rentals and weekends/holidays %s, a difference of %s (95%% CI %s to %s). The test %s (t = %.2f, p %s; t and d are computed as weekend/holiday minus working day) and the effect is %s (|d| = %.2f).",
           ifelse(ttest$p.value < ALPHA,
                  " Day type is associated with daily volume.",
                  " Day type alone is not clearly associated with TOTAL daily volume; the hourly profile (EDA) shows it changes WHEN rentals happen rather than how many.")),
    scales::comma(round(m_yes)), scales::comma(round(m_no)),
    scales::comma(round(m_yes - m_no)),
    scales::comma(round(-ttest$conf.int[2])), scales::comma(round(-ttest$conf.int[1])),
    ifelse(ttest$p.value < ALPHA, "is significant at the 5% level",
           "is not significant at the 5% level"),
    ttest$statistic,
    ifelse(ttest$p.value < 0.001, "< 0.001", paste("=", sprintf("%.3f", ttest$p.value))),
    d_label, abs(d_value))
)

# =============================================================================
# 3. Chi-square test of independence: high-demand days x season
# =============================================================================
log_step("03_inference: chi-square high_demand x season")

# A "high-demand day" is a day above the 75th percentile of daily rentals.
# This is a DESCRIPTIVE cut-off for a test on the whole data set (no model is
# trained here). The classification model in 05 learns its own cut-off from
# the TRAINING hours only.
hd_cut <- stats::quantile(day$cnt, 0.75)
day <- dplyr::mutate(day, high_demand = factor(
  dplyr::if_else(cnt > hd_cut, "High", "Normal"), levels = c("Normal", "High")))

chi_tab  <- table(season = day$season, high_demand = day$high_demand)
chi      <- stats::chisq.test(chi_tab, correct = FALSE)
cv       <- effectsize::cramers_v(chi_tab, adjust = FALSE)
cv_value <- cv$Cramers_v[1]
cv_label <- as.character(effectsize::interpret_cramers_v(cv_value))
min_expected <- min(chi$expected)

chisq_table <- tibble::tibble(
  season        = rownames(chi_tab),
  observed_normal = as.integer(chi_tab[, "Normal"]),
  observed_high   = as.integer(chi_tab[, "High"]),
  expected_normal = round(chi$expected[, "Normal"], 1),
  expected_high   = round(chi$expected[, "High"], 1),
  pct_high        = round(100 * chi_tab[, "High"] / rowSums(chi_tab), 1),
  std_residual_high = round(chi$stdres[, "High"], 2)
)
save_table(chisq_table, "inference_chisq_table")

top_season <- chisq_table$season[which.max(chisq_table$pct_high)]
low_season <- chisq_table$season[which.min(chisq_table$pct_high)]

chisq_row <- test_row(
  test = "chisq_highdemand_season",
  question = "Is being a high-demand day associated with the season?",
  h0 = "High-demand days are independent of season (same share in every season).",
  h1 = "The share of high-demand days depends on season.",
  method = sprintf("Pearson chi-square test of independence (high demand = cnt > %s, the 75th percentile)",
                   scales::comma(hd_cut)),
  statistic_name = "Chi-square", statistic = unname(chi$statistic),
  df = as.character(chi$parameter), p_value = chi$p.value,
  effect_name = "Cramer's V", effect_value = cv_value, effect_label = cv_label,
  interpretation = sprintf(
    "The share of high-demand days %s by season (chi-square = %.1f, df = %d, p %s; Cramer's V = %.2f, %s). %s has the most high-demand days (%.1f%%) and %s the fewest (%.1f%%). All expected counts are at least %.1f, so the chi-square approximation is valid.",
    ifelse(chi$p.value < ALPHA, "differs significantly", "does not differ significantly"),
    chi$statistic, chi$parameter,
    ifelse(chi$p.value < 0.001, "< 0.001", paste("=", sprintf("%.3f", chi$p.value))),
    cv_value, cv_label,
    top_season, max(chisq_table$pct_high), low_season, min(chisq_table$pct_high),
    min_expected)
)

inference_tests <- dplyr::bind_rows(anova_row, ttest_row, chisq_row)
save_table(inference_tests, "inference_tests")

# =============================================================================
# 4. Assumption checks (one table for the dashboard / report)
# =============================================================================
assumptions <- tibble::tribble(
  ~test, ~check, ~method, ~statistic, ~p_value, ~result,
  "anova_weather", "Normality of residuals", "Shapiro-Wilk",
    unname(shapiro_aov$statistic), shapiro_aov$p.value,
    ifelse(shapiro_aov$p.value < ALPHA,
           "Residuals deviate from normal; with n = 731 the F-test is robust to this (central limit theorem)",
           "No evidence against normality"),
  "anova_weather", "Equal variances", "Levene (median-centred)",
    levene_aov$`F value`[1], levene_p,
    ifelse(variances_equal, "Variances similar: classic ANOVA used",
           "Variances differ: Welch ANOVA used as the main test"),
  "anova_weather", "Robustness: Welch ANOVA", "oneway.test(var.equal = FALSE)",
    unname(welch_aov$statistic), welch_aov$p.value,
    ifelse((welch_aov$p.value < ALPHA) == (aov_tab$`Pr(>F)`[1] < ALPHA),
           "Same conclusion as the classic ANOVA",
           "Different conclusion from the classic ANOVA: interpret with care"),
  "anova_weather", "Group sizes", "Count per group",
    min(table(day$weather)), NA_real_,
    sprintf("Smallest group (Rain/Snow) has %d days; groups are unbalanced", min(table(day$weather))),
  "ttest_workingday", "Normality within groups", "Shapiro-Wilk per group",
    NA_real_, min(shapiro_wd$p),
    ifelse(min(shapiro_wd$p) < ALPHA,
           "At least one group is non-normal; large samples make the t-test robust",
           "No evidence against normality"),
  "ttest_workingday", "Equal variances", "Levene (median-centred)",
    levene_wd$`F value`[1], levene_wd$`Pr(>F)`[1],
    "Welch t-test does not assume equal variances, so it is used regardless",
  "chisq_highdemand_season", "Expected counts >= 5", "Smallest expected count",
    min_expected, NA_real_,
    ifelse(min_expected >= 5, "Met", "Not met: consider Fisher's exact test")
) |>
  dplyr::mutate(statistic = round(statistic, 3), p_display = ifelse(is.na(p_value), "", fmt_p(p_value)))
save_table(assumptions, "inference_assumptions")

# =============================================================================
# 5. Limitation: days are not independent
# =============================================================================
# All three tests assume independent observations. Daily rentals are strongly
# autocorrelated (today looks like yesterday), so the effective sample size is
# smaller than 731 and p-values are optimistic.
lag1 <- stats::acf(day$cnt[order(day$date)], lag.max = 7, plot = FALSE)$acf[2]
limitations <- tibble::tibble(
  limitation = c("Autocorrelation", "Observational data", "Unbalanced weather groups"),
  value = c(round(lag1, 3), NA, min(table(day$weather))),
  note = c(
    sprintf("Lag-1 autocorrelation of daily rentals is %.2f. Days are not independent, so the tests' p-values are likely too small; treat them as indicative.", lag1),
    "No variable was randomly assigned. Significant results show association, not causation (e.g. weather also differs by season).",
    sprintf("Only %d Rain/Snow days, so that group's mean has a wide confidence interval.", min(table(day$weather)))
  )
)
save_table(limitations, "inference_limitations")

# =============================================================================
# 6. Figures
# =============================================================================
log_step("03_inference: figures")

p_box <- ggplot(day, aes(weather, cnt)) +
  geom_boxplot(fill = RW_COLS$blue, alpha = 0.18, colour = RW_COLS$blue,
               outlier.colour = RW_COLS$orange, width = 0.55) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3,
               fill = RW_COLS$orange, colour = "white") +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Daily rentals by weather condition",
       subtitle = sprintf("%s: F = %.1f, %s, eta-squared = %.3f   (diamond = group mean)",
                          ifelse(use_welch, "Welch ANOVA", "ANOVA"), anova_stat,
                          p_txt(anova_p), eta2_value),
       x = NULL, y = "Rentals per day") +
  theme_ridewise()
save_figure(p_box, "inf_01_box_weather")

p_wd <- ggplot(day, aes(workingday, cnt)) +
  geom_boxplot(fill = RW_COLS$blue, alpha = 0.18, colour = RW_COLS$blue,
               outlier.colour = RW_COLS$orange, width = 0.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3,
               fill = RW_COLS$orange, colour = "white") +
  scale_x_discrete(labels = c(No = "Weekend / holiday", Yes = "Working day")) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Daily rentals: working days vs weekends/holidays",
       subtitle = sprintf("Welch t = %.2f, %s, Cohen's d = %.2f", ttest$statistic,
                          p_txt(ttest$p.value), d_value),
       x = NULL, y = "Rentals per day") +
  theme_ridewise()
save_figure(p_wd, "inf_02_box_workingday", width = 6)

p_chi <- ggplot(chisq_table, aes(factor(season, levels = LEVELS$season), pct_high)) +
  geom_col(fill = RW_COLS$blue, width = 0.6) +
  geom_hline(yintercept = 100 * mean(day$high_demand == "High"),
             colour = RW_COLS$orange, linetype = "dashed") +
  geom_text(aes(label = paste0(sprintf("%.1f", pct_high), "%\n(", observed_high, " days)")),
            vjust = -0.3, size = 3.3, lineheight = 0.9, colour = RW_COLS$navy) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Share of high-demand days by season",
       subtitle = sprintf("High demand = above %s rentals/day; dashed line = overall share. Chi-square %s, Cramer's V = %.2f",
                          scales::comma(hd_cut), p_txt(chi$p.value), cv_value),
       x = NULL, y = "% of days that are high-demand") +
  theme_ridewise()
save_figure(p_chi, "inf_03_highdemand_by_season")

# =============================================================================
# 7. Console summary
# =============================================================================
log_step("03_inference: results")
print(as.data.frame(dplyr::select(inference_tests, test, method, statistic, df,
                                  p_display, effect_name, effect_value, effect_label)),
      row.names = FALSE)
cat("\n")
for (i in seq_len(nrow(inference_tests))) cat("-", inference_tests$interpretation[i], "\n")
cat("-", limitations$note[1], "\n")
