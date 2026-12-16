# =============================================================================
# RideWise | R/06_ancova.R   (Guide part F: ANCOVA / factorial ANOVA)
#
# Question: once we account for temperature (the covariate), do mean daily
# rentals still differ by weather condition (the group)?
#
#   Main     : ANCOVA  aov(cnt ~ temp_c + weather), type III sums of squares
#   Checks   : homogeneity of regression slopes (temp_c x weather),
#              Levene on residuals, residual normality, linearity of temp_c
#   Effects  : adjusted (estimated marginal) means with emmeans, partial eta2
#   Extra    : factorial ANOVA cnt ~ weather * workingday + interaction plot
#
# IMPORTANT: this is OBSERVATIONAL data. Weather was not randomly assigned to
# days, so the "experimental" design language (groups, covariate, adjusted
# means) describes the analysis, not a controlled experiment. Differences are
# associations, not causal effects.
# =============================================================================

if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages(require_packages(c("car", "emmeans", "effectsize", "broom")))

ALPHA <- 0.05
day <- load_clean("day")
WEATHER_COLS <- c("Clear" = RW_COLS$blue, "Mist/Cloudy" = RW_COLS$navy,
                  "Rain/Snow" = RW_COLS$orange)

# Type III tests need sum-to-zero contrasts for the factors; we set them per
# model (not globally) so other scripts are unaffected.
sum_contr <- function(...) {
  stats::setNames(rep(list(stats::contr.sum), length(c(...))), c(...))
}

# =============================================================================
# 1. Design summary
# =============================================================================
design <- day |>
  dplyr::group_by(weather) |>
  dplyr::summarise(days = dplyr::n(), mean_temp_c = mean(temp_c),
                   raw_mean_cnt = mean(cnt), .groups = "drop") |>
  dplyr::mutate(dplyr::across(c(mean_temp_c, raw_mean_cnt), \(x) round(x, 1)))
save_table(design, "ancova_design")

# =============================================================================
# 2. Assumption: homogeneity of regression slopes
# =============================================================================
log_step("06_ancova: checking assumptions")
# If the temperature slope differs by weather group, a single adjusted mean
# per group is misleading. Test the temp_c x weather interaction.
slopes_fit <- stats::aov(cnt ~ temp_c * weather, data = day,
                         contrasts = sum_contr("weather"))
slopes_tab <- car::Anova(slopes_fit, type = 3)
slopes_p   <- slopes_tab["temp_c:weather", "Pr(>F)"]

# Group slopes (for the chart and the table)
group_slopes <- day |>
  dplyr::group_by(weather) |>
  dplyr::group_modify(\(d, k) broom::tidy(stats::lm(cnt ~ temp_c, data = d))) |>
  dplyr::filter(term == "temp_c") |>
  dplyr::ungroup() |>
  dplyr::transmute(weather, slope_per_degree = round(estimate, 1),
                   ci_low = round(estimate - 1.96 * std.error, 1),
                   ci_high = round(estimate + 1.96 * std.error, 1))
save_table(group_slopes, "ancova_group_slopes")

# =============================================================================
# 3. Main ANCOVA (type III)
# =============================================================================
log_step("06_ancova: fitting ANCOVA cnt ~ temp_c + weather")
ancova_fit <- stats::aov(cnt ~ temp_c + weather, data = day,
                         contrasts = sum_contr("weather"))
ancova_tab <- car::Anova(ancova_fit, type = 3)
# Partial eta-squared = SS_effect / (SS_effect + SS_residual), from the type III table.
partial_eta2 <- function(tab) {
  ss_res <- tab["Residuals", "Sum Sq"]
  out <- tab[, "Sum Sq"] / (tab[, "Sum Sq"] + ss_res)
  out[rownames(tab) %in% c("(Intercept)", "Residuals")] <- NA
  out
}

ancova_table <- tibble::tibble(
  term   = rownames(ancova_tab),
  sum_sq = ancova_tab$`Sum Sq`,
  df     = ancova_tab$Df,
  f      = ancova_tab$`F value`,
  p_value = ancova_tab$`Pr(>F)`
) |>
  dplyr::mutate(partial_eta2 = partial_eta2(ancova_tab)) |>
  dplyr::mutate(p_display = ifelse(is.na(p_value), "", fmt_p(p_value)),
                effect_label = ifelse(is.na(partial_eta2), "",
                                      as.character(effectsize::interpret_eta_squared(partial_eta2))),
                dplyr::across(c(sum_sq, f, partial_eta2), \(x) round(x, 3)))
save_table(ancova_table, "ancova_table")

# Remaining assumption checks on the ANCOVA residuals
res <- stats::residuals(ancova_fit)
shapiro <- stats::shapiro.test(res)
levene  <- car::leveneTest(res ~ day$weather, center = median)
# Linearity of the covariate: is a curved temperature term needed?
lin_fit  <- stats::lm(cnt ~ temp_c + weather, data = day)
quad_fit <- stats::lm(cnt ~ temp_c + I(temp_c^2) + weather, data = day)
lin_p    <- stats::anova(lin_fit, quad_fit)$`Pr(>F)`[2]

assumptions <- tibble::tribble(
  ~check, ~method, ~statistic, ~p_value, ~result,
  "Homogeneity of regression slopes", "temp_c x weather interaction (type III F)",
    slopes_tab["temp_c:weather", "F value"], slopes_p,
    ifelse(slopes_p >= ALPHA, "Slopes are similar across weather groups: ANCOVA is appropriate",
           "Slopes differ across groups: interpret adjusted means with caution"),
  "Equal residual variance across groups", "Levene (median-centred) on residuals",
    levene$`F value`[1], levene$`Pr(>F)`[1],
    ifelse(levene$`Pr(>F)`[1] >= ALPHA, "No evidence of unequal variances",
           "Residual variances differ between groups"),
  "Normality of residuals", "Shapiro-Wilk",
    unname(shapiro$statistic), shapiro$p.value,
    ifelse(shapiro$p.value >= ALPHA, "No evidence against normality",
           "Residuals deviate from normal; with n = 731 the F-tests are robust to this"),
  "Linear covariate relationship", "Adding temp_c^2 (F test)",
    stats::anova(lin_fit, quad_fit)$F[2], lin_p,
    ifelse(lin_p >= ALPHA, "Linear temperature term is adequate",
           "The temperature relationship is curved; a sensitivity check with temp_c^2 is reported"),
  "Covariate independent of group", "ANOVA temp_c ~ weather",
    summary(stats::aov(temp_c ~ weather, data = day))[[1]]$`F value`[1],
    summary(stats::aov(temp_c ~ weather, data = day))[[1]]$`Pr(>F)`[1],
    "If significant, groups differ in temperature, which is exactly why adjustment matters"
) |>
  dplyr::mutate(statistic = round(statistic, 3), p_display = fmt_p(p_value))
save_table(assumptions, "ancova_assumptions")

# =============================================================================
# 4. Adjusted means (emmeans) vs raw means
# =============================================================================
emm      <- emmeans::emmeans(ancova_fit, ~ weather)          # at mean temp_c
emm_quad <- emmeans::emmeans(quad_fit, ~ weather)            # sensitivity
adj <- as.data.frame(emm) |>
  dplyr::transmute(weather, adjusted_mean = emmean, adj_ci_low = lower.CL, adj_ci_high = upper.CL) |>
  dplyr::left_join(as.data.frame(emm_quad) |> dplyr::transmute(weather, adjusted_mean_quadratic = emmean),
                   by = "weather") |>
  dplyr::left_join(dplyr::select(design, weather, days, raw_mean_cnt, mean_temp_c), by = "weather") |>
  dplyr::mutate(adjustment = adjusted_mean - raw_mean_cnt,
                at_temp_c = mean(day$temp_c),
                dplyr::across(c(adjusted_mean, adj_ci_low, adj_ci_high,
                                adjusted_mean_quadratic, adjustment, at_temp_c), \(x) round(x, 1)))
save_table(adj, "ancova_adjusted_means")

pairs_adj <- as.data.frame(pairs(emm, adjust = "tukey")) |>
  tibble::as_tibble() |>
  dplyr::transmute(comparison = contrast, difference = round(estimate, 1),
                   se = round(SE, 1), t = round(t.ratio, 2), p_adj = p.value,
                   p_display = fmt_p(p.value), significant = p.value < ALPHA)
save_table(pairs_adj, "ancova_pairwise")

# =============================================================================
# 5. Supplement: factorial ANOVA weather x workingday
# =============================================================================
log_step("06_ancova: factorial ANOVA cnt ~ weather * workingday")
fact_fit <- stats::aov(cnt ~ weather * workingday, data = day,
                       contrasts = sum_contr("weather", "workingday"))
fact_tab <- car::Anova(fact_fit, type = 3)

factorial_table <- tibble::tibble(
  term = rownames(fact_tab), sum_sq = fact_tab$`Sum Sq`, df = fact_tab$Df,
  f = fact_tab$`F value`, p_value = fact_tab$`Pr(>F)`
) |>
  dplyr::mutate(partial_eta2 = partial_eta2(fact_tab)) |>
  dplyr::mutate(p_display = ifelse(is.na(p_value), "", fmt_p(p_value)),
                dplyr::across(c(sum_sq, f, partial_eta2), \(x) round(x, 3)))
save_table(factorial_table, "ancova_factorial_table")

cell_means <- day |>
  dplyr::group_by(weather, workingday) |>
  dplyr::summarise(days = dplyr::n(), mean_cnt = mean(cnt),
                   se = stats::sd(cnt) / sqrt(dplyr::n()), .groups = "drop") |>
  dplyr::mutate(dplyr::across(c(mean_cnt, se), \(x) round(x, 1)))
save_table(cell_means, "ancova_factorial_cell_means")

# =============================================================================
# 6. Figures
# =============================================================================
log_step("06_ancova: figures")
# Parallel lines implied by the ANCOVA (same slope, different intercepts)
line_grid <- tidyr::expand_grid(
  temp_c  = seq(min(day$temp_c), max(day$temp_c), length.out = 50),
  weather = factor(LEVELS$weather, levels = LEVELS$weather))
line_grid$fit <- stats::predict(ancova_fit, newdata = line_grid)

p_scatter <- ggplot(day, aes(temp_c, cnt, colour = weather)) +
  geom_point(alpha = 0.35, size = 1.4) +
  geom_line(data = line_grid, aes(y = fit), linewidth = 1.1) +
  scale_colour_manual(values = WEATHER_COLS) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "ANCOVA: daily rentals vs temperature, by weather",
       subtitle = sprintf("Parallel lines = common temperature slope (%.0f rentals per °C). Slopes-homogeneity test %s",
                          stats::coef(ancova_fit)[["temp_c"]], p_txt(slopes_p)),
       x = "Air temperature (°C)", y = "Rentals per day", colour = NULL) +
  theme_ridewise()
save_figure(p_scatter, "anc_01_scatter_group_lines")

means_long <- dplyr::bind_rows(
  dplyr::transmute(adj, weather, type = "Adjusted (at mean temperature)", mean = adjusted_mean,
                   lo = adj_ci_low, hi = adj_ci_high),
  day |> dplyr::group_by(weather) |>
    dplyr::summarise(mean = mean(cnt), se = stats::sd(cnt) / sqrt(dplyr::n()), .groups = "drop") |>
    dplyr::transmute(weather, type = "Raw", mean,
                     lo = mean - 1.96 * se, hi = mean + 1.96 * se)
) |> dplyr::mutate(type = factor(type, levels = c("Raw", "Adjusted (at mean temperature)")))

p_adj <- ggplot(means_long, aes(weather, mean, fill = type)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.7),
                width = 0.15, colour = RW_COLS$navy) +
  scale_fill_manual(values = c("Raw" = "#9AA9C2", "Adjusted (at mean temperature)" = RW_COLS$blue)) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Raw vs temperature-adjusted mean daily rentals",
       subtitle = sprintf("Adjusted means are evaluated at the overall mean temperature (%.1f °C); error bars = 95%% CI",
                          mean(day$temp_c)),
       x = NULL, y = "Mean rentals per day", fill = NULL) +
  theme_ridewise()
save_figure(p_adj, "anc_02_adjusted_vs_raw")

p_int <- ggplot(cell_means, aes(weather, mean_cnt, colour = workingday, group = workingday)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2.5) +
  geom_errorbar(aes(ymin = mean_cnt - 1.96 * se, ymax = mean_cnt + 1.96 * se), width = 0.08) +
  geom_text(aes(label = paste0("n=", days)), vjust = -1.2, size = 3, show.legend = FALSE) +
  scale_colour_manual(values = c("Yes" = RW_COLS$blue, "No" = RW_COLS$orange),
                      labels = c("Yes" = "Working day", "No" = "Weekend / holiday")) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Interaction plot: weather x day type",
       subtitle = sprintf("Interaction %s (type III). Roughly parallel lines = weather has a similar association on both day types",
                          p_txt(fact_tab["weather:workingday", "Pr(>F)"])),
       x = NULL, y = "Mean rentals per day", colour = NULL) +
  theme_ridewise()
save_figure(p_int, "anc_03_interaction_weather_workingday")

# =============================================================================
# 7. Save model and findings
# =============================================================================
saveRDS(list(ancova = ancova_fit, slopes = slopes_fit, factorial = fact_fit),
        file.path(PATHS$models, "ancova_models.rds"))

w_row  <- ancova_table[ancova_table$term == "weather", ]
t_row  <- ancova_table[ancova_table$term == "temp_c", ]
f_int  <- factorial_table[factorial_table$term == "weather:workingday", ]
adj_cl <- adj$adjusted_mean[adj$weather == "Clear"]
adj_rs <- adj$adjusted_mean[adj$weather == "Rain/Snow"]
raw_cl <- adj$raw_mean_cnt[adj$weather == "Clear"]
raw_rs <- adj$raw_mean_cnt[adj$weather == "Rain/Snow"]
smallest_cell <- cell_means[which.min(cell_means$days), ]

findings <- tibble::tibble(
  topic = c("ancova", "adjusted_means", "assumptions", "factorial", "design"),
  finding = c(
    sprintf("After adjusting for temperature, weather is still significantly associated with daily rentals (F = %.1f, %s, partial eta-squared = %.3f, %s). Temperature itself is the stronger covariate (F = %.1f, partial eta-squared = %.3f).",
            w_row$f, p_txt(w_row$p_value), w_row$partial_eta2, w_row$effect_label,
            t_row$f, t_row$partial_eta2),
    sprintf("At the same (mean) temperature of %.1f °C, Clear days average %s rentals and Rain/Snow days %s: a gap of %s, compared with a raw gap of %s. %d of %d adjusted pairwise differences are significant (Tukey).",
            mean(day$temp_c), scales::comma(round(adj_cl)), scales::comma(round(adj_rs)),
            scales::comma(round(adj_cl - adj_rs)), scales::comma(round(raw_cl - raw_rs)),
            sum(pairs_adj$significant), nrow(pairs_adj)),
    sprintf("Slopes are %s (temp_c x weather %s). Residual variances %s (Levene %s); residuals %s normal (Shapiro %s). The temperature effect is curved (%s), so adjusted means are also given with a temp_c² term as a sensitivity check (Clear %s, Rain/Snow %s).",
            ifelse(slopes_p >= ALPHA, "homogeneous", "not homogeneous"), p_txt(slopes_p),
            ifelse(levene$`Pr(>F)`[1] >= ALPHA, "are similar", "differ"), p_txt(levene$`Pr(>F)`[1]),
            ifelse(shapiro$p.value >= ALPHA, "look", "are not"), p_txt(shapiro$p.value),
            p_txt(lin_p),
            scales::comma(round(adj$adjusted_mean_quadratic[adj$weather == "Clear"])),
            scales::comma(round(adj$adjusted_mean_quadratic[adj$weather == "Rain/Snow"]))),
    sprintf("Factorial ANOVA: weather x day type interaction F = %.2f, %s (partial eta-squared = %.3f). %s The smallest cell (%s, workingday = %s) has only %d days.",
            f_int$f, p_txt(f_int$p_value), f_int$partial_eta2,
            ifelse(f_int$p_value < ALPHA,
                   "The weather association differs between working days and weekends.",
                   "There is no evidence that the weather association differs between working days and weekends."),
            smallest_cell$weather, smallest_cell$workingday, smallest_cell$days),
    "This is an observational study, not a randomized experiment: weather was not assigned to days. ANCOVA adjusts for temperature statistically, but other differences between rainy and clear days (season, events) may remain. Results are associations, not causal effects."
  )
)
save_table(findings, "ancova_findings")

log_step("06_ancova: results")
print(as.data.frame(ancova_table), row.names = FALSE)
cat("\n")
print(as.data.frame(dplyr::select(adj, weather, days, raw_mean_cnt, adjusted_mean, adjusted_mean_quadratic)),
      row.names = FALSE)
cat("\n")
for (f in findings$finding) cat("-", f, "\n")
