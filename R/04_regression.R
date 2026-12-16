# =============================================================================
# RideWise | R/04_regression.R   (Guide part D: regression and diagnostics)
#
# Q2 Drivers: which factors explain daily rental volume, and by how much?
#
# Steps
#   1. 80/20 random train/test split of the 731 days (seed 2026), done FIRST.
#   2. Missing humidity/windspeed filled with TRAINING medians (also on test).
#   3. Models fitted on TRAIN only:
#        simple    : cnt ~ temp_c
#        multiple  : cnt ~ temp_c + humidity + windspeed_kmh + weather + season
#                          + workingday + year
#        quadratic : multiple + I(temp_c^2)   (is the temperature effect curved?)
#      atemp_c is excluded; a check model shows its VIF with temp_c is > 10.
#   4. Fit (R2, adjusted R2) on train; accuracy (RMSE, MAE) on the unseen test set.
#   5. Diagnostics: 4 residual plots, Shapiro-Wilk, non-constant variance,
#      Durbin-Watson, Cook's distance, VIF.
#   6. The selected model is saved for the dashboard's what-if predict().
#
# Output: outputs/tables/regression_*.csv, outputs/figures/reg_*.png,
#         outputs/models/regression_models.rds
# =============================================================================

if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages(require_packages(c("car", "broom")))

ALPHA <- 0.05
day <- load_clean("day")

# =============================================================================
# 1. Train/test split BEFORE any learned preprocessing
# =============================================================================
log_step("04_regression: 80/20 train/test split (seed 2026)")
set.seed(SEED)
train_idx <- sample(seq_len(nrow(day)), size = round(0.8 * nrow(day)))
day$set   <- ifelse(seq_len(nrow(day)) %in% train_idx, "train", "test")
save_table(dplyr::select(day, date, set), "regression_split")

# Medians are learned from the TRAINING rows only, then applied to both sets.
train_medians <- learn_medians(day[day$set == "train", ], c("humidity", "windspeed_kmh"))
n_imputed <- vapply(names(train_medians), function(v) sum(is.na(day[[v]])), integer(1))
day   <- impute_medians(day, train_medians)
train <- dplyr::filter(day, set == "train")
test  <- dplyr::filter(day, set == "test")
cat("train:", nrow(train), "days | test:", nrow(test), "days\n")

save_table(tibble::tibble(variable = names(train_medians),
                          training_median = unname(train_medians),
                          values_imputed_all_days = unname(n_imputed)),
           "regression_imputation")

# =============================================================================
# 2. Models (fitted on the training set only)
# =============================================================================
log_step("04_regression: fitting models")
f_simple    <- cnt ~ temp_c
f_multiple  <- cnt ~ temp_c + humidity + windspeed_kmh + weather + season + workingday + year
f_quadratic <- update(f_multiple, . ~ . + I(temp_c^2))
f_atemp     <- update(f_multiple, . ~ . + atemp_c)   # only to justify excluding atemp_c

models <- list(
  simple    = stats::lm(f_simple,    data = train),
  multiple  = stats::lm(f_multiple,  data = train),
  quadratic = stats::lm(f_quadratic, data = train)
)
m_atemp <- stats::lm(f_atemp, data = train)

# =============================================================================
# 3. Fit and test-set accuracy
# =============================================================================
rmse <- function(a, p) sqrt(mean((a - p)^2))
mae  <- function(a, p) mean(abs(a - p))

metrics <- purrr::imap_dfr(models, function(m, name) {
  pred_test <- stats::predict(m, newdata = test)
  s <- summary(m)
  tibble::tibble(
    model        = name,
    n_train      = nrow(train),
    n_test       = nrow(test),
    predictors   = length(attr(stats::terms(m), "term.labels")),
    r2           = s$r.squared,
    adj_r2       = s$adj.r.squared,
    f_statistic  = unname(s$fstatistic[1]),
    f_p_value    = stats::pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3], lower.tail = FALSE),
    sigma        = s$sigma,
    aic          = stats::AIC(m),
    train_rmse   = rmse(train$cnt, stats::fitted(m)),
    test_rmse    = rmse(test$cnt, pred_test),
    test_mae     = mae(test$cnt, pred_test),
    test_r2      = 1 - sum((test$cnt - pred_test)^2) / sum((test$cnt - mean(test$cnt))^2)
  )
})

# Is the temperature effect curved? Partial F-test multiple vs quadratic.
quad_test <- stats::anova(models$multiple, models$quadratic)
quad_p    <- quad_test$`Pr(>F)`[2]
quad_better_test <- metrics$test_rmse[metrics$model == "quadratic"] <
                    metrics$test_rmse[metrics$model == "multiple"]
# Rule: keep the temp_c^2 term only if it is significant on TRAIN *and*
# it lowers the error on the unseen TEST set.
final_model <- if (quad_p < ALPHA && quad_better_test) "quadratic" else "multiple"

metrics <- dplyr::mutate(metrics, selected = model == final_model,
                         dplyr::across(c(r2, adj_r2, test_r2), \(x) round(x, 4)),
                         dplyr::across(c(f_statistic, sigma, aic, train_rmse, test_rmse, test_mae),
                                       \(x) round(x, 1)))
save_table(metrics, "regression_metrics")

selection <- tibble::tibble(
  comparison = "multiple vs quadratic (adds temp_c^2)",
  partial_f  = round(quad_test$F[2], 2),
  df         = paste(quad_test$Df[2], quad_test$Res.Df[2], sep = ", "),
  p_value    = quad_p,
  p_display  = fmt_p(quad_p),
  test_rmse_multiple  = metrics$test_rmse[metrics$model == "multiple"],
  test_rmse_quadratic = metrics$test_rmse[metrics$model == "quadratic"],
  selected   = final_model,
  rule       = "Keep temp_c^2 only if partial F p < 0.05 on train AND test RMSE is lower"
)
save_table(selection, "regression_model_selection")

# =============================================================================
# 4. Coefficients (with 95% CI) and VIF
# =============================================================================
coefs <- purrr::imap_dfr(models, function(m, name) {
  broom::tidy(m, conf.int = TRUE) |> dplyr::mutate(model = name, .before = 1)
}) |>
  dplyr::mutate(p_display = fmt_p(p.value),
                significant = p.value < ALPHA,
                dplyr::across(c(estimate, std.error, conf.low, conf.high), \(x) round(x, 2)),
                statistic = round(statistic, 2))
save_table(coefs, "regression_coefficients")

# car::vif returns a generalised VIF (GVIF) when a term is a factor with more
# than one dummy. GVIF^(1/(2*Df)) squared is comparable to an ordinary VIF.
tidy_vif <- function(m, name) {
  v <- car::vif(m)
  if (is.null(dim(v))) {
    tibble::tibble(model = name, term = names(v), gvif = unname(v), df = 1L,
                   vif_comparable = unname(v))
  } else {
    tibble::tibble(model = name, term = rownames(v), gvif = v[, "GVIF"],
                   df = as.integer(v[, "Df"]),
                   vif_comparable = v[, "GVIF^(1/(2*Df))"]^2)
  }
}
vif_tab <- dplyr::bind_rows(
  tidy_vif(models$multiple,  "multiple"),
  tidy_vif(models$quadratic, "quadratic"),
  tidy_vif(m_atemp,          "check_with_atemp")
) |>
  dplyr::mutate(dplyr::across(c(gvif, vif_comparable), \(x) round(x, 2)),
                flag = dplyr::case_when(vif_comparable > 10 ~ "High (> 10)",
                                        vif_comparable > 5  ~ "Moderate (5-10)",
                                        TRUE ~ "OK (< 5)"),
                note = dplyr::case_when(
                  model == "quadratic" & term %in% c("temp_c", "I(temp_c^2)") ~
                    "Structural: temp_c and its square are related by construction; not a data problem",
                  model == "check_with_atemp" & term %in% c("temp_c", "atemp_c") ~
                    "temp_c and atemp_c measure almost the same thing -> atemp_c excluded",
                  TRUE ~ ""))
save_table(vif_tab, "regression_vif")
atemp_vif <- vif_tab$vif_comparable[vif_tab$model == "check_with_atemp" & vif_tab$term == "atemp_c"]
temp_vif_with_atemp <- vif_tab$vif_comparable[vif_tab$model == "check_with_atemp" & vif_tab$term == "temp_c"]

# =============================================================================
# 5. Diagnostics
# =============================================================================
log_step("04_regression: diagnostics")

diag_tests <- purrr::imap_dfr(models, function(m, name) {
  set.seed(SEED)                     # Durbin-Watson p-value is bootstrapped
  sw  <- stats::shapiro.test(stats::residuals(m))
  ncv <- car::ncvTest(m)
  dw  <- car::durbinWatsonTest(m)
  cooks <- stats::cooks.distance(m)
  tibble::tibble(
    model = name,
    check = c("Normality of residuals", "Constant variance", "Independence of residuals",
              "Influential points"),
    method = c("Shapiro-Wilk", "Non-constant variance score test (car::ncvTest)",
               "Durbin-Watson (training days kept in date order)",
               "Cook's distance > 4/n"),
    statistic = c(unname(sw$statistic), ncv$ChiSquare, dw$dw, sum(cooks > 4 / length(cooks))),
    p_value   = c(sw$p.value, ncv$p, dw$p, NA_real_)
  )
}) |>
  dplyr::mutate(statistic = round(statistic, 3),
                p_display = ifelse(is.na(p_value), "", fmt_p(p_value)),
                result = dplyr::case_when(
                  check == "Influential points" ~ paste(statistic, "days above the 4/n guide; none removed"),
                  p_value < ALPHA ~ "Assumption violated at 5% level",
                  TRUE ~ "No evidence of violation"))
save_table(diag_tests, "regression_diagnostics_tests")

# Residual data for each model so the dashboard can redraw the 4 plots.
diag_data <- purrr::imap_dfr(models, function(m, name) {
  broom::augment(m) |>
    dplyr::transmute(model = name, cnt, .fitted, .resid, .std.resid, .hat, .cooksd,
                     sqrt_abs_std_resid = sqrt(abs(.std.resid)),
                     theoretical_q = stats::qqnorm(.std.resid, plot.it = FALSE)$x)
})
save_table(diag_data, "regression_diagnostics_data")

# The days the models miss most (with dates, so they can be explained), and
# how many training days get an impossible negative prediction.
largest_resid <- purrr::imap_dfr(models, function(m, name) {
  tibble::tibble(model = name, date = train$date, weather = train$weather,
                 actual = train$cnt, fitted = round(stats::fitted(m)),
                 residual = round(stats::residuals(m)),
                 cooks_d = round(stats::cooks.distance(m), 4)) |>
    dplyr::slice_max(abs(residual), n = 5)
})
save_table(largest_resid, "regression_largest_residuals")
n_negative_fit <- vapply(models, \(m) sum(stats::fitted(m) < 0), integer(1))

# Classic base-R 4-panel diagnostic plot for each model.
for (name in names(models)) {
  grDevices::png(file.path(PATHS$figures, paste0("reg_diag_", name, ".png")),
                 width = 1400, height = 1100, res = 150)
  graphics::par(mfrow = c(2, 2), mar = c(4, 4, 3, 1), col.main = RW_COLS$navy)
  plot(models[[name]], which = c(1, 2, 3, 5), col = grDevices::adjustcolor(RW_COLS$blue, 0.5),
       pch = 16, cex = 0.7, sub.caption = "")
  graphics::mtext(paste("Diagnostics:", name, "model"), outer = TRUE, line = -1.2,
                  font = 2, col = RW_COLS$navy)
  grDevices::dev.off()
}

# =============================================================================
# 6. Test-set predictions and figures
# =============================================================================
test_pred <- dplyr::bind_cols(
  dplyr::select(test, date, cnt),
  purrr::map_dfc(models, \(m) round(stats::predict(m, newdata = test), 1))
) |> dplyr::rename(actual = cnt)
save_table(test_pred, "regression_test_predictions")

# 6.1 Simple regression line on the training data
b <- stats::coef(models$simple)
p_simple <- ggplot(train, aes(temp_c, cnt)) +
  geom_point(colour = RW_COLS$blue, alpha = 0.45, size = 1.6) +
  geom_smooth(method = "lm", formula = y ~ x, colour = RW_COLS$orange,
              fill = RW_COLS$orange, alpha = 0.15) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = "Simple linear regression: daily rentals ~ temperature (training days)",
       subtitle = sprintf("cnt = %s + %.1f x temp_c   |   R² = %.3f (train), test RMSE = %s",
                          scales::comma(round(b[1])), b[2],
                          metrics$r2[metrics$model == "simple"],
                          scales::comma(metrics$test_rmse[metrics$model == "simple"])),
       x = "Air temperature (°C)", y = "Rentals per day") +
  theme_ridewise()
save_figure(p_simple, "reg_01_simple_fit")

# 6.2 Predicted vs actual on the TEST set, selected model
fm <- metrics[metrics$model == final_model, ]
p_pva <- ggplot(test_pred, aes(.data[[final_model]], actual)) +
  geom_abline(slope = 1, intercept = 0, colour = RW_COLS$orange, linetype = "dashed") +
  geom_point(colour = RW_COLS$blue, alpha = 0.6, size = 1.8) +
  scale_x_continuous(labels = scales::comma) +
  scale_y_continuous(labels = scales::comma) +
  labs(title = sprintf("Predicted vs actual daily rentals, %d unseen test days (%s model)",
                       nrow(test), final_model),
       subtitle = sprintf("Test RMSE = %s, MAE = %s, test R² = %.3f; dashed line = perfect prediction",
                          scales::comma(fm$test_rmse), scales::comma(fm$test_mae), fm$test_r2),
       x = "Predicted rentals", y = "Actual rentals") +
  theme_ridewise()
save_figure(p_pva, "reg_02_pred_vs_actual", width = 7, height = 5)

# 6.3 Coefficient plot for the selected model
coef_plot_data <- dplyr::filter(coefs, model == final_model, term != "(Intercept)") |>
  dplyr::mutate(term = forcats::fct_reorder(term, estimate))
p_coef <- ggplot(coef_plot_data, aes(estimate, term, colour = significant)) +
  geom_vline(xintercept = 0, colour = RW_COLS$muted) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.25, orientation = "y") +
  geom_point(size = 2.4) +
  scale_colour_manual(values = c(`TRUE` = RW_COLS$blue, `FALSE` = RW_COLS$orange),
                      labels = c(`TRUE` = "p < 0.05", `FALSE` = "not significant")) +
  scale_x_continuous(labels = scales::comma) +
  labs(title = sprintf("Coefficients of the %s model with 95%% CI", final_model),
       subtitle = "Change in daily rentals per 1-unit change (°C, % humidity, km/h) or vs the reference group, holding the others constant",
       x = "Rentals per day", y = NULL, colour = NULL) +
  theme_ridewise()
save_figure(p_coef, "reg_03_coefficients", height = 5)

# =============================================================================
# 7. Equations (plain text and LaTeX) built from the fitted coefficients
# =============================================================================
make_equation <- function(m, latex = FALSE) {
  cf <- stats::coef(m)
  nm <- names(cf)[-1]
  if (latex) {
    # MathJax (used by the HTML report and the dashboard) prints text inside
    # \text{} literally, so underscores need no escaping there.
    nm <- ifelse(nm == "I(temp_c^2)", "\\text{temp_c}^2", paste0("\\text{", nm, "}"))
  }
  sign <- ifelse(cf[-1] < 0, " - ", " + ")
  mult <- if (latex) " \\times " else " x "
  lhs  <- if (latex) "\\widehat{\\text{cnt}} = " else "cnt = "
  paste0(lhs, sprintf("%.1f", cf[1]),
         paste0(sign, sprintf("%.2f", abs(cf[-1])), mult, nm, collapse = ""))
}
equations <- tibble::tibble(
  model = names(models),
  equation_text  = vapply(models, make_equation, character(1)),
  equation_latex = vapply(models, make_equation, character(1), latex = TRUE)
)
save_table(equations, "regression_equations")

# =============================================================================
# 8. Plain-language findings (all numbers from the fitted models)
# =============================================================================
fcf <- stats::coef(models[[final_model]])
med_temp <- stats::median(train$temp_c)
temp_slope_at_median <- if (final_model == "quadratic") {
  fcf["temp_c"] + 2 * fcf["I(temp_c^2)"] * med_temp
} else fcf["temp_c"]
temp_peak <- if (final_model == "quadratic") -fcf["temp_c"] / (2 * fcf["I(temp_c^2)"]) else NA

sm <- metrics[metrics$model == "simple", ]
fd <- dplyr::filter(diag_tests, model == final_model)  # rows: normality, variance, independence, influence
fmt_signed <- function(x) paste0(ifelse(x >= 0, "+", "-"), scales::comma(abs(round(x))))
mm <- metrics[metrics$model == "multiple", ]
findings <- tibble::tibble(
  topic = c("fit", "temperature", "weather", "year", "atemp", "selection", "diagnostics", "causation"),
  finding = c(
    sprintf("The simple model (temperature only) explains %.1f%% of the variation in daily rentals on the training days (test RMSE %s). The %s model explains %.1f%% (adjusted R² = %.3f) and cuts the test RMSE to %s rentals/day (MAE %s).",
            100 * sm$r2, scales::comma(sm$test_rmse), final_model, 100 * fm$r2, fm$adj_r2,
            scales::comma(fm$test_rmse), scales::comma(fm$test_mae)),
    if (final_model == "quadratic") {
      sprintf("Temperature has a curved association with rentals: at the median training temperature (%.1f °C) one extra degree is associated with %s rentals/day, and the fitted curve peaks at about %.1f °C, holding the other factors constant.",
              med_temp, fmt_signed(temp_slope_at_median), temp_peak)
    } else {
      sprintf("Each extra 1 °C is associated with %s rentals/day, holding the other factors constant.",
              fmt_signed(temp_slope_at_median))
    },
    sprintf("Compared with Clear days, Mist/Cloudy days are associated with %s rentals/day and Rain/Snow days with %s, holding temperature, season and the other factors constant.",
            fmt_signed(fcf["weatherMist/Cloudy"]), fmt_signed(fcf["weatherRain/Snow"])),
    sprintf("2012 is associated with %s rentals/day compared with 2011 under the same conditions, consistent with growth of the system.",
            fmt_signed(fcf["year2012"])),
    sprintf("atemp_c (feels-like temperature) is excluded: added to the model its VIF is %.1f and temp_c's becomes %.1f (> 10), because both measure almost the same thing.",
            atemp_vif, temp_vif_with_atemp),
    sprintf("Adding temp_c²: partial F %s, test RMSE %s vs %s without it, so the %s model is selected.",
            p_txt(quad_p), scales::comma(selection$test_rmse_quadratic),
            scales::comma(selection$test_rmse_multiple), final_model),
    sprintf("Diagnostics for the %s model: residual normality %s (Shapiro-Wilk %s), constant variance %s (%s), and residuals %s autocorrelated in time (Durbin-Watson = %.2f, %s). %d days exceed the Cook's distance guide and were kept (largest misses are listed with dates in regression_largest_residuals.csv). %d training day(s) get a negative fitted value: a straight-line model can extrapolate below zero on very cold days. Coefficient estimates remain usable, but standard errors and p-values may be too optimistic.",
            final_model,
            ifelse(fd$p_value[1] < ALPHA, "is violated", "holds"), p_txt(fd$p_value[1]),
            ifelse(fd$p_value[2] < ALPHA, "is violated", "holds"), p_txt(fd$p_value[2]),
            ifelse(fd$p_value[3] < ALPHA, "are", "are not"), fd$statistic[3], p_txt(fd$p_value[3]),
            as.integer(fd$statistic[4]), n_negative_fit[[final_model]]),
    "These coefficients describe associations in observational data. They do not prove that, for example, warmer weather causes more rentals; other factors that move with temperature (season, daylight, events) may contribute."
  )
)
save_table(findings, "regression_findings")

# =============================================================================
# 9. Save the models for the dashboard what-if panel and the report
# =============================================================================
num_ranges <- train |>
  dplyr::summarise(dplyr::across(c(temp_c, humidity, windspeed_kmh),
                                 list(min = min, median = stats::median, max = max))) |>
  tidyr::pivot_longer(dplyr::everything(), names_to = c("variable", "stat"),
                      names_pattern = "(.*)_(min|median|max)") |>
  tidyr::pivot_wider(names_from = stat, values_from = value)

bundle <- list(
  models        = models,
  final_model   = final_model,
  train_medians = train_medians,
  ranges        = num_ranges,          # slider limits in the dashboard
  levels        = LEVELS,
  seed          = SEED,
  created       = Sys.time()
)
saveRDS(bundle, file.path(PATHS$models, "regression_models.rds"))

# Example what-if predictions, using the same helper the dashboard will call.
scenarios <- tibble::tibble(
  scenario   = c("Typical working day, Clear, Summer 2012",
                 "Same day but Rain/Snow",
                 "Cold Clear Winter working day 2012"),
  temp_c     = c(stats::median(train$temp_c), stats::median(train$temp_c), 8),
  humidity   = NA_real_, windspeed_kmh = NA_real_,     # -> training medians
  weather    = c("Clear", "Rain/Snow", "Clear"),
  season     = c("Summer", "Summer", "Winter"),
  workingday = "Yes", year = "2012"
)
whatif <- dplyr::bind_cols(scenarios, predict_rentals(bundle, scenarios)) |>
  dplyr::mutate(dplyr::across(c(fit, lwr, upr, lwr_floor0), round))
save_table(whatif, "regression_whatif_examples")

# =============================================================================
# 10. Console summary
# =============================================================================
log_step("04_regression: results")
print(as.data.frame(dplyr::select(metrics, model, r2, adj_r2, test_rmse, test_mae, test_r2, selected)),
      row.names = FALSE)
cat("\n")
print(as.data.frame(dplyr::select(diag_tests, model, check, statistic, p_display)), row.names = FALSE)
cat("\n")
for (f in findings$finding) cat("-", f, "\n")
cat("\nWhat-if examples:\n")
print(as.data.frame(dplyr::select(whatif, scenario, fit, lwr_floor0, upr)), row.names = FALSE)
