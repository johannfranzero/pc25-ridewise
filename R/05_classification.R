# =============================================================================
# RideWise | R/05_classification.R   (Guide part E: binary classification)
#
# Q3 Peaks: can we predict which HOURS will be high-demand?
#
# Steps
#   1. 70/30 split of the 17,379 hours, stratified so that busy and quiet
#      hours are spread evenly over train and test (seed 2026).
#   2. Target learned from TRAIN only: high_demand = 1 if cnt > 75th
#      percentile of TRAINING cnt. The same cut-off is applied to test.
#   3. Missing humidity filled with the TRAINING median.
#   4. glm(family = binomial) with: hour block, workingday, weather, temp_c,
#      humidity, season, year.
#   5. Threshold 0.50 and an F1-optimal threshold chosen on TRAINING data;
#      both evaluated on the unseen TEST hours.
#   6. Confusion matrix, accuracy, precision, recall, F1, ROC AUC; majority-
#      class baseline; odds ratios with 95% CI.
#   7. Metrics at every threshold 0.01-0.99 saved for the dashboard slider.
#
# casual and registered are NOT used: they add up to cnt (target leakage).
# =============================================================================

if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))
suppressPackageStartupMessages(require_packages(c("pROC", "broom")))

ALPHA <- 0.05
hour <- load_clean("hour")

# Hour-of-day blocks used as a predictor (operator-friendly time windows).
HOUR_BLOCKS <- c("Night (0-5)", "Morning peak (6-9)", "Midday (10-15)",
                 "Evening peak (16-19)", "Late (20-23)")
hour <- dplyr::mutate(hour, hour_block = factor(
  dplyr::case_when(hr <= 5  ~ HOUR_BLOCKS[1],
                   hr <= 9  ~ HOUR_BLOCKS[2],
                   hr <= 15 ~ HOUR_BLOCKS[3],
                   hr <= 19 ~ HOUR_BLOCKS[4],
                   TRUE     ~ HOUR_BLOCKS[5]),
  levels = HOUR_BLOCKS))
# Reference group for the odds ratios = Midday. (Night is almost never busy,
# so odds ratios "vs night" are in the thousands with huge intervals; Midday
# gives readable comparisons for the operator's peak windows.)
hour$hour_block <- stats::relevel(hour$hour_block, ref = "Midday (10-15)")

# =============================================================================
# 1. Stratified 70/30 split (BEFORE the target cut-off is learned)
# =============================================================================
# The target needs a cut-off learned from the training set, so we cannot
# stratify on the final target before splitting. Instead we stratify on the
# rank quartile of cnt (dplyr::ntile: ranks only, no threshold value is
# learned). Sampling 70% inside each quartile guarantees that train and test
# get the same mix of quiet and busy hours, and therefore the same class
# balance for the "top 25%" target.
log_step("05_classification: stratified 70/30 split (seed 2026)")
set.seed(SEED)
hour <- hour |>
  dplyr::mutate(row_id = dplyr::row_number(),
                stratum = dplyr::ntile(cnt, 4))
train_ids <- hour |>
  dplyr::group_by(stratum) |>
  dplyr::slice_sample(prop = 0.7) |>
  dplyr::pull(row_id)
hour$set <- ifelse(hour$row_id %in% train_ids, "train", "test")

# =============================================================================
# 2. Target defined from TRAINING data only
# =============================================================================
cutoff <- unname(stats::quantile(hour$cnt[hour$set == "train"], 0.75))
hour$high_demand <- as.integer(hour$cnt > cutoff)

# Training median for humidity (22 hours on 2011-03-10 were 0 -> NA).
train_medians <- learn_medians(hour[hour$set == "train", ], "humidity")
hour  <- impute_medians(hour, train_medians)
train <- dplyr::filter(hour, set == "train")
test  <- dplyr::filter(hour, set == "test")

balance <- hour |>
  dplyr::group_by(set) |>
  dplyr::summarise(hours = dplyr::n(),
                   pct_high = round(100 * mean(high_demand), 2),
                   high_demand = sum(high_demand), .groups = "drop") |>
  dplyr::relocate(high_demand, .before = pct_high) |>
  dplyr::mutate(cutoff_cnt = cutoff,
                rule = sprintf("high_demand = 1 if cnt > %.0f (75th percentile of TRAINING cnt)", cutoff))
save_table(balance, "classification_class_balance")
print(as.data.frame(balance[, 1:4]), row.names = FALSE)

# =============================================================================
# 3. Logistic regression (fitted on TRAIN)
# =============================================================================
log_step("05_classification: fitting logistic regression")
f_logit <- high_demand ~ hour_block + workingday + weather + temp_c + humidity + season + year
logit   <- stats::glm(f_logit, family = stats::binomial, data = train)

train$prob <- stats::predict(logit, type = "response")
test$prob  <- stats::predict(logit, newdata = test, type = "response")

# Sensitivity check (not the main model): commuter peaks only exist on
# working days, so does letting the hour-block effect differ by day type help?
logit_int <- stats::glm(update(f_logit, . ~ . + hour_block:workingday),
                        family = stats::binomial, data = train)
test_prob_int <- stats::predict(logit_int, newdata = test, type = "response")

# =============================================================================
# 4. Metrics helpers
# =============================================================================
# Precision = TP/(TP+FP) is 0/0 (undefined) when the model predicts no
# positives at all; F1 then is undefined too. We return NA, not 0, and explain.
class_metrics <- function(actual, prob, threshold) {
  pred <- as.integer(prob >= threshold)
  tp <- sum(pred == 1 & actual == 1); fp <- sum(pred == 1 & actual == 0)
  tn <- sum(pred == 0 & actual == 0); fn <- sum(pred == 0 & actual == 1)
  precision <- if ((tp + fp) == 0) NA_real_ else tp / (tp + fp)
  recall    <- if ((tp + fn) == 0) NA_real_ else tp / (tp + fn)
  f1 <- if (is.na(precision) || is.na(recall) || (precision + recall) == 0) NA_real_
        else 2 * precision * recall / (precision + recall)
  tibble::tibble(threshold, tp, fp, tn, fn,
                 accuracy = (tp + tn) / length(actual),
                 precision, recall,
                 specificity = tn / (tn + fp),
                 f1)
}

# =============================================================================
# 5. Thresholds: 0.50 and F1-optimal (chosen on TRAINING data)
# =============================================================================
grid <- seq(0.01, 0.99, by = 0.01)
train_grid <- purrr::map_dfr(grid, \(t) class_metrics(train$high_demand, train$prob, t))
f1_threshold <- train_grid$threshold[which.max(train_grid$f1)]

# Metrics at every threshold on the TEST set (the dashboard slider reads this).
test_grid <- purrr::map_dfr(grid, \(t) class_metrics(test$high_demand, test$prob, t)) |>
  dplyr::mutate(dplyr::across(accuracy:f1, \(x) round(x, 4)))
save_table(test_grid, "classification_threshold_metrics")

# =============================================================================
# 6. Test-set evaluation, ROC AUC and baseline
# =============================================================================
log_step("05_classification: test-set evaluation")
roc_obj <- pROC::roc(test$high_demand, test$prob, levels = c(0, 1), direction = "<", quiet = TRUE)
auc     <- as.numeric(pROC::auc(roc_obj))
auc_ci  <- as.numeric(pROC::ci.auc(roc_obj))      # DeLong 95% CI
auc_int <- as.numeric(pROC::auc(pROC::roc(test$high_demand, test_prob_int,
                                          levels = c(0, 1), direction = "<", quiet = TRUE)))

# Majority-class baseline: always predict the most common class (0 = normal).
majority <- as.integer(mean(train$high_demand) >= 0.5)
baseline <- class_metrics(test$high_demand, rep(majority, nrow(test)), 0.5)

eval_tab <- dplyr::bind_rows(
  dplyr::mutate(class_metrics(test$high_demand, test$prob, 0.5),
                model = "Logistic regression", threshold_rule = "Default 0.50"),
  dplyr::mutate(class_metrics(test$high_demand, test$prob, f1_threshold),
                model = "Logistic regression", threshold_rule = "F1-optimal (chosen on training data)"),
  dplyr::mutate(baseline, model = "Majority-class baseline",
                threshold_rule = "Always predicts 'not high-demand'")
) |>
  dplyr::mutate(auc = c(auc, auc, 0.5),
                note = c("", "",
                         "Predicts no positives, so TP + FP = 0: precision = 0/0 and F1 are undefined (NA); recall = 0")) |>
  dplyr::relocate(model, threshold_rule) |>
  dplyr::mutate(dplyr::across(c(accuracy, precision, recall, specificity, f1, auc), \(x) round(x, 4)))
save_table(eval_tab, "classification_evaluation")

# ROC curve points (for the dashboard plot and the "where is my threshold" dot).
roc_points <- tibble::tibble(threshold = roc_obj$thresholds,
                             fpr = 1 - roc_obj$specificities,
                             tpr = roc_obj$sensitivities) |>
  dplyr::filter(is.finite(threshold)) |>
  dplyr::arrange(fpr, tpr) |>
  dplyr::slice(unique(round(seq(1, dplyr::n(), length.out = 400))))
save_table(roc_points, "classification_roc_points")

save_table(dplyr::select(test, date, hr, hour_block, cnt, high_demand, prob) |>
             dplyr::mutate(prob = round(prob, 5)),
           "classification_test_predictions")

auc_summary <- tibble::tibble(
  metric = c("auc", "auc_ci_low", "auc_ci_high", "f1_threshold", "cutoff_cnt",
             "auc_with_interaction", "train_hours", "test_hours"),
  value  = c(auc, auc_ci[1], auc_ci[3], f1_threshold, cutoff, auc_int, nrow(train), nrow(test))
)
save_table(auc_summary, "classification_summary")

# =============================================================================
# 7. Odds ratios with 95% CI
# =============================================================================
or_tab <- broom::tidy(logit, conf.int = TRUE, conf.method = "Wald", exponentiate = TRUE) |>
  dplyr::filter(term != "(Intercept)") |>
  dplyr::transmute(term, odds_ratio = estimate, conf.low, conf.high, p.value,
                   p_display = fmt_p(p.value), significant = p.value < ALPHA) |>
  dplyr::mutate(dplyr::across(c(odds_ratio, conf.low, conf.high), \(x) signif(x, 4)),
                reading = dplyr::case_when(
                  term == "temp_c"   ~ "per +1 °C",
                  term == "humidity" ~ "per +1 % humidity",
                  TRUE ~ "vs reference group"))
save_table(or_tab, "classification_odds_ratios")

# =============================================================================
# 8. Figures
# =============================================================================
log_step("05_classification: figures")
m50 <- eval_tab[1, ]; mf1 <- eval_tab[2, ]

p_roc <- ggplot(roc_points, aes(fpr, tpr)) +
  geom_abline(linetype = "dashed", colour = RW_COLS$muted) +
  geom_line(colour = RW_COLS$blue, linewidth = 1) +
  annotate("point", x = 1 - m50$specificity, y = m50$recall, colour = RW_COLS$orange, size = 3) +
  annotate("text", x = 1 - m50$specificity, y = m50$recall, hjust = -0.15,
           label = "threshold 0.50", colour = RW_COLS$orange, size = 3.3) +
  annotate("point", x = 1 - mf1$specificity, y = mf1$recall, colour = RW_COLS$green, size = 3) +
  annotate("text", x = 1 - mf1$specificity, y = mf1$recall, hjust = -0.15, vjust = 1.4,
           label = sprintf("F1-optimal %.2f", f1_threshold), colour = RW_COLS$green, size = 3.3) +
  coord_equal() +
  labs(title = "ROC curve on the test hours",
       subtitle = sprintf("AUC = %.3f (95%% CI %.3f-%.3f); dashed line = random guessing",
                          auc, auc_ci[1], auc_ci[3]),
       x = "False positive rate (1 - specificity)", y = "True positive rate (recall)") +
  theme_ridewise()
save_figure(p_roc, "cls_01_roc", width = 6, height = 6)

# Readable labels: "hour_blockEvening peak (16-19)" -> "Hour: Evening peak (16-19)"
or_plot <- or_tab |>
  dplyr::mutate(label = term |>
                  stringr::str_replace("^hour_block", "Hour: ") |>
                  stringr::str_replace("^season", "Season: ") |>
                  stringr::str_replace("^weather", "Weather: ") |>
                  stringr::str_replace("^year", "Year: ") |>
                  stringr::str_replace("^workingdayYes", "Working day") |>
                  stringr::str_replace("^temp_c$", "Temperature (+1 °C)") |>
                  stringr::str_replace("^humidity$", "Humidity (+1 %)"),
                term = forcats::fct_reorder(label, odds_ratio))
p_or <- ggplot(or_plot, aes(odds_ratio, term, colour = significant)) +
  geom_vline(xintercept = 1, colour = RW_COLS$muted) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.25, orientation = "y") +
  geom_point(size = 2.4) +
  scale_x_log10(breaks = c(0.001, 0.01, 0.1, 0.5, 1, 2, 5, 10),
                labels = c("0.001", "0.01", "0.1", "0.5", "1", "2", "5", "10")) +
  scale_colour_manual(values = c(`TRUE` = RW_COLS$blue, `FALSE` = RW_COLS$orange),
                      labels = c(`TRUE` = "p < 0.05", `FALSE` = "not significant")) +
  labs(title = "Odds ratios for a high-demand hour (95% CI, log scale)",
       subtitle = "vs Midday, non-working day, Clear, Winter, 2011. OR > 1 = higher odds",
       x = "Odds ratio", y = NULL, colour = NULL) +
  theme_ridewise()
save_figure(p_or, "cls_02_odds_ratios", height = 5.5)

cm_data <- tibble::tibble(
  actual    = factor(c("High", "High", "Normal", "Normal"), levels = c("Normal", "High")),
  predicted = factor(c("High", "Normal", "High", "Normal"), levels = c("Normal", "High")),
  n         = c(m50$tp, m50$fn, m50$fp, m50$tn),
  correct   = c(TRUE, FALSE, FALSE, TRUE))
p_cm <- ggplot(cm_data, aes(predicted, actual, fill = correct)) +
  geom_tile(colour = "white", linewidth = 1.5) +
  geom_text(aes(label = scales::comma(n)), size = 6, colour = "white", fontface = "bold") +
  scale_fill_manual(values = c(`TRUE` = RW_COLS$blue, `FALSE` = RW_COLS$orange), guide = "none") +
  labs(title = "Confusion matrix, test hours, threshold 0.50",
       subtitle = sprintf("Accuracy %.3f | Precision %.3f | Recall %.3f | F1 %.3f",
                          m50$accuracy, m50$precision, m50$recall, m50$f1),
       x = "Predicted", y = "Actual") +
  theme_ridewise()
save_figure(p_cm, "cls_03_confusion_matrix", width = 6, height = 5)

# =============================================================================
# 9. Save model and findings
# =============================================================================
saveRDS(list(model = logit, cutoff = cutoff, f1_threshold = f1_threshold,
             train_medians = train_medians, hour_blocks = HOUR_BLOCKS, seed = SEED),
        file.path(PATHS$models, "classification_model.rds"))

or_get <- function(t) or_tab$odds_ratio[or_tab$term == t]
findings <- tibble::tibble(
  topic = c("target", "performance", "threshold", "baseline", "odds_ratios", "sensitivity", "causation"),
  finding = c(
    sprintf("A high-demand hour has more than %.0f rentals (75th percentile of the %s training hours). %.1f%% of training and %.1f%% of test hours are high-demand.",
            cutoff, scales::comma(nrow(train)), balance$pct_high[balance$set == "train"],
            balance$pct_high[balance$set == "test"]),
    sprintf("On %s unseen test hours the model ranks high-demand hours well (ROC AUC = %.3f, 95%% CI %.3f-%.3f). At threshold 0.50: accuracy %.3f, precision %.3f, recall %.3f, F1 %.3f.",
            scales::comma(nrow(test)), auc, auc_ci[1], auc_ci[3],
            m50$accuracy, m50$precision, m50$recall, m50$f1),
    sprintf("The F1-optimal threshold chosen on training data is %.2f. On test it gives precision %.3f, recall %.3f, F1 %.3f: %s.",
            f1_threshold, mf1$precision, mf1$recall, mf1$f1,
            ifelse(mf1$recall > m50$recall, "it catches more peak hours at the cost of more false alarms",
                   "it is stricter, with fewer false alarms but more missed peaks")),
    sprintf("A majority-class baseline that always says 'not high-demand' scores accuracy %.3f, but it never finds a peak hour: recall is 0 and precision (0/0) and F1 are undefined. The model's accuracy of %.3f must be judged against that %.3f.",
            baseline$accuracy, m50$accuracy, baseline$accuracy),
    sprintf("Holding the other factors constant, evening-peak hours have %.2f times and morning-peak hours %.2f times the odds of being high-demand compared with midday hours, while night hours have %.4f times the odds. Each +1 °C multiplies the odds by %.3f, and Rain/Snow hours have %.2f times the odds of Clear hours.",
            or_get("hour_blockEvening peak (16-19)"), or_get("hour_blockMorning peak (6-9)"),
            or_get("hour_blockNight (0-5)"), or_get("temp_c"), or_get("weatherRain/Snow")),
    sprintf("Sensitivity check: letting the hour-block effect differ by working day raises test AUC from %.3f to %.3f, so commuter peaks depend on day type. The main model keeps the specified predictors so its odds ratios stay simple to read.",
            auc, auc_int),
    "Odds ratios describe associations in observational data, not causes."
  )
)
save_table(findings, "classification_findings")

log_step("05_classification: results")
print(as.data.frame(dplyr::select(eval_tab, model, threshold_rule, accuracy, precision, recall, f1, auc)),
      row.names = FALSE)
cat("\n")
for (f in findings$finding) cat("-", f, "\n")
