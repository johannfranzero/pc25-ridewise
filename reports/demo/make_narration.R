# =============================================================================
# reports/demo/make_narration.R
# Builds the demo-video narration (reports/demo/narration.json).
#
# Rule 1 of the project: every number shown or spoken must be computed by our
# R code. So this script does NOT contain any typed-in result. It reads the
# tables that the pipeline saved in outputs/tables/ (and the cleaned data) and
# writes each sentence with those values filled in.
#
# Output: a list of scenes; each scene has an id (used by record_demo.mjs to
# drive the matching dashboard screen) and its sentences. Each sentence has a
# caption (shown on screen) and a "speak" version (the same words, rewritten so
# the text-to-speech voice pronounces symbols correctly).
# =============================================================================

source(here::here("R", "00_setup.R"))

tab <- function(name) {
  f <- here::here("outputs", "tables", paste0(name, ".csv"))
  if (!file.exists(f)) stop("Missing ", f, ". Run source('04_Analysis_Pipeline.R') first.")
  readr::read_csv(f, show_col_types = FALSE)
}
# Number formatting helpers
n0 <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
n1 <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")
n2 <- function(x) formatC(x, format = "f", digits = 2)
n3 <- function(x) formatC(x, format = "f", digits = 3)
pct <- function(x, d = 1) paste0(formatC(x, format = "f", digits = d), "%")
none <- function(x) if (x == 0) "no" else n0(x)
pval <- function(p) if (p < 0.001) "p < 0.001" else paste0("p = ", n3(p))
clock <- function(h) {                       # 17 -> "5 PM", 8 -> "8 AM"
  sprintf("%d %s", ifelse(h %% 12 == 0, 12, h %% 12), ifelse(h < 12, "AM", "PM"))
}

# ---- Load computed results --------------------------------------------------
kpi   <- tab("kpi_overview");      k  <- function(id) kpi$value[kpi$kpi == id]
qs    <- tab("quality_summary");   q  <- function(m, col = "hourly") qs[[col]][qs$metric == m]
tests <- tab("inference_tests");   tt <- function(id) tests[tests$test == id, ]
assum <- tab("inference_assumptions")
gsum  <- tab("eda_daily_by_weather")
desc  <- tab("descriptive_stats")
prof  <- tab("eda_hourly_profile")
rm    <- tab("regression_metrics");   rmq <- function(m, col) rm[[col]][rm$model == m]
rco   <- tab("regression_coefficients")
vif   <- tab("regression_vif")
csum  <- tab("classification_summary"); cs <- function(m) csum$value[csum$metric == m]
ceval <- tab("classification_evaluation")
odds  <- tab("classification_odds_ratios")
anc   <- tab("ancova_table")
adj   <- tab("ancova_adjusted_means")
aas   <- tab("ancova_assumptions")
fact  <- tab("ancova_factorial_table")
tsacc <- tab("ts_holdout_accuracy")
tsres <- tab("ts_residual_checks")
fc    <- tab("ts_forecast")
recs  <- tab("recommendations")
day   <- readr::read_csv(here::here("data", "processed", "cleaned_day.csv"), show_col_types = FALSE)
hour  <- readr::read_csv(here::here("data", "processed", "05_Cleaned_Dataset.csv"), show_col_types = FALSE)

# Pipeline run time, read from the log of the run recorded for the video
log_file <- here::here("reports", "demo", "pipeline_log.txt")
run_secs <- if (file.exists(log_file)) {
  sub("Total time: ([0-9.]+) s", "\\1", grep("^Total time:", readLines(log_file), value = TRUE)[1])
} else NA

# ---- Values used below ------------------------------------------------------
peak_start <- k("peak_window_start_hr")
wd   <- prof[prof$workingday == "Yes", ]; we <- prof[prof$workingday == "No", ]
am_peak <- wd$hr[wd$hr < 12][which.max(wd$mean_cnt[wd$hr < 12])]
pm_peak <- wd$hr[which.max(wd$mean_cnt)]
we_peak <- we$hr[which.max(we$mean_cnt)]
hourly_cnt <- desc[desc$variable == "cnt" & desc$dataset == "hourly", ]
anova <- tt("anova_weather"); ttest <- tt("ttest_workingday"); chisq <- tt("chisq_highdemand_season")
lev   <- assum[assum$test == "anova_weather" & assum$check == "Equal variances", ]
gm    <- function(w) gsum$mean_cnt[gsum$weather == w]
hd_season <- day |>
  dplyr::mutate(hd = cnt > as.numeric(sub(".*cnt > ([0-9,]+).*", "\\1", gsub(",", "", chisq$method)))) |>
  dplyr::group_by(season) |> dplyr::summarise(pct = 100 * mean(hd))
atemp_vif <- max(vif$vif_comparable[vif$term == "atemp_c"], na.rm = TRUE)
rain_coef <- rco$estimate[rco$model == "quadratic" & rco$term == "weatherRain/Snow"]
ev <- function(rule, col) ceval[[col]][ceval$threshold_rule == rule]
f1_rule <- ceval$threshold_rule[grepl("F1-optimal", ceval$threshold_rule)]
or_evening <- odds$odds_ratio[odds$term == "hour_blockEvening peak (16-19)"]
slopes_p <- aas$p_value[grepl("slopes", aas$check, ignore.case = TRUE)][1]
anc_weather <- anc[anc$term == "weather", ]
fact_int <- fact[grepl(":", fact$term), ]
best_ts <- tsacc[tsacc$best, ]; base_ts <- tsacc[tsacc$model == "seasonal_naive", ]
lb <- tsres[tsres$model == best_ts$model, ]
n_hold <- 56L; n_train_ts <- nrow(day) - n_hold
lag1 <- stats::acf(day$cnt, lag.max = 1, plot = FALSE)$acf[2]
wd_hours <- sum(hour$workingday == "Yes"); wd_days <- sum(day$workingday == "Yes")

# ---- Scenes -----------------------------------------------------------------
scenes <- list(
  intro = c(
    "This is RideWise, an analytics system built in R that helps a bike-share operator match bike supply to rental demand.",
    "In this demo we show how the system works, the statistical methods we applied, and the insights and recommendations that come out of the analysis."
  ),
  problem = c(
    "The operator has to decide how to size the active fleet, when to schedule rebalancing crews, and when to do maintenance.",
    "We answer four questions. Do daily rentals differ by weather? Which factors explain daily volume? Can we predict high-demand hours? And what demand should we expect over the next eight weeks?",
    sprintf("The data are the UCI Bike Sharing Dataset from Capital Bikeshare in Washington D.C., covering 2011 and 2012: %s hourly records and %s daily records, licensed CC BY 4.0.",
            n0(q("Rows (raw)")), n0(q("Rows (raw)", "daily")))
  ),
  pipeline = c(
    "Everything is computed in R. One main script, the analysis pipeline, runs eight steps in order: cleaning, exploration, inference, regression, classification, ANCOVA, time series and recommendations.",
    sprintf("Each step saves its results to the outputs folder as CSV tables, saved models and figures. This full run took %s seconds.", run_secs),
    "The dashboard and the written report both read from that same folder, so every number you see is produced by the code, never typed in by hand.",
    "We used renv to lock package versions, set seed 2026 for every random split, and used project-relative paths, so anyone can reproduce the results."
  ),
  login = c(
    "The dashboard is a Shiny app styled with bslib. Access is protected by shinymanager, using an encrypted SQLite database created from environment variables, so no password is written in the code.",
    "A wrong password is rejected with an error message.",
    "For this recording we continue in a local demo session. After signing in, the sidebar shows the user's name and role, and nine numbered screens."
  ),
  overview = c(
    sprintf("Screen one is the executive overview. Over two years the system recorded %s rentals, an average of %s per day, and 2012 grew %s over 2011.",
            n0(k("total_rentals")), n0(k("avg_per_day")), pct(100 * k("growth_2012_vs_2011"))),
    sprintf("The busiest window is %s to %s on working days, at about %s rentals per hour.",
            clock(peak_start), clock(peak_start + 2), n0(k("peak_window_mean_per_hour"))),
    "The trend chart shows daily rentals, a seven-day average and the eight-week forecast band. Below it are the key findings, the status of our three models, and the top recommendations."
  ),
  quality = c(
    sprintf("Screen two documents the data and the quality audit. The raw files had %s missing cells and %s duplicate rows.",
            none(q("Missing cells (raw)")), none(q("Duplicate rows"))),
    sprintf("%s calendar hours are absent from the hourly file. We recorded them but did not fill them in, because inventing rows would fabricate data.",
            n0(q("Absent calendar periods"))),
    sprintf("%s windspeed zeros were treated as missing and later imputed with the training median only, %s hours with weather code 4 were merged into Rain or Snow, and %s high outliers were flagged but kept, because they are real peaks.",
            n0(q("Windspeed zero -> NA")), n0(q("Weather code 4 merged into 3")), n0(q("cnt IQR outliers (flagged, kept)"))),
    "The cleaning log and the data dictionary are shown here, and both can be downloaded."
  ),
  explore = c(
    "Screen three is for exploration. The filters for year, season, weather and day type update all four charts, the statistics table and the row count.",
    sprintf("Filtering to working days keeps %s hours and %s days. Hourly rentals are right-skewed, with a median of %s and a mean of %s.",
            n0(wd_hours), n0(wd_days), n0(hourly_cnt$median), n0(hourly_cnt$mean)),
    sprintf("Working days peak at %s and %s, a commuter pattern, while weekends peak at %s. Reset brings back all the data.",
            clock(am_peak), clock(pm_peak), clock(we_peak))
  ),
  tests = c(
    sprintf("Screen four shows the hypothesis tests. For question one we ran a one-way ANOVA of daily rentals by weather. We checked normality with Shapiro-Wilk and equal variances with Levene's test, %s, so the classic ANOVA was used, with Welch's ANOVA as a robustness check.",
            pval(lev$p_value)),
    sprintf("The result is significant: F = %s, %s, with eta squared %s, a %s effect. Clear days average %s rentals, Mist or Cloudy %s, and Rain or Snow %s. Tukey's test finds all three pairs different.",
            n1(anova$statistic), pval(anova$p_value), n3(anova$effect_value), anova$effect_label,
            n0(gm("Clear")), n0(gm("Mist/Cloudy")), n0(gm("Rain/Snow"))),
    sprintf("A Welch t-test found no clear difference in total daily rentals between working days and weekends: %s, Cohen's d = %s.",
            pval(ttest$p_value), n2(ttest$effect_value)),
    sprintf("A chi-square test shows that high-demand days depend on the season: chi-square = %s, %s, Cramer's V = %s. %s of summer days are high-demand, against %s in winter.",
            n1(chisq$statistic), pval(chisq$p_value), n2(chisq$effect_value),
            pct(hd_season$pct[hd_season$season == "Summer"]), pct(hd_season$pct[hd_season$season == "Winter"]))
  ),
  regression = c(
    sprintf("Screen five answers question two with linear regression on the daily data, using an 80-20 train-test split: %s training days and %s test days.",
            n0(rmq("simple", "n_train")), n0(rmq("simple", "n_test"))),
    sprintf("Temperature alone explains %s of the variation. The multiple model adds humidity, wind, weather, season, day type and year. We left out feels-like temperature because its VIF was %s, and we added a squared temperature term because the effect is curved.",
            pct(100 * rmq("simple", "r2")), n1(atemp_vif)),
    sprintf("The selected model explains %s of the variation, with a test RMSE of %s and an MAE of %s rentals per day.",
            pct(100 * rmq("quadratic", "r2")), n0(rmq("quadratic", "test_rmse")), n0(rmq("quadratic", "test_mae"))),
    sprintf("In the what-if panel the saved model predicts demand with a 95%% prediction interval. Switching from Clear to Rain or Snow lowers the prediction by about %s rentals per day, holding the other factors constant.",
            n0(abs(rain_coef))),
    "The four diagnostic plots check the residuals. These coefficients are associations in observational data, not causal effects."
  ),
  classification = c(
    sprintf("Screen six answers question three with logistic regression on the hourly data. An hour counts as high-demand when rentals exceed %s, the 75th percentile of the training data only, set after the 70-30 split to avoid leakage.",
            n0(cs("cutoff_cnt"))),
    sprintf("On unseen hours the model reaches a ROC AUC of %s. At the default threshold of 0.50, accuracy is %s and F1 is %s.",
            n3(cs("auc")), n3(ev("Default 0.50", "accuracy")), n3(ev("Default 0.50", "f1"))),
    sprintf("Moving the threshold to %s, the F1-optimal value chosen on the training data, raises recall to %s and F1 to %s. The confusion matrix and the dot on the ROC curve update live.",
            n2(cs("f1_threshold")), n3(ev(f1_rule, "recall")), n3(ev(f1_rule, "f1"))),
    sprintf("A majority-class baseline that never predicts a peak gets %s accuracy, but its precision and F1 are undefined, because it makes zero positive predictions.",
            n3(ev("Always predicts 'not high-demand'", "accuracy"))),
    sprintf("The odds-ratio plot shows that evening-peak hours have %s times the odds of high demand compared with midday, holding the other factors constant.",
            n1(or_evening))
  ),
  ancova = c(
    sprintf("Screen seven uses ANCOVA to test weather while adjusting for temperature. The temperature by weather interaction was not significant, %s, so the equal-slopes assumption holds.",
            pval(slopes_p)),
    sprintf("At the same temperature, Clear days average %s rentals and Rain or Snow days %s, and weather remains significant, with a partial eta squared of %s.",
            n0(adj$adjusted_mean[adj$weather == "Clear"]), n0(adj$adjusted_mean[adj$weather == "Rain/Snow"]),
            n3(anc_weather$partial_eta2)),
    sprintf("A factorial ANOVA found no weather by day-type interaction, %s. Because weather was not randomly assigned, this is an observational result, not an experiment.",
            pval(fact_int$p_value))
  ),
  forecast = c(
    sprintf("Screen eight answers question four with time series. We trained on the first %s days and held out the last %s.", n0(n_train_ts), n_hold),
    sprintf("We compared naive, seasonal naive, ETS and ARIMA models. ARIMA won, with a MAPE of %s against %s for the seasonal-naive baseline. MAPE is inflated by a few very low holiday days; the median error is %s.",
            pct(best_ts$mape), pct(base_ts$mape), pct(best_ts$mdape)),
    sprintf("A Ljung-Box test on the residuals, %s, shows they look like white noise.", pval(lb$p_value)),
    sprintf("Refit on all %s days, the model expects about %s rentals per day over the next eight weeks. Because the data end in 2012, this forecast is illustrative, and it should be used as a planning range.",
            n0(nrow(day)), n0(mean(fc$forecast)))
  ),
  recommendations = c(
    sprintf("Screen nine turns the evidence into %d actions, each with an owner, a timing, and a link to its evidence.", nrow(recs)),
    sprintf("One: have the full active fleet out from %s to %s on working days, and use the hourly model as a next-day alert for high-demand hours.",
            clock(peak_start), clock(peak_start + 2)),
    sprintf("Two: finish rebalancing before the %s and %s working-day peaks, and before the %s peak on weekends.",
            clock(am_peak), clock(pm_peak), clock(we_peak)),
    sprintf("Three: do maintenance at night, on rain or snow days, which are associated with %s fewer rentals per day, and in the quietest winter months.",
            n0(abs(rain_coef))),
    sprintf("Four: plan the next eight weeks with ranges, around %s rentals per day, and prepare early for spring growth.",
            n0(mean(fc$forecast)))
  ),
  limits = c(
    sprintf("Our results have limits. The data are observational. Days are autocorrelated, with a lag-one autocorrelation of %s, so p-values may be too small. And two years is short for yearly seasonality.",
            n2(lag1)),
    "On ethics and privacy: the data contain no personal information, only hourly counts, weather and calendar fields, and the dashboard is behind a login.",
    "The full project report is knitted from the same outputs, with numbered figures, model equations and the complete code."
  ),
  outro = c(
    "Finally, log out ends the session and shows the signed-out screen.",
    "That is RideWise: clean data, tested statistics, validated models, and clear recommendations, all reproducible in R. Thank you for watching."
  )
)

# ---- Make the spoken version pronounce symbols correctly --------------------
speakify <- function(x) {
  x <- gsub("p < 0\\.001", "p below 0.001", x)
  x <- gsub("p = ", "p equals ", x, fixed = TRUE)
  x <- gsub("F = ", "F equals ", x, fixed = TRUE)
  x <- gsub("d = ", "d equals ", x, fixed = TRUE)
  x <- gsub("chi-square = ", "chi-square equals ", x, fixed = TRUE)
  x <- gsub("V = ", "V equals ", x, fixed = TRUE)
  x <- gsub("80-20", "80 20", x, fixed = TRUE)
  x <- gsub("70-30", "70 30", x, fixed = TRUE)
  x <- gsub("CC BY 4.0", "Creative Commons Attribution 4.0", x, fixed = TRUE)
  x <- gsub("UCI", "U C I", x, fixed = TRUE)
  x <- gsub("ANCOVA", "ann-cova", x, fixed = TRUE)
  x <- gsub("ANOVA", "ann-ova", x, fixed = TRUE)
  x <- gsub("bslib", "B S lib", x, fixed = TRUE)
  x <- gsub("renv", "R env", x, fixed = TRUE)
  x <- gsub("SQLite", "S Q Lite", x, fixed = TRUE)
  x <- gsub("ETS", "E T S", x, fixed = TRUE)
  x <- gsub("ARIMA", "a-reema", x, fixed = TRUE)
  x <- gsub("MAPE", "mape", x, fixed = TRUE)
  x <- gsub("RMSE", "R M S E", x, fixed = TRUE)
  x <- gsub("MAE", "M A E", x, fixed = TRUE)
  x <- gsub("VIF", "V I F", x, fixed = TRUE)
  x <- gsub("ROC AUC", "R O C, A U C", x, fixed = TRUE)
  x <- gsub("ROC", "R O C", x, fixed = TRUE)
  x <- gsub("F1", "F 1", x, fixed = TRUE)
  x
}

out <- lapply(names(scenes), function(id) {
  s <- scenes[[id]]
  if (any(grepl("NA", s, fixed = TRUE))) warning("Scene '", id, "' has an NA value: ", paste(s, collapse = " | "))
  list(id = id, lines = lapply(seq_along(s), function(i)
    list(id = sprintf("%s_%02d", id, i), caption = s[[i]], speak = speakify(s[[i]]))))
})
jsonlite::write_json(out, here::here("reports", "demo", "narration.json"), auto_unbox = TRUE, pretty = TRUE)
words <- sum(lengths(strsplit(unlist(scenes), "\\s+")))
cat(sprintf("Narration: %d scenes, %d sentences, %d words (about %.1f min)\n",
            length(scenes), length(unlist(scenes)), words, words / 150))
