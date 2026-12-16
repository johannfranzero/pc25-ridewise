# =============================================================================
# RideWise | dashboard/app.R   (deliverable 03_Executive_Dashboard / app.R)
#
# Executive dashboard for the bike-share operator. It does NOT re-run the
# analysis: it READS the tables, models and cleaned data that
# 04_Analysis_Pipeline.R saved, so the dashboard and the report always agree.
# The only live computations are filters (Explore), the what-if predict() and
# the threshold slider lookup, all based on those saved outputs.
#
# Run (from the project folder):
#   source("04_Analysis_Pipeline.R")           # once, creates outputs/
#   source("dashboard/setup_credentials.R")    # once, creates the login DB
#   shiny::runApp("dashboard")
# =============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(shinymanager)
  library(DT)
})
# Draw plots with ragg: more robust than the default Windows PNG device,
# which can crash when many plots are resized at once.
options(shiny.useragg = TRUE)
if (requireNamespace("ragg", quietly = TRUE)) options(shiny.usecairo = FALSE)

# Shared setup: paths, colours, theme, helper functions (same file the
# pipeline uses). here::here() finds the project root from dashboard/.
if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))

# ---- 1. Check that the pipeline outputs exist --------------------------------
needed_tables <- c(
  "kpi_overview", "eda_daily_trend", "key_findings", "model_status", "recommendations",
  "quality_summary", "cleaning_log", "inference_tests", "inference_assumptions",
  "inference_tukey_weather", "inference_chisq_table", "inference_limitations",
  "regression_metrics", "regression_coefficients", "regression_vif", "regression_equations",
  "regression_diagnostics_data", "regression_findings",
  "classification_class_balance", "classification_threshold_metrics", "classification_evaluation",
  "classification_roc_points", "classification_odds_ratios", "classification_summary",
  "classification_findings", "ancova_design", "ancova_table", "ancova_assumptions",
  "ancova_adjusted_means", "ancova_pairwise", "ancova_factorial_table",
  "ancova_factorial_cell_means", "ancova_findings", "ts_forecast", "ts_stl_components",
  "ts_holdout_accuracy", "ts_findings", "ts_residual_checks", "limitations")
needed_files <- c(file.path(PATHS$tables, paste0(needed_tables, ".csv")),
                  file.path(PATHS$models, c("regression_models.rds", "ancova_models.rds")),
                  PATHS$clean_hour, PATHS$clean_day, PATHS$dictionary)
missing_files <- needed_files[!file.exists(needed_files)]

# ---- 2. Login settings (passphrase from .Renviron, never in code) ----------
if (file.exists(here::here(".Renviron")) && Sys.getenv("RIDEWISE_DB_PASSPHRASE") == "") {
  readRenviron(here::here(".Renviron"))
}
db_path    <- here::here("dashboard", "credentials.sqlite")
passphrase <- Sys.getenv("RIDEWISE_DB_PASSPHRASE")

message_page <- function(title, ...) {
  page(theme = bs_theme(version = 5), tags$head(tags$link(rel = "stylesheet", href = "styles.css")),
       div(class = "rw-empty",
           rw_card(div(class = "rw-brand", style = "padding:0 0 12px",
                       tags$img(src = "logo.svg"),
                       div(div(class = "rw-brand-name", style = "color:#14213D", "RideWise"),
                           div(class = "rw-brand-sub", "Demand Intelligence"))),
                   h3(class = "rw-card-title", title), ...)))
}

if (length(missing_files) > 0) {
  # Friendly stop: tell the user exactly what to run.
  ui <- message_page(
    "The analysis outputs are missing",
    p("The dashboard reads its numbers from the outputs/ folder, which is created by the analysis pipeline."),
    p("In R, from the project folder, run:"),
    tags$pre(class = "rw-code", 'source("04_Analysis_Pipeline.R")\nshiny::runApp("dashboard")'),
    p(class = "rw-card-sub", sprintf("%d file(s) missing, for example: %s", length(missing_files),
                                     sub(paste0(here::here(), "/"), "", missing_files[1]))))
  shinyApp(ui, function(input, output, session) {})
} else if (!file.exists(db_path) || passphrase == "") {
  ui <- message_page(
    "Login is not set up yet",
    p("The dashboard is protected by a login. Create the encrypted credentials database first:"),
    tags$ol(tags$li("Copy .Renviron.example to .Renviron and fill in the values."),
            tags$li("Restart R, then run:")),
    tags$pre(class = "rw-code", 'source("dashboard/setup_credentials.R")\nshiny::runApp("dashboard")'))
  shinyApp(ui, function(input, output, session) {})
} else {

# =============================================================================
# 3. Load everything the screens need (read once at start-up)
# =============================================================================
tbl_files <- list.files(PATHS$tables, pattern = "\\.csv$", full.names = TRUE)
TB <- stats::setNames(
  lapply(tbl_files, readr::read_csv, show_col_types = FALSE, progress = FALSE),
  tools::file_path_sans_ext(basename(tbl_files)))
dictionary <- readr::read_csv(PATHS$dictionary, show_col_types = FALSE)
hour <- load_clean("hour")
day  <- load_clean("day")
reg_bundle <- readRDS(file.path(PATHS$models, "regression_models.rds"))
anc_models <- readRDS(file.path(PATHS$models, "ancova_models.rds"))

kpi_d  <- function(k) TB$kpi_overview$display[TB$kpi_overview$kpi == k]
kpi_v  <- function(k) TB$kpi_overview$value[TB$kpi_overview$kpi == k]
qs     <- function(m, col = "hourly") TB$quality_summary[[col]][TB$quality_summary$metric == m]
test_r <- function(id) TB$inference_tests[TB$inference_tests$test == id, ]
fnd    <- function(tab, topic) tab$finding[tab$topic == topic]
cls_s  <- function(m) TB$classification_summary$value[TB$classification_summary$metric == m]
final_reg <- reg_bundle$final_model
best_ts   <- TB$ts_holdout_accuracy[TB$ts_holdout_accuracy$best, ]
reg_label <- c(simple = "Simple: temperature only", multiple = "Multiple",
               quadratic = "Multiple + temperature²")
reg_label[final_reg] <- paste(reg_label[final_reg], "(selected)")

# =============================================================================
# 4. Screens
# =============================================================================

# ---- 01 Executive overview ---------------------------------------------------
page_overview <- function() {
  peak <- strsplit(kpi_d("peak_window_start_hr"), " ")[[1]][1]
  recs <- TB$recommendations
  tagList(
    rw_page_head("01", "Executive overview",
                 "How should RideWise size the active fleet, schedule rebalancing crews and time maintenance so supply meets rental demand?",
                 badge = "Capital Bikeshare · 2011-2012"),
    rw_grid(cols = "4",
      rw_kpi("Total rentals", kpi_d("total_rentals"), sprintf("%s days of operation", kpi_d("days_covered"))),
      rw_kpi("Average per day", kpi_d("avg_per_day"), "rentals per day, both years"),
      rw_kpi("Growth 2012 vs 2011", paste0("+", kpi_d("growth_2012_vs_2011")), "total annual rentals"),
      rw_kpi("Peak window", peak, sprintf("working days, about %s rentals/hour", kpi_d("peak_window_mean_per_hour")))),
    rw_card(title = "Daily rentals, 7-day average and 8-week forecast",
            subtitle = sprintf("Forecast: %s refit on all days; shaded bands = 80%% and 95%% intervals (illustrative, data end Dec 2012)",
                               best_ts$description),
            plotOutput("ov_trend", height = "300px")),
    h3(class = "rw-card-title", style = "margin:22px 0 10px", "Key findings"),
    rw_grid(cols = "4", lapply(seq_len(nrow(TB$key_findings)), function(i) {
      rw_card(div(class = "rw-finding-num", i),
              h3(class = "rw-card-title", TB$key_findings$title[i]),
              p(class = "rw-card-sub", style = "margin:6px 0 0", TB$key_findings$text[i]))
    })),
    h3(class = "rw-card-title", style = "margin:22px 0 10px", "Model status"),
    rw_grid(cols = "3", lapply(seq_len(nrow(TB$model_status)), function(i) {
      m <- TB$model_status[i, ]
      rw_card(title = m$model, subtitle = m$method,
              right = span(class = "rw-badge green", m$status),
              div(class = "rw-kpi-value small", m$headline),
              div(class = "rw-kpi-sub", m$detail))
    })),
    div(class = "rw-card-head", style = "margin:22px 0 10px",
        h3(class = "rw-card-title", "Top recommendations"), page_link("All recommendations →", "p09")),
    rw_grid(cols = "3", lapply(1:3, function(i) {
      rw_card(div(class = "rw-finding-num", i),
              h3(class = "rw-card-title", recs$title[i]),
              p(class = "rw-card-sub", style = "margin:6px 0 0", recs$action[i]),
              div(class = "rw-rec-meta", span(class = "k", "Owner"), span(recs$owner[i]),
                  span(class = "k", "When"), span(recs$when[i])))
    }))
  )
}

# ---- 02 Data & quality -------------------------------------------------------
page_data <- function() {
  tagList(
    rw_page_head("02", "Data & quality",
                 "Where the data come from, how they were cleaned, and what the quality audit found.",
                 badge = "CC BY 4.0", badge_class = "green"),
    rw_grid(cols = "2-1",
      rw_card(title = "Source & license",
        tags$p(tags$b("UCI Bike Sharing Dataset"), " (Fanaee-T & Gama, 2013): two years of rentals from Capital Bikeshare, Washington D.C., with weather and calendar information."),
        rw_table(tibble::tibble(
          Item = c("Coverage", "Files", "License", "Raw data"),
          Detail = c(sprintf("%s to %s", format(min(day$date)), format(max(day$date))),
                     sprintf("hour.csv (%s rows), day.csv (%s rows)", scales::comma(qs("Rows (raw)")),
                             scales::comma(qs("Rows (raw)", "daily"))),
                     "Creative Commons Attribution 4.0 (CC BY 4.0): sharing and adaptation allowed with credit",
                     "Kept unchanged in data/raw/; every change happens in R code")))),
      rw_card(title = "Dataset change justification",
        p(class = "rw-card-sub", "Milestones 1-2 used a different dataset."),
        rw_note(colour = "orange", tags$b("Previous dataset: "), "[PREVIOUS DATASET]", tags$br(),
                tags$b("Reason for change: "), "[REASON]"),
        p(class = "rw-card-sub", style = "margin-top:10px",
          "The new data add a real hourly/daily time index, a binary target and a group-covariate structure needed for the final methods."))),
    rw_grid(cols = "5",
      rw_kpi("Hourly rows", scales::comma(qs("Rows (raw)")), sprintf("%s daily rows", qs("Rows (raw)", "daily"))),
      rw_kpi("Missing cells", scales::comma(qs("Missing cells (raw)")), "in both raw files"),
      rw_kpi("Duplicate rows", scales::comma(qs("Duplicate rows")), "none removed"),
      rw_kpi("Absent hours", scales::comma(qs("Absent calendar periods")),
             sprintf("of %s expected; recorded, not filled", scales::comma(qs("Expected calendar periods")))),
      rw_kpi("Outlier hours", scales::comma(qs("cnt IQR outliers (flagged, kept)")),
             sprintf("above %s rentals (IQR rule); flagged, kept", qs("cnt IQR upper bound")))),
    rw_card(title = "Cleaning log", subtitle = "Every rule applied by R/01_clean.R and how many rows it touched",
            DTOutput("dq_log")),
    div(style = "height:16px"),
    rw_card(title = "Data dictionary", subtitle = "Fields of the cleaned hourly dataset (05_Cleaned_Dataset.csv)",
            right = div(downloadButton("dl_clean", "Cleaned CSV", class = "btn-rw-ghost"), " ",
                        downloadButton("dl_dict", "Dictionary", class = "btn-rw-ghost")),
            DTOutput("dq_dict"))
  )
}

# ---- 03 Explore --------------------------------------------------------------
page_explore <- function() {
  tagList(
    rw_page_head("03", "Explore",
                 "Filter the cleaned data; every chart and the statistics table update together."),
    rw_card(div(class = "rw-filters",
      selectInput("ex_year", "Year", LEVELS$year, LEVELS$year, multiple = TRUE),
      selectInput("ex_season", "Season", LEVELS$season, LEVELS$season, multiple = TRUE),
      selectInput("ex_weather", "Weather", LEVELS$weather, LEVELS$weather, multiple = TRUE),
      radioButtons("ex_daytype", "Day type", c("All", "Working day", "Weekend / holiday"), inline = TRUE),
      actionButton("ex_reset", "Reset", class = "btn-rw-ghost")),
      div(style = "margin-top:10px", uiOutput("ex_count"))),
    div(style = "height:16px"),
    rw_grid(cols = "2",
      rw_card(title = "Distribution of hourly rentals", plotOutput("ex_hist", height = "260px")),
      rw_card(title = "Mean daily rentals by weather", plotOutput("ex_weather_plot", height = "260px")),
      rw_card(title = "Temperature vs daily rentals (LOESS)", plotOutput("ex_temp", height = "260px")),
      rw_card(title = "Mean rentals by hour of day", plotOutput("ex_profile", height = "260px"))),
    rw_card(title = "Descriptive statistics for the current filter", uiOutput("ex_stats"))
  )
}

# ---- 04 Hypothesis tests -----------------------------------------------------
test_card <- function(id, title, plot_id, extra = NULL) {
  t <- test_r(id)
  rw_card(title = title, subtitle = t$method,
          right = span(class = paste("rw-badge", if (t$decision == "Reject H0") "green" else "orange"), t$decision),
          rw_hyp(t$h0, t$h1),
          div(class = "rw-stat-row",
              rw_stat(sprintf("%.2f", t$statistic), t$statistic_name),
              rw_stat(t$df, "df"),
              rw_stat(t$p_display, "p-value"),
              rw_stat(sprintf("%.3f", t$effect_value), t$effect_name),
              rw_stat(t$effect_label, "effect size")),
          if (!is.null(plot_id)) plotOutput(plot_id, height = "250px"),
          extra,
          rw_note(tags$b("In plain words: "), t$interpretation))
}

page_tests <- function() {
  a_ass <- TB$inference_assumptions
  tagList(
    rw_page_head("04", "Hypothesis tests",
                 "Q1: do mean daily rentals differ across weather conditions? Plus day type and seasonality of high-demand days.",
                 badge = "α = 0.05"),
    test_card("anova_weather", "One-way ANOVA: daily rentals by weather", "ts_box_weather",
      extra = tagList(
        rw_grid(cols = "2",
          div(h4(class = "rw-card-title", style = "font-size:13px", "Assumption checks"),
              rw_table(dplyr::filter(a_ass, test == "anova_weather") |>
                         dplyr::transmute(Check = check, Method = method, `p` = p_display, Result = result))),
          div(h4(class = "rw-card-title", style = "font-size:13px", "Tukey HSD pairwise comparisons"),
              rw_table(TB$inference_tukey_weather |>
                         dplyr::transmute(Comparison = comparison, Difference = diff,
                                          `95% CI` = paste0(scales::comma(ci_low), " to ", scales::comma(ci_high)),
                                          `p adj` = p_display)))))),
    div(style = "height:16px"),
    rw_grid(cols = "2",
      test_card("ttest_workingday", "Welch t-test: working days vs weekends", "ts_box_wd",
        extra = rw_table(dplyr::filter(a_ass, test == "ttest_workingday") |>
                           dplyr::transmute(Check = check, `p` = p_display, Result = result))),
      test_card("chisq_highdemand_season", "Chi-square: high-demand days x season", NULL,
        extra = tagList(
          rw_table(TB$inference_chisq_table |>
                     dplyr::transmute(Season = season, `High (obs)` = observed_high, `High (exp)` = expected_high,
                                      `Normal (obs)` = observed_normal, `Normal (exp)` = expected_normal,
                                      `% high` = pct_high)),
          p(class = "rw-card-sub", style = "margin-top:6px",
            dplyr::filter(a_ass, test == "chisq_highdemand_season")$result |> (\(x) paste("Expected counts >= 5:", x))())))),
    rw_note(colour = "orange", tags$b("Limitation: "),
            TB$inference_limitations$note[TB$inference_limitations$limitation == "Autocorrelation"], " ",
            TB$inference_limitations$note[TB$inference_limitations$limitation == "Observational data"])
  )
}

# ---- 05 Regression -----------------------------------------------------------
page_regression <- function() {
  rng <- reg_bundle$ranges
  r <- function(v, s) rng[[s]][rng$variable == v]
  tagList(
    rw_page_head("05", "Regression",
                 "Q2: which factors explain daily rental volume, and by how much? Fitted on 80% of days, tested on the other 20%."),
    rw_card(div(class = "rw-seg",
                radioButtons("reg_model", NULL, stats::setNames(names(reg_label), reg_label),
                             selected = final_reg, inline = TRUE)),
            div(class = "rw-equation", withMathJax(uiOutput("reg_eq")))),
    div(style = "height:16px"),
    uiOutput("reg_kpis"),
    rw_grid(cols = "2-1",
      rw_card(title = "Coefficients (95% CI) and multicollinearity",
              subtitle = "Estimate = change in rentals/day per unit, or vs the reference group (Clear, Winter, non-working day, 2011)",
              uiOutput("reg_coef")),
      rw_card(title = "What-if prediction", subtitle = "Uses predict() on the saved model, with a 95% prediction interval",
              sliderInput("wi_temp", "Temperature (°C)", floor(r("temp_c", "min")), ceiling(r("temp_c", "max")),
                          round(r("temp_c", "median")), step = 0.5),
              sliderInput("wi_hum", "Humidity (%)", floor(r("humidity", "min")), ceiling(r("humidity", "max")),
                          round(r("humidity", "median"))),
              sliderInput("wi_wind", "Wind speed (km/h)", floor(r("windspeed_kmh", "min")),
                          ceiling(r("windspeed_kmh", "max")), round(r("windspeed_kmh", "median"))),
              rw_grid(cols = "2",
                selectInput("wi_weather", "Weather", LEVELS$weather),
                selectInput("wi_season", "Season", LEVELS$season, "Summer"),
                selectInput("wi_wd", "Working day", c("Yes", "No")),
                selectInput("wi_year", "Year", LEVELS$year, "2012")),
              uiOutput("wi_result"))),
    rw_card(title = "Residual diagnostics", subtitle = "Training days; the four classic lm() diagnostic plots",
            rw_grid(cols = "2",
                    plotOutput("reg_d1", height = "230px"), plotOutput("reg_d2", height = "230px"),
                    plotOutput("reg_d3", height = "230px"), plotOutput("reg_d4", height = "230px")),
            rw_note(colour = "blue", fnd(TB$regression_findings, "diagnostics"))),
    rw_note(colour = "orange", tags$b("Correlation is not causation. "), fnd(TB$regression_findings, "causation"),
            " ", fnd(TB$regression_findings, "atemp"))
  )
}

# ---- 06 Classification -------------------------------------------------------
page_classification <- function() {
  bal <- TB$classification_class_balance
  tagList(
    rw_page_head("06", "Classification",
                 "Q3: can we predict which hours will be high-demand? Logistic regression, glm(family = binomial)."),
    rw_grid(cols = "3",
      rw_kpi("Target", sprintf("cnt > %s", scales::comma(cls_s("cutoff_cnt"))),
             "75th percentile of TRAINING hours only", small = TRUE),
      rw_kpi("Split", sprintf("%s / %s", scales::comma(cls_s("train_hours")), scales::comma(cls_s("test_hours"))),
             "70/30 train/test, stratified, seed 2026", small = TRUE),
      rw_kpi("Class balance", sprintf("%.1f%% / %.1f%%", bal$pct_high[bal$set == "train"], bal$pct_high[bal$set == "test"]),
             "high-demand share in train / test", small = TRUE)),
    rw_grid(cols = "2",
      rw_card(title = "Decision threshold",
              subtitle = sprintf("Probability above which an hour is flagged. F1-optimal on training data: %.2f",
                                 cls_s("f1_threshold")),
              sliderInput("cls_thr", NULL, 0.01, 0.99, 0.50, step = 0.01, width = "100%"),
              uiOutput("cls_cm")),
      rw_card(title = "ROC curve (test hours)",
              subtitle = sprintf("AUC %.3f (95%% CI %.3f-%.3f); orange dot = current threshold",
                                 cls_s("auc"), cls_s("auc_ci_low"), cls_s("auc_ci_high")),
              plotOutput("cls_roc", height = "320px"))),
    rw_grid(cols = "1-2",
      rw_card(title = "Compared with a baseline",
              rw_table(TB$classification_evaluation |>
                         dplyr::transmute(Model = model, Threshold = threshold_rule, Accuracy = accuracy,
                                          Precision = ifelse(is.na(precision), "undefined", sprintf("%.3f", precision)),
                                          Recall = recall,
                                          F1 = ifelse(is.na(f1), "undefined", sprintf("%.3f", f1)))),
              rw_note(colour = "orange", fnd(TB$classification_findings, "baseline"))),
      rw_card(title = "Odds ratios (95% CI)", subtitle = "Effect on the odds that an hour is high-demand, other factors held constant",
              plotOutput("cls_or", height = "360px"),
              rw_note(fnd(TB$classification_findings, "odds_ratios"), " ",
                      fnd(TB$classification_findings, "causation")))),
    rw_note(colour = "blue", tags$b("Sensitivity check: "), fnd(TB$classification_findings, "sensitivity"))
  )
}

# ---- 07 ANCOVA ---------------------------------------------------------------
page_ancova <- function() {
  des <- TB$ancova_design
  tagList(
    rw_page_head("07", "ANCOVA",
                 "Once temperature is accounted for, do mean daily rentals still differ by weather?",
                 badge = "Observational, not randomized", badge_class = "orange"),
    rw_grid(cols = "4",
      rw_kpi("Outcome", "cnt", "rentals per day", small = TRUE),
      rw_kpi("Group factor", "weather", paste(sprintf("%s n=%d", des$weather, des$days), collapse = " · "), small = TRUE),
      rw_kpi("Covariate", "temp_c", "air temperature (°C)", small = TRUE),
      rw_kpi("Sums of squares", "Type III", "car::Anova, sum-to-zero contrasts", small = TRUE)),
    rw_grid(cols = "2",
      rw_card(title = "Rentals vs temperature by weather", subtitle = "Parallel lines = ANCOVA fit with one common slope",
              plotOutput("anc_scatter", height = "300px")),
      rw_card(title = "Raw vs temperature-adjusted means", subtitle = "Adjusted (emmeans) at the overall mean temperature",
              plotOutput("anc_means", height = "300px"))),
    rw_grid(cols = "2",
      rw_card(title = "ANCOVA table (type III)",
              rw_table(TB$ancova_table |> dplyr::transmute(Term = term, `Sum Sq` = sum_sq, df, F = f,
                                                           p = p_display, `Partial η²` = partial_eta2)),
              rw_table(TB$ancova_pairwise |> dplyr::transmute(`Adjusted comparison` = comparison,
                                                              Difference = difference, `p (Tukey)` = p_display)),
              rw_note(fnd(TB$ancova_findings, "ancova"), " ", fnd(TB$ancova_findings, "adjusted_means"))),
      rw_card(title = "Assumption checks",
              rw_table(TB$ancova_assumptions |> dplyr::transmute(Check = check, p = p_display, Result = result)),
              rw_note(colour = "orange", fnd(TB$ancova_findings, "assumptions")))),
    rw_card(title = "Supplement: factorial ANOVA, weather x day type",
            rw_grid(cols = "2",
                    div(rw_table(TB$ancova_factorial_table |> dplyr::transmute(Term = term, df, F = f, p = p_display,
                                                                               `Partial η²` = partial_eta2)),
                        rw_note(fnd(TB$ancova_findings, "factorial"))),
                    plotOutput("anc_int", height = "280px"))),
    rw_note(colour = "orange", tags$b("Design note: "), fnd(TB$ancova_findings, "design"))
  )
}

# ---- 08 Forecast -------------------------------------------------------------
page_forecast <- function() {
  acc <- TB$ts_holdout_accuracy
  tagList(
    rw_page_head("08", "Forecast",
                 "Q4: what daily demand should we expect over the next 8 weeks?",
                 badge = "Illustrative: data end 31 Dec 2012", badge_class = "orange"),
    rw_card(title = "Daily rentals forecast",
            subtitle = sprintf("%s refit on all 731 days; bands = 80%% and 95%% prediction intervals (lower bounds floored at 0)",
                               best_ts$description),
            right = div(class = "rw-seg", radioButtons("fc_h", NULL, c("14 days" = 14, "28 days" = 28, "56 days" = 56),
                                                       selected = 56, inline = TRUE)),
            plotOutput("fc_plot", height = "320px"), uiOutput("fc_summary")),
    div(style = "height:16px"),
    rw_grid(cols = "2",
      rw_card(title = "STL decomposition (weekly period)", plotOutput("fc_stl", height = "360px"),
              p(class = "rw-card-sub", fnd(TB$ts_findings, "decomposition"))),
      rw_card(title = "Holdout test: last 56 days of 2012",
              subtitle = "Trained on 2011-01-01 to 2012-11-05, tested on 2012-11-06 to 2012-12-31; best model by MAPE highlighted",
              rw_table(acc |> dplyr::transmute(Model = paste0(description, ifelse(best, "  ★", "")),
                                               MAE = mae, RMSE = rmse, `MAPE %` = mape, `MdAPE %` = mdape,
                                               `95% cover %` = coverage_95), highlight = acc$best),
              rw_note(fnd(TB$ts_findings, "holdout")),
              rw_note(colour = "blue", fnd(TB$ts_findings, "residuals"), " ", fnd(TB$ts_findings, "baseline_note")))),
    rw_note(colour = "orange", tags$b("Uncertainty: "), fnd(TB$ts_findings, "uncertainty"))
  )
}

# ---- 09 Recommendations ------------------------------------------------------
page_recs <- function() {
  recs <- TB$recommendations
  page_of <- function(txt) sprintf("p%s", substr(txt, 1, 2))
  tagList(
    rw_page_head("09", "Recommendations",
                 "What the operator should do, who owns it, when, and the evidence behind it."),
    rw_grid(cols = "2", lapply(seq_len(nrow(recs)), function(i) {
      rw_card(div(class = "rw-finding-num", i),
              h3(class = "rw-card-title", recs$title[i]),
              p(style = "margin:6px 0 0; line-height:1.55", recs$action[i]),
              div(class = "rw-rec-meta",
                  span(class = "k", "Owner"), span(recs$owner[i]),
                  span(class = "k", "When"), span(recs$when[i]),
                  span(class = "k", "Evidence"), span(recs$evidence[i]),
                  span(class = "k", "See"), span(page_link(recs$evidence_page[i], page_of(recs$evidence_page[i])))))
    })),
    rw_grid(cols = "3",
      rw_card(title = "Limitations",
              tags$ul(class = "rw-list", lapply(seq_len(nrow(TB$limitations)), function(i)
                tags$li(tags$b(TB$limitations$limitation[i], ": "), TB$limitations$detail[i])))),
      rw_card(title = "Ethics & privacy",
              tags$ul(class = "rw-list",
                tags$li("The data are public, aggregated counts per hour/day: no rider names, IDs, trips or locations."),
                tags$li("Licensed CC BY 4.0; the source is credited on screen 02 and in the report."),
                tags$li("Dashboard access is behind a login; passwords are hashed in an encrypted database and kept out of code and Git."),
                tags$li("Results are associations from observational data and must not be presented as causes."),
                tags$li("Using these forecasts to cut service in lower-demand areas could affect equity of access; decisions should consider coverage, not only demand."))),
      rw_card(title = "Run it yourself",
              tags$pre(class = "rw-code",
                       paste('renv::restore()',
                             'source("04_Analysis_Pipeline.R")',
                             '# copy .Renviron.example to .Renviron, edit, restart R',
                             'source("dashboard/setup_credentials.R")',
                             'shiny::runApp("dashboard")',
                             'rmarkdown::render("reports/01_Project_Report.Rmd",',
                             '  output_file = "02_Project_Report.html")', sep = "\n"))))
  )
}

# =============================================================================
# 5. Layout: navy sidebar + hidden navset that the sidebar switches
# =============================================================================
pages <- list(
  c("01", "Executive overview", "p01"), c("02", "Data & quality", "p02"), c("03", "Explore", "p03"),
  c("04", "Hypothesis tests", "p04"), c("05", "Regression", "p05"), c("06", "Classification", "p06"),
  c("07", "ANCOVA", "p07"), c("08", "Forecast", "p08"), c("09", "Recommendations", "p09"))

rw_theme <- bs_theme(version = 5, bg = "#F4F6F9", fg = "#14213D", primary = "#1F4FD1",
                     base_font = font_google("Inter", local = FALSE), "border-radius" = "8px")

main_ui <- page(
  theme = rw_theme, title = "RideWise | Demand Intelligence",
  tags$head(tags$link(rel = "stylesheet", href = "styles.css"),
            tags$link(rel = "icon", href = "logo.svg"),
            tags$script(src = "app.js")),
  withMathJax(),
  div(class = "rw-shell",
      tags$aside(class = "rw-sidebar",
        div(class = "rw-brand", tags$img(src = "logo.svg", alt = ""),
            div(div(class = "rw-brand-name", "RideWise"), div(class = "rw-brand-sub", "Demand Intelligence"))),
        div(class = "rw-nav-label", "Dashboard"),
        lapply(seq_along(pages), function(i) nav_item(pages[[i]][1], pages[[i]][2], pages[[i]][3], active = i == 1)),
        div(class = "rw-user", uiOutput("user_box"),
            actionButton("logout", "Log out", class = "rw-logout", icon = icon("right-from-bracket")))),
      tags$main(class = "rw-main",
        navset_hidden(id = "page",
          nav_panel_hidden("p01", page_overview()), nav_panel_hidden("p02", page_data()),
          nav_panel_hidden("p03", page_explore()), nav_panel_hidden("p04", page_tests()),
          nav_panel_hidden("p05", page_regression()), nav_panel_hidden("p06", page_classification()),
          nav_panel_hidden("p07", page_ancova()), nav_panel_hidden("p08", page_forecast()),
          nav_panel_hidden("p09", page_recs()))))
)

# Login page (shinymanager), styled like the rest of the app.
ui <- secure_app(
  main_ui,
  enable_admin = FALSE, language = "en", fab_position = "none",
  head_auth = tagList(tags$link(rel = "stylesheet", href = "styles.css"),
                      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
                      tags$link(rel = "stylesheet",
                                href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap"),
                      tags$title("Sign in | RideWise"),
                      tags$style("html, body { background: #0E1A2B !important; }")),
  background = "#0E1A2B",
  tags_top = div(class = "rw-login-brand", tags$img(src = "logo.svg", alt = ""),
                 h2("Sign in to RideWise"), p("Bike-share demand intelligence")),
  tags_bottom = div(class = "rw-login-foot", "Authorised staff only. Credentials are stored encrypted.")
)

# =============================================================================
# 6. Server
# =============================================================================
server <- function(input, output, session) {

  # ---- Login ------------------------------------------------------------------
  res_auth <- secure_server(check_credentials = check_credentials(db_path, passphrase = passphrase))

  output$user_box <- renderUI({
    nm <- if (!is.null(res_auth$name)) res_auth$name else res_auth$user
    initials <- toupper(paste(substr(strsplit(nm, " ")[[1]], 1, 1), collapse = ""))
    div(class = "rw-user-row", div(class = "rw-avatar", substr(initials, 1, 2)),
        div(div(class = "rw-user-name", nm), div(class = "rw-user-role", res_auth$role)))
  })

  # Log out: leave the app (this ends the Shiny session) and show the
  # signed-out page. shinymanager clears the token for every new session, so
  # "Sign in again" always shows the login form.
  observeEvent(input$logout, {
    session$sendCustomMessage("rw-redirect", "signed_out.html")
    session$close()
  })

  observeEvent(input$nav, nav_select("page", input$nav))

  # ---- 01 Overview chart ---------------------------------------------------------
  output$ov_trend <- renderPlot(res = 100, {
    tr <- TB$eda_daily_trend; fc <- TB$ts_forecast
    ggplot() +
      geom_ribbon(data = fc, aes(date, ymin = lo95_floor0, ymax = hi95), fill = "#D6DEF7") +
      geom_ribbon(data = fc, aes(date, ymin = lo80_floor0, ymax = hi80), fill = "#A9BAF0") +
      geom_line(data = tr, aes(date, cnt, colour = "Daily rentals"), linewidth = 0.3, alpha = 0.7) +
      geom_line(data = tr, aes(date, ma7, colour = "7-day average"), linewidth = 0.9, na.rm = TRUE) +
      geom_line(data = fc, aes(date, forecast, colour = "Forecast"), linewidth = 0.9) +
      scale_colour_manual(values = c("Daily rentals" = "#9AA9C2", "7-day average" = RW_COLS$blue,
                                     "Forecast" = RW_COLS$orange)) +
      scale_x_date(date_breaks = "3 months", date_labels = "%b %Y") +
      scale_y_continuous(labels = scales::comma) +
      labs(x = NULL, y = "Rentals per day", colour = NULL) + theme_ridewise()
  })

  # ---- 02 Data & quality tables -------------------------------------------------
  output$dq_log <- renderDT(datatable(
    TB$cleaning_log, rownames = FALSE, options = list(dom = "t", pageLength = 50, scrollX = TRUE)))
  output$dq_dict <- renderDT(datatable(
    dictionary, rownames = FALSE, options = list(dom = "tp", pageLength = 8, scrollX = TRUE)))
  output$dl_clean <- downloadHandler("05_Cleaned_Dataset.csv", function(file) file.copy(PATHS$clean_hour, file))
  output$dl_dict  <- downloadHandler("06_Data_Dictionary.csv", function(file) file.copy(PATHS$dictionary, file))

  # ---- 03 Explore ---------------------------------------------------------------
  observeEvent(input$ex_reset, {
    updateSelectInput(session, "ex_year", selected = LEVELS$year)
    updateSelectInput(session, "ex_season", selected = LEVELS$season)
    updateSelectInput(session, "ex_weather", selected = LEVELS$weather)
    updateRadioButtons(session, "ex_daytype", selected = "All")
  })
  filt <- function(df) {
    wd <- switch(input$ex_daytype %||% "All", "All" = c("Yes", "No"), "Working day" = "Yes",
                 "Weekend / holiday" = "No")
    dplyr::filter(df, year %in% input$ex_year, season %in% input$ex_season,
                  weather %in% input$ex_weather, workingday %in% wd)
  }
  ex_hour <- reactive(filt(hour))
  ex_day  <- reactive(filt(day))
  need_rows <- function(df) validate(need(nrow(df) > 0, "No data match these filters."))

  output$ex_count <- renderUI({
    span(class = "rw-badge", sprintf("%s of %s hours · %s of %s days match",
                                     scales::comma(nrow(ex_hour())), scales::comma(nrow(hour)),
                                     nrow(ex_day()), nrow(day)))
  })
  output$ex_hist <- renderPlot(res = 100, {
    d <- ex_hour(); need_rows(d)
    ggplot(d, aes(cnt)) + geom_histogram(binwidth = 25, boundary = 0, fill = RW_COLS$blue, colour = "white", linewidth = 0.2) +
      geom_vline(xintercept = stats::median(d$cnt), colour = RW_COLS$orange, linetype = "dashed") +
      scale_y_continuous(labels = scales::comma) +
      labs(x = "Rentals per hour", y = "Hours", subtitle = sprintf("Median %s (dashed)", scales::comma(stats::median(d$cnt)))) +
      theme_ridewise()
  })
  output$ex_weather_plot <- renderPlot(res = 100, {
    d <- ex_day(); need_rows(d)
    s <- d |> dplyr::group_by(weather) |> dplyr::summarise(m = mean(cnt), n = dplyr::n(), .groups = "drop")
    ggplot(s, aes(weather, m)) + geom_col(fill = RW_COLS$blue, width = 0.6) +
      geom_text(aes(label = paste0(scales::comma(round(m)), " (n=", n, ")")), vjust = -0.4, size = 3.3) +
      scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "Mean rentals per day") + theme_ridewise()
  })
  output$ex_temp <- renderPlot(res = 100, {
    d <- ex_day(); need_rows(d)
    p <- ggplot(d, aes(temp_c, cnt)) + geom_point(colour = RW_COLS$blue, alpha = 0.45, size = 1.4)
    if (nrow(d) >= 10) p <- p + geom_smooth(method = "loess", formula = y ~ x, colour = RW_COLS$orange,
                                            fill = RW_COLS$orange, alpha = 0.15)
    p + scale_y_continuous(labels = scales::comma) + labs(x = "Air temperature (°C)", y = "Rentals per day") +
      theme_ridewise()
  })
  output$ex_profile <- renderPlot(res = 100, {
    d <- ex_hour(); need_rows(d)
    s <- d |> dplyr::group_by(workingday, hr) |> dplyr::summarise(m = mean(cnt), .groups = "drop") |>
      dplyr::mutate(type = ifelse(workingday == "Yes", "Working day", "Weekend / holiday"))
    ggplot(s, aes(hr, m, colour = type)) + geom_line(linewidth = 1) +
      scale_colour_manual(values = c("Working day" = RW_COLS$blue, "Weekend / holiday" = RW_COLS$orange)) +
      scale_x_continuous(breaks = seq(0, 23, 3)) +
      labs(x = "Hour of day", y = "Mean rentals per hour", colour = NULL) + theme_ridewise()
  })
  output$ex_stats <- renderUI({
    h <- ex_hour(); d <- ex_day()
    validate(need(nrow(d) > 0, "No data match these filters."))
    desc <- function(x, name) tibble::tibble(Variable = name, n = sum(!is.na(x)), Mean = mean(x, na.rm = TRUE),
      SD = stats::sd(x, na.rm = TRUE), Median = stats::median(x, na.rm = TRUE), Min = min(x, na.rm = TRUE),
      Max = max(x, na.rm = TRUE), Skew = skewness(x))
    rw_table(dplyr::bind_rows(desc(h$cnt, "Rentals per hour"), desc(d$cnt, "Rentals per day"),
                              desc(d$temp_c, "Temperature °C (daily)"), desc(d$humidity, "Humidity % (daily)"),
                              desc(d$windspeed_kmh, "Wind km/h (daily)")), digits = 2)
  })

  # ---- 04 Tests plots ------------------------------------------------------------
  box_plot <- function(df, x, xlab = NULL) {
    ggplot(df, aes({{ x }}, cnt)) +
      geom_boxplot(fill = RW_COLS$blue, alpha = 0.18, colour = RW_COLS$blue, outlier.colour = RW_COLS$orange, width = 0.5) +
      stat_summary(fun = mean, geom = "point", shape = 23, size = 2.6, fill = RW_COLS$orange, colour = "white") +
      scale_y_continuous(labels = scales::comma) + labs(x = xlab, y = "Rentals per day") + theme_ridewise()
  }
  output$ts_box_weather <- renderPlot(res = 100, box_plot(day, weather))
  output$ts_box_wd <- renderPlot(res = 100, box_plot(day, workingday, "Working day (No = weekend/holiday)"))

  # ---- 05 Regression -------------------------------------------------------------
  output$reg_eq <- renderUI({
    eq <- TB$regression_equations$equation_latex[TB$regression_equations$model == input$reg_model]
    withMathJax(HTML(paste0("$$", eq, "$$")))
  })
  output$reg_kpis <- renderUI({
    m <- TB$regression_metrics[TB$regression_metrics$model == input$reg_model, ]
    rw_grid(cols = "5",
      rw_kpi("R² (train)", sprintf("%.3f", m$r2), "share of variation explained", small = TRUE),
      rw_kpi("Adjusted R²", sprintf("%.3f", m$adj_r2), sprintf("%d predictors", m$predictors), small = TRUE),
      rw_kpi("Test RMSE", scales::comma(m$test_rmse), "rentals/day, unseen days", small = TRUE),
      rw_kpi("Test MAE", scales::comma(m$test_mae), "rentals/day, unseen days", small = TRUE),
      rw_kpi("Test R²", sprintf("%.3f", m$test_r2), sprintf("%d test days", m$n_test), small = TRUE))
  })
  output$reg_coef <- renderUI({
    cf <- TB$regression_coefficients[TB$regression_coefficients$model == input$reg_model, ]
    vf <- TB$regression_vif[TB$regression_vif$model == input$reg_model, ]
    tagList(
      rw_table(cf |> dplyr::transmute(Term = term, Estimate = estimate,
                                      `95% CI` = paste0(scales::comma(conf.low, accuracy = 0.01), " to ",
                                                        scales::comma(conf.high, accuracy = 0.01)),
                                      t = statistic, p = p_display), digits = 2),
      if (nrow(vf) > 0) tagList(h4(class = "rw-card-title", style = "font-size:13px;margin-top:14px", "VIF"),
                                rw_table(vf |> dplyr::transmute(Term = term, `VIF (comparable)` = vif_comparable,
                                                                Flag = flag, Note = note), digits = 2))
      else p(class = "rw-card-sub", style = "margin-top:10px", "VIF is not defined for a model with one predictor."),
      p(class = "rw-card-sub", style = "margin-top:10px",
        sprintf("Why atemp_c is excluded: %s", TB$regression_vif |>
                  dplyr::filter(model == "check_with_atemp", term %in% c("temp_c", "atemp_c")) |>
                  (\(v) paste0(v$term, " VIF ", v$vif_comparable, collapse = ", "))())))
  })
  output$wi_result <- renderUI({
    nd <- tibble::tibble(temp_c = input$wi_temp, humidity = input$wi_hum, windspeed_kmh = input$wi_wind,
                         weather = input$wi_weather, season = input$wi_season, workingday = input$wi_wd,
                         year = input$wi_year)
    pr <- predict_rentals(reg_bundle, nd, model = input$reg_model)
    div(class = "rw-whatif-result",
        div(class = "rw-kpi-label", sprintf("Predicted rentals (%s model)", input$reg_model)),
        div(class = "v", scales::comma(round(pr$fit))),
        div(class = "rw-kpi-sub", sprintf("95%% prediction interval: %s to %s", scales::comma(round(pr$lwr_floor0)),
                                          scales::comma(round(pr$upr)))),
        if (input$reg_model == "simple") div(class = "rw-kpi-sub", "Simple model: only temperature is used."))
  })
  dd <- reactive(TB$regression_diagnostics_data[TB$regression_diagnostics_data$model == input$reg_model, ])
  diag_theme <- function(p, title) p + labs(title = title) + theme_ridewise(9) +
    theme(plot.title = element_text(size = 10))
  output$reg_d1 <- renderPlot(res = 100, diag_theme(ggplot(dd(), aes(.fitted, .resid)) +
    geom_hline(yintercept = 0, colour = RW_COLS$muted) + geom_point(colour = RW_COLS$blue, alpha = 0.4, size = 1) +
    geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = RW_COLS$orange) +
    labs(x = "Fitted values", y = "Residuals"), "Residuals vs fitted"))
  output$reg_d2 <- renderPlot(res = 100, diag_theme(ggplot(dd(), aes(theoretical_q, .std.resid)) +
    geom_abline(colour = RW_COLS$orange, linetype = "dashed") + geom_point(colour = RW_COLS$blue, alpha = 0.4, size = 1) +
    labs(x = "Theoretical quantiles", y = "Standardised residuals"), "Normal Q-Q"))
  output$reg_d3 <- renderPlot(res = 100, diag_theme(ggplot(dd(), aes(.fitted, sqrt_abs_std_resid)) +
    geom_point(colour = RW_COLS$blue, alpha = 0.4, size = 1) +
    geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = RW_COLS$orange) +
    labs(x = "Fitted values", y = "√|standardised residuals|"), "Scale-location"))
  output$reg_d4 <- renderPlot(res = 100, diag_theme(ggplot(dd(), aes(.hat, .std.resid)) +
    geom_hline(yintercept = 0, colour = RW_COLS$muted) +
    geom_point(aes(colour = .cooksd > 4 / nrow(dd())), alpha = 0.5, size = 1) +
    scale_colour_manual(values = c(`FALSE` = RW_COLS$blue, `TRUE` = RW_COLS$orange),
                        labels = c(`FALSE` = "Cook's D ≤ 4/n", `TRUE` = "Cook's D > 4/n")) +
    labs(x = "Leverage", y = "Standardised residuals", colour = NULL), "Residuals vs leverage"))

  # ---- 06 Classification ---------------------------------------------------------
  thr_row <- reactive({
    tm <- TB$classification_threshold_metrics
    tm[which.min(abs(tm$threshold - input$cls_thr)), ]
  })
  output$cls_cm <- renderUI({
    m <- thr_row()
    cell <- function(n, lab, good) div(style = sprintf(
      "background:%s;color:#fff;border-radius:8px;padding:12px;text-align:center",
      if (good) RW_COLS$blue else RW_COLS$orange),
      div(style = "font-size:22px;font-weight:700", scales::comma(n)), div(style = "font-size:11.5px", lab))
    na_txt <- function(x) if (is.na(x)) "undefined" else sprintf("%.3f", x)
    tagList(
      div(style = "display:grid;grid-template-columns:90px 1fr 1fr;gap:8px;align-items:center;font-size:12px",
          span(), span(class = "rw-kpi-label", style = "text-align:center", "Predicted high"),
          span(class = "rw-kpi-label", style = "text-align:center", "Predicted normal"),
          span(class = "rw-kpi-label", "Actual high"), cell(m$tp, "true positive", TRUE), cell(m$fn, "missed peak", FALSE),
          span(class = "rw-kpi-label", "Actual normal"), cell(m$fp, "false alarm", FALSE), cell(m$tn, "true negative", TRUE)),
      div(class = "rw-stat-row", style = "margin-top:14px",
          rw_stat(sprintf("%.3f", m$accuracy), "Accuracy"), rw_stat(na_txt(m$precision), "Precision"),
          rw_stat(na_txt(m$recall), "Recall"), rw_stat(na_txt(m$f1), "F1"),
          rw_stat(sprintf("%.3f", m$specificity), "Specificity")))
  })
  output$cls_roc <- renderPlot(res = 100, {
    m <- thr_row()
    ggplot(TB$classification_roc_points, aes(fpr, tpr)) +
      geom_abline(linetype = "dashed", colour = RW_COLS$muted) +
      geom_line(colour = RW_COLS$blue, linewidth = 1) +
      annotate("point", x = 1 - m$specificity, y = m$recall, colour = RW_COLS$orange, size = 4) +
      annotate("text", x = 1 - m$specificity, y = m$recall, hjust = -0.2, vjust = 1.5,
               label = sprintf("threshold %.2f", m$threshold), colour = RW_COLS$orange, size = 3.4) +
      coord_equal() + labs(x = "False positive rate", y = "True positive rate (recall)") + theme_ridewise()
  })
  output$cls_or <- renderPlot(res = 100, {
    or <- TB$classification_odds_ratios |>
      dplyr::mutate(label = term |> sub("^hour_block", "Hour: ", x = _) |> sub("^season", "Season: ", x = _) |>
                      sub("^weather", "Weather: ", x = _) |> sub("^year", "Year: ", x = _) |>
                      sub("^workingdayYes", "Working day", x = _) |> sub("^temp_c$", "Temperature (+1 °C)", x = _) |>
                      sub("^humidity$", "Humidity (+1 %)", x = _),
                    label = stats::reorder(label, odds_ratio))
    ggplot(or, aes(odds_ratio, label, colour = significant)) +
      geom_vline(xintercept = 1, colour = RW_COLS$muted) +
      geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.25, orientation = "y") +
      geom_point(size = 2.2) +
      scale_x_log10(breaks = c(0.001, 0.01, 0.1, 0.5, 1, 2, 5, 10), labels = c("0.001", "0.01", "0.1", "0.5", "1", "2", "5", "10")) +
      scale_colour_manual(values = c(`TRUE` = RW_COLS$blue, `FALSE` = RW_COLS$orange),
                          labels = c(`TRUE` = "p < 0.05", `FALSE` = "not significant")) +
      labs(x = "Odds ratio (log scale); reference: Midday, non-working day, Clear, Winter, 2011", y = NULL, colour = NULL) +
      theme_ridewise()
  })

  # ---- 07 ANCOVA -----------------------------------------------------------------
  wcols <- c("Clear" = RW_COLS$blue, "Mist/Cloudy" = RW_COLS$navy, "Rain/Snow" = RW_COLS$orange)
  output$anc_scatter <- renderPlot(res = 100, {
    grid <- tidyr::expand_grid(temp_c = seq(min(day$temp_c), max(day$temp_c), length.out = 40),
                               weather = factor(LEVELS$weather, levels = LEVELS$weather))
    grid$fit <- stats::predict(anc_models$ancova, newdata = grid)
    ggplot(day, aes(temp_c, cnt, colour = weather)) + geom_point(alpha = 0.3, size = 1.2) +
      geom_line(data = grid, aes(y = fit), linewidth = 1.1) + scale_colour_manual(values = wcols) +
      scale_y_continuous(labels = scales::comma) + labs(x = "Air temperature (°C)", y = "Rentals per day", colour = NULL) +
      theme_ridewise()
  })
  output$anc_means <- renderPlot(res = 100, {
    a <- TB$ancova_adjusted_means
    long <- dplyr::bind_rows(dplyr::transmute(a, weather, type = "Raw", mean = raw_mean_cnt),
                             dplyr::transmute(a, weather, type = "Adjusted", mean = adjusted_mean)) |>
      dplyr::mutate(type = factor(type, levels = c("Raw", "Adjusted")),
                    weather = factor(weather, levels = LEVELS$weather))
    ggplot(long, aes(weather, mean, fill = type)) + geom_col(position = position_dodge(0.7), width = 0.65) +
      geom_text(aes(label = scales::comma(round(mean))), position = position_dodge(0.7), vjust = -0.4, size = 3.1) +
      scale_fill_manual(values = c("Raw" = "#9AA9C2", "Adjusted" = RW_COLS$blue)) +
      scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Mean rentals per day", fill = NULL) + theme_ridewise()
  })
  output$anc_int <- renderPlot(res = 100, {
    cm <- TB$ancova_factorial_cell_means |> dplyr::mutate(weather = factor(weather, levels = LEVELS$weather))
    ggplot(cm, aes(weather, mean_cnt, colour = workingday, group = workingday)) + geom_line(linewidth = 1) +
      geom_point(size = 2.4) +
      geom_errorbar(aes(ymin = mean_cnt - 1.96 * se, ymax = mean_cnt + 1.96 * se), width = 0.08) +
      scale_colour_manual(values = c("Yes" = RW_COLS$blue, "No" = RW_COLS$orange),
                          labels = c("Yes" = "Working day", "No" = "Weekend / holiday")) +
      scale_y_continuous(labels = scales::comma) + labs(x = NULL, y = "Mean rentals per day", colour = NULL) +
      theme_ridewise()
  })

  # ---- 08 Forecast ---------------------------------------------------------------
  fc_h <- reactive(dplyr::filter(TB$ts_forecast, day_ahead <= as.integer(input$fc_h)))
  output$fc_plot <- renderPlot(res = 100, {
    fc <- fc_h(); hist <- dplyr::filter(day, date > max(date) - 120)
    ggplot() +
      geom_ribbon(data = fc, aes(date, ymin = lo95_floor0, ymax = hi95, fill = "95% interval")) +
      geom_ribbon(data = fc, aes(date, ymin = lo80_floor0, ymax = hi80, fill = "80% interval")) +
      geom_line(data = hist, aes(date, cnt), colour = RW_COLS$navy, linewidth = 0.4) +
      geom_line(data = fc, aes(date, forecast), colour = RW_COLS$blue, linewidth = 1) +
      scale_fill_manual(values = c("95% interval" = "#D6DEF7", "80% interval" = "#A9BAF0")) +
      scale_y_continuous(labels = scales::comma) + labs(x = NULL, y = "Rentals per day", fill = NULL) + theme_ridewise()
  })
  output$fc_summary <- renderUI({
    fc <- fc_h()
    div(class = "rw-stat-row", style = "margin-top:10px",
        rw_stat(scales::comma(round(mean(fc$forecast))), sprintf("mean forecast, next %d days", nrow(fc))),
        rw_stat(scales::comma(round(sum(fc$forecast))), "total rentals expected"),
        rw_stat(sprintf("%s-%s", scales::comma(round(fc$lo80_floor0[nrow(fc)])), scales::comma(round(fc$hi80[nrow(fc)]))),
                sprintf("80%% interval on day %d", nrow(fc))))
  })
  output$fc_stl <- renderPlot(res = 100, {
    long <- TB$ts_stl_components |>
      tidyr::pivot_longer(observed:remainder, names_to = "component", values_to = "value") |>
      dplyr::mutate(component = factor(component, levels = c("observed", "trend", "seasonal", "remainder"),
                                       labels = c("Observed", "Trend", "Weekly seasonal", "Remainder")))
    ggplot(long, aes(date, value)) + geom_line(colour = RW_COLS$blue, linewidth = 0.35) +
      facet_wrap(~ component, ncol = 1, scales = "free_y") + scale_y_continuous(labels = scales::comma) +
      labs(x = NULL, y = NULL) + theme_ridewise(9) +
      theme(strip.text = element_text(face = "bold", hjust = 0))
  })
}

shinyApp(ui, server)
}
