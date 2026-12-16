# =============================================================================
# RideWise | reports/presentation/make_presentation.R
#
# Builds the defense slide deck (07_Presentation) from the saved outputs.
# Like the report and dashboard, every number on a slide is read from
# outputs/tables; nothing is typed by hand.
#
#   source("reports/presentation/make_presentation.R")
#   -> reports/presentation/07_Presentation.html  (16:9 slides)
#   -> reports/presentation/07_Presentation.pdf   (printed with headless Edge/Chrome,
#                                                  if one is installed)
# Slide order follows the defense order in the activity guide.
# =============================================================================

if (!exists("RW_SETUP_DONE")) source(here::here("R", "00_setup.R"))
library(htmltools)

tbl_files <- list.files(PATHS$tables, pattern = "\\.csv$", full.names = TRUE)
TB <- stats::setNames(lapply(tbl_files, readr::read_csv, show_col_types = FALSE),
                      tools::file_path_sans_ext(basename(tbl_files)))
kd   <- function(k) TB$kpi_overview$display[TB$kpi_overview$kpi == k]
qs   <- function(m, col = "hourly") TB$quality_summary[[col]][TB$quality_summary$metric == m]
fnd  <- function(tab, topic) tab$finding[tab$topic == topic]
tst  <- function(id) TB$inference_tests[TB$inference_tests$test == id, ]
cls  <- function(m) TB$classification_summary$value[TB$classification_summary$metric == m]
comma <- scales::comma
img  <- function(name, ...) tags$img(src = knitr::image_uri(file.path(PATHS$figures, paste0(name, ".png"))), ...)
final_reg <- readRDS(file.path(PATHS$models, "regression_models.rds"))$final_model
rm_f  <- TB$regression_metrics[TB$regression_metrics$model == final_reg, ]
rm_s  <- TB$regression_metrics[TB$regression_metrics$model == "simple", ]
ev    <- TB$classification_evaluation
best_ts <- TB$ts_holdout_accuracy[TB$ts_holdout_accuracy$best, ]
base_ts <- TB$ts_holdout_accuracy[TB$ts_holdout_accuracy$model == "seasonal_naive", ]
anc   <- TB$ancova_table
anc_w <- anc[anc$term == "weather", ]
adj   <- TB$ancova_adjusted_means

# ---- slide helpers -----------------------------------------------------------
n_slide <- 1   # slide 1 is the title slide
slide <- function(kicker, title, ..., class = "") {
  n_slide <<- n_slide + 1
  tags$section(class = paste("slide", class),
               div(class = "kicker", kicker), h1(title), div(class = "body", ...),
               div(class = "foot", span("RideWise · PC25 Final Project"), span(n_slide)))
}
kpi  <- function(v, l) div(class = "kpi", div(class = "v", v), div(class = "l", l))
note <- function(..., cls = "") div(class = paste("note", cls), ...)
mini_table <- function(df) {
  tags$table(class = "t", tags$thead(tags$tr(lapply(names(df), tags$th))),
             tags$tbody(lapply(seq_len(nrow(df)), function(i)
               tags$tr(lapply(df[i, ], function(x) tags$td(as.character(x)))))))
}

css <- "
@page { size: 13.333in 7.5in; margin: 0; }
* { box-sizing: border-box; }
body { margin: 0; font-family: 'Inter', 'Segoe UI', Arial, sans-serif; color: #14213D; background: #ccc; }
.slide { width: 13.333in; height: 7.5in; background: #F4F6F9; position: relative; padding: 0.45in 0.6in 0.5in;
         page-break-after: always; break-after: page; overflow: hidden; margin: 0 auto 12px; }
.kicker { color: #1F4FD1; font-weight: 700; font-size: 13px; letter-spacing: .08em; text-transform: uppercase; }
h1 { font-size: 30px; margin: 4px 0 14px; letter-spacing: -.01em; }
.body { font-size: 16px; line-height: 1.45; }
.foot { position: absolute; bottom: 0.2in; left: 0.6in; right: 0.6in; display: flex; justify-content: space-between;
        font-size: 11px; color: #5B6B82; border-top: 1px solid #E3E8EF; padding-top: 6px; }
.cols { display: grid; grid-template-columns: 1fr 1fr; gap: 22px; align-items: start; }
.cols.w { grid-template-columns: 1.35fr 1fr; }
.card { background: #fff; border: 1px solid #E3E8EF; border-radius: 10px; padding: 14px 16px; }
.card img, .fig { width: 100%; max-height: 4.75in; object-fit: contain; border-radius: 6px; }
.kpis { display: grid; grid-template-columns: repeat(4, 1fr); gap: 14px; margin-bottom: 16px; }
.kpi { background: #fff; border: 1px solid #E3E8EF; border-radius: 10px; padding: 12px 14px; }
.kpi .v { font-size: 26px; font-weight: 700; } .kpi .l { font-size: 12.5px; color: #5B6B82; }
.note { background: #EAF0FF; border-left: 4px solid #1F4FD1; border-radius: 6px; padding: 10px 12px; font-size: 14px; margin-top: 10px; }
.note.o { background: #FFF1EA; border-color: #C2410C; } .note.g { background: #E6F4F2; border-color: #0F766E; }
ul { margin: 6px 0; padding-left: 20px; } li { margin: 4px 0; }
.t { border-collapse: collapse; width: 100%; font-size: 13px; background: #fff; }
.t th { text-align: left; color: #5B6B82; font-weight: 600; border-bottom: 2px solid #E3E8EF; padding: 5px 6px; }
.t td { border-bottom: 1px solid #E3E8EF; padding: 5px 6px; }
.title { background: #0E1A2B; color: #fff; display: flex; flex-direction: column; justify-content: center; }
.title h1 { font-size: 46px; color: #fff; } .title .kicker { color: #8FA8FF; }
.title .foot { color: #9AA9C2; border-color: #26364F; }
.sub { font-size: 20px; color: #C9D3E4; max-width: 9in; }
.clip { height: 4.6in; overflow: hidden; border-radius: 8px; border: 1px solid #E3E8EF; }
.clip img { width: 100%; }
.small { font-size: 13.5px; }
"

slides <- list(
  # 1 Title
  tags$section(class = "slide title",
    div(class = "kicker", "PC25 R Language w/Lab · Final Project · 3.6-BSIT"),
    h1("RideWise: Bike-Share Demand Intelligence"),
    div(class = "sub", "How should the operator size the active fleet, schedule rebalancing crews and time maintenance so supply meets rental demand?"),
    p(style = "margin-top:28px;font-size:16px;color:#C9D3E4", "Firmalan, Johann Franz F. (Leader) · Suay, Joseph Miller · Empeno, Aj · Francisco, Angelo · Esgueraa, Chadimeyl"),
    p(style = "font-size:14px;color:#9AA9C2", "National Teachers College"),
    div(class = "foot", span("RideWise · PC25 Final Project"), span(1))),

  # 2 Problem and data
  slide("1 · Problem & data", "Four questions behind one operating decision",
    div(class = "cols w",
      div(mini_table(tibble::tibble(
            `#` = paste0("Q", 1:4),
            Question = c("Do mean daily rentals differ across weather conditions?",
                         "Which factors explain daily rental volume, and by how much?",
                         "Can we predict which hours will be high-demand?",
                         "What daily demand should we expect over the next 8 weeks?"),
            Method = c("ANOVA (+ ANCOVA)", "Linear regression", "Logistic regression", "Time-series forecast"))),
          note(tags$b("Decision: "), "fleet size by hour, crew timing before peaks, maintenance windows, 8-week planning range.")),
      div(class = "card",
          tags$b("UCI Bike Sharing Dataset"), " (Fanaee-T & Gama, 2013)",
          tags$ul(tags$li("Capital Bikeshare, Washington D.C., 2011–2012"),
                  tags$li(sprintf("%s hourly rows · %s daily rows", comma(qs("Rows (raw)")), comma(qs("Rows (raw)", "daily")))),
                  tags$li(sprintf("%s rentals in total, %s per day", kd("total_rentals"), kd("avg_per_day"))),
                  tags$li("Weather, temperature, humidity, wind, calendar"),
                  tags$li("License: CC BY 4.0")),
          note(cls = "o", tags$b("Dataset change: "), "[PREVIOUS DATASET] → this dataset. Reason: [REASON]")))),

  # 3 Cleaning
  slide("2 · Cleaning & quality", "Audited, documented, nothing fabricated",
    div(class = "kpis",
        kpi(comma(qs("Missing cells (raw)")), "missing cells in the raw files"),
        kpi(comma(qs("Duplicate rows")), "duplicate rows"),
        kpi(comma(qs("Absent calendar periods")), "absent hours: recorded, not filled"),
        kpi(comma(qs("cnt IQR outliers (flagged, kept)")), "outlier hours: flagged, kept")),
    div(class = "cols",
      div(class = "card", tags$b("Cleaning rules (R/01_clean.R)"),
          tags$ul(class = "small",
                  tags$li("Units: temp × 41 → °C, hum × 100 → %, wind × 67 → km/h"),
                  tags$li("Labelled factors: season, year, weekday, working day, weather"),
                  tags$li("Weather code 4 (heavy rain/snow) merged into Rain/Snow"),
                  tags$li("Windspeed 0 and humidity 0 → NA + flag; imputed later with the TRAINING median"),
                  tags$li("casual + registered = cnt → never used as predictors (leakage)"))),
      div(class = "card", tags$b("Reproducibility"),
          tags$ul(class = "small",
                  tags$li("Raw files never edited; one pipeline script runs R/01–08"),
                  tags$li("Train/test split before any learned preprocessing"),
                  tags$li("set.seed(2026), here::here() paths, renv.lock"),
                  tags$li("Every number shown is read from outputs/ (tables, models, figures)"),
                  tags$li("Data dictionary: field, type, unit, description, source, role, transformation"))))),

  # 4 EDA
  slide("3 · Exploratory analysis", "Demand follows commuters, temperature and growth",
    div(class = "cols",
      div(class = "card", img("eda_04_hourly_profile_workingday"),
          p(class = "small", TB$eda_findings$finding[4])),
      div(class = "card", img("eda_03_temp_vs_daily_loess"),
          p(class = "small", TB$eda_findings$finding[3])))),

  # 5 Inference
  slide("4 · Inferential result (Q1)", "Weather is associated with different daily demand",
    div(class = "cols w",
      div(class = "card", img("inf_01_box_weather")),
      div(div(class = "card",
              p(tags$b("H₀: "), tst("anova_weather")$h0), p(tags$b("H₁: "), tst("anova_weather")$h1),
              mini_table(tibble::tibble(Statistic = tst("anova_weather")$statistic_name,
                                        Value = round(tst("anova_weather")$statistic, 2),
                                        df = tst("anova_weather")$df, p = tst("anova_weather")$p_display,
                                        `η²` = round(tst("anova_weather")$effect_value, 3)))),
          note(class = "small", tst("anova_weather")$interpretation),
          note(cls = "o", class = "small", tags$b("Also: "), "working vs non-working days ", tst("ttest_workingday")$p_display |> (\(p) paste0("(p ", ifelse(grepl("<", p), p, paste("=", p)), ")"))(),
               "; high-demand days by season, Cramér's V = ", round(tst("chisq_highdemand_season")$effect_value, 2), ".")))),

  # 6 Regression
  slide("5 · Regression (Q2)", "Temperature, weather, season and year explain most daily variation",
    div(class = "kpis",
        kpi(sprintf("%.3f", rm_s$r2), "R², temperature only"),
        kpi(sprintf("%.3f", rm_f$adj_r2), sprintf("adjusted R², selected (%s) model", final_reg)),
        kpi(comma(rm_f$test_rmse), "test RMSE (rentals/day)"),
        kpi(comma(rm_f$test_mae), "test MAE (rentals/day)")),
    div(class = "cols",
      div(class = "card", img("reg_02_pred_vs_actual")),
      div(tags$ul(class = "small",
                  tags$li(fnd(TB$regression_findings, "temperature")),
                  tags$li(fnd(TB$regression_findings, "weather")),
                  tags$li(fnd(TB$regression_findings, "year")),
                  tags$li(fnd(TB$regression_findings, "atemp"))),
          note(cls = "o", class = "small", fnd(TB$regression_findings, "causation"))))),

  # 7 Classification
  slide("5 · Classification (Q3)", "High-demand hours are predictable a day ahead",
    div(class = "cols",
      div(class = "card", img("cls_01_roc")),
      div(mini_table(ev |> dplyr::transmute(Rule = threshold_rule,
                                            Accuracy = sprintf("%.3f", accuracy),
                                            Precision = ifelse(is.na(precision), "undefined", sprintf("%.3f", precision)),
                                            Recall = sprintf("%.3f", recall),
                                            F1 = ifelse(is.na(f1), "undefined", sprintf("%.3f", f1)))),
          note(class = "small", sprintf("Target: hour with more than %s rentals (75th percentile of TRAINING hours). AUC %.3f on %s unseen hours.",
                                        comma(cls("cutoff_cnt")), cls("auc"), comma(cls("test_hours")))),
          note(cls = "o", class = "small", fnd(TB$classification_findings, "baseline"))))),

  # 8 ANCOVA
  slide("5 · ANCOVA", "The weather gap remains after accounting for temperature",
    div(class = "cols w",
      div(class = "card", img("anc_02_adjusted_vs_raw")),
      div(mini_table(adj |> dplyr::transmute(Weather = weather, `Raw mean` = comma(round(raw_mean_cnt)),
                                             `Adjusted mean` = comma(round(adjusted_mean)))),
          note(class = "small", sprintf("Weather: F = %.1f, %s, partial η² = %.3f, controlling for temperature.",
                                        anc_w$f, ifelse(grepl("<", anc_w$p_display), paste("p", anc_w$p_display),
                                                        paste("p =", anc_w$p_display)), anc_w$partial_eta2)),
          note(cls = "o", class = "small", "Observational data, not a randomized experiment: weather is not assigned, so this is an association.")))),

  # 9 Forecast
  slide("6 · Forecast (Q4)", "An 8-week planning range, not a single number",
    div(class = "cols w",
      div(class = "card", img("ts_03_forecast_8weeks")),
      div(mini_table(TB$ts_holdout_accuracy |> dplyr::transmute(Model = description, `MAPE %` = round(mape, 1),
                                                                `MdAPE %` = round(mdape, 1), Best = ifelse(best, "★", ""))),
          note(class = "small", fnd(TB$ts_findings, "forecast")),
          note(cls = "o", class = "small", fnd(TB$ts_findings, "uncertainty"))))),

  # 10 Dashboard
  slide("7 · Executive dashboard", "Nine screens, one source of truth",
    div(class = "cols w",
      div(class = "clip", tags$img(src = knitr::image_uri(here::here("reports", "presentation", "img", "dashboard_overview.jpg")))),
      div(tags$ul(class = "small",
                  tags$li("Shiny + bslib; login with shinymanager (encrypted SQLite, passwords from .Renviron)"),
                  tags$li("01 Overview · 02 Data & quality · 03 Explore (live filters)"),
                  tags$li("04 Tests · 05 Regression (model toggle, what-if predict() with interval)"),
                  tags$li("06 Classification (threshold slider → confusion matrix, ROC dot)"),
                  tags$li("07 ANCOVA · 08 Forecast (14/28/56-day toggle) · 09 Recommendations"),
                  tags$li("Reads outputs/ only, so dashboard and report always agree")),
          note(class = "small", "Run: source(\"04_Analysis_Pipeline.R\"), then shiny::runApp(\"dashboard\")")))),

  # 11 Recommendations
  slide("8 · Recommendations", "What the operator should do",
    div(class = "cols", lapply(seq_len(nrow(TB$recommendations)), function(i) {
      r <- TB$recommendations[i, ]
      div(class = "card small", tags$b(paste0(i, ". ", r$title)), p(style = "margin:4px 0", r$action),
          div(style = "color:#5B6B82", tags$b("Owner: "), r$owner, " · ", tags$b("When: "), r$when))
    }))),

  # 12 Limitations & ethics
  slide("8 · Limitations & ethics", "What these results can and cannot say",
    div(class = "cols",
      div(class = "card small", tags$b("Limitations"),
          tags$ul(lapply(seq_len(nrow(TB$limitations)), function(i)
            tags$li(tags$b(TB$limitations$limitation[i], ": "), TB$limitations$detail[i])))),
      div(class = "card small", tags$b("Ethics & privacy"),
          tags$ul(tags$li("Public, aggregated counts: no rider names, IDs, trips or locations"),
                  tags$li("CC BY 4.0, source credited"),
                  tags$li("Dashboard behind a login; no passwords in code or Git"),
                  tags$li("Associations, not causes"),
                  tags$li("Demand-based service cuts could reduce equitable access; weigh coverage too"))))),

  # 13 Team
  slide("Team", "Who did what",
    mini_table(tibble::tibble(
      Member = c("Firmalan, Johann Franz F. (Leader)", "Suay, Joseph Miller", "Empeno, Aj",
                 "Francisco, Angelo", "Esgueraa, Chadimeyl"),
      Role = c("Leader · integration", "Data cleaning & EDA", "Inferential statistics",
               "Predictive modelling", "Forecasting & reporting"),
      `Main work` = c("Planning; R/00_setup.R and 04_Analysis_Pipeline.R; Shiny dashboard and login; renv and GitHub; final review",
                      "R/01_clean.R (validation, cleaning, quality audit); cleaned dataset and data dictionary; R/02_eda.R",
                      "R/03_inference.R (ANOVA, Tukey, Welch t-test, chi-square); R/06_ancova.R (ANCOVA, factorial ANOVA)",
                      "R/04_regression.R (linear models, diagnostics, VIF, what-if); R/05_classification.R (logistic, ROC, thresholds)",
                      "R/07_timeseries.R (STL, holdout, 8-week forecast); R/08_recommendations.R; report and presentation")))),

  # 14 Thanks
  tags$section(class = "slide title",
    div(class = "kicker", "Thank you"), h1("Questions?"),
    div(class = "sub", "Report: 02_Project_Report.html · Dashboard: shiny::runApp(\"dashboard\") · Code: 04_Analysis_Pipeline.R"),
    p(style = "margin-top:20px;font-size:15px;color:#C9D3E4", "GitHub: https://github.com/johannfranzero/pc25-ridewise"),
    div(class = "foot", span("RideWise · PC25 Final Project"), span(n_slide + 1)))
)

out_dir  <- here::here("reports", "presentation")
html_out <- file.path(out_dir, "07_Presentation.html")
# The <head> is written as plain text: htmltools drops tags$head() when a tag
# tree is converted with as.character().
html_txt <- paste0("<!DOCTYPE html>\n<html>\n<head>\n<meta charset=\"utf-8\">\n",
                   "<title>RideWise | Final Presentation</title>\n<style>", css, "</style>\n</head>\n",
                   as.character(tags$body(slides)), "\n</html>\n")
writeLines(enc2utf8(html_txt), html_out, useBytes = TRUE)
message("Slides written: ", html_out)

# ---- Print to PDF with a headless Chromium browser (Edge or Chrome) ---------
browsers <- c("C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
              "C:/Program Files/Microsoft/Edge/Application/msedge.exe",
              "C:/Program Files/Google/Chrome/Application/chrome.exe",
              Sys.which(c("google-chrome", "chromium", "microsoft-edge")))
browser <- browsers[nzchar(browsers) & file.exists(browsers)][1]
pdf_out <- file.path(out_dir, "07_Presentation.pdf")
if (!is.na(browser)) {
  system2(browser, c("--headless=new", "--disable-gpu", "--no-pdf-header-footer",
                     shQuote(paste0("--print-to-pdf=", normalizePath(pdf_out, mustWork = FALSE))),
                     shQuote(paste0("file:///", normalizePath(html_out, winslash = "/")))),
          stdout = FALSE, stderr = FALSE)
  message("PDF written: ", pdf_out)
} else {
  message("No Edge/Chrome found: open ", html_out, " in a browser and print to PDF (landscape, no margins).")
}
