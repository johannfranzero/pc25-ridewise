# RideWise — PC25 R Language Final Project (Week 17)

Industry Statistical Analytics & Predictive Intelligence System, built in R.
Group project for National Teachers College, PC25 – R Language w/Lab, section 3.6-BSIT.

## What we are building

An R analytics system for a bike-share operator.

**Decision question:** How should the operator size the active fleet, schedule rebalancing crews and time maintenance so supply meets rental demand?

**Analytical questions**
- Q1 Weather: do mean daily rentals differ across weather conditions? (ANOVA)
- Q2 Drivers: which factors explain daily rental volume, and by how much? (linear regression)
- Q3 Peaks: can we predict which hours will be high-demand? (logistic regression)
- Q4 Outlook: what daily demand should we expect over the next 8 weeks? (time-series forecast)

## Data

- UCI Bike Sharing Dataset (Fanaee-T & Gama, 2013), Capital Bikeshare, Washington D.C., 2011-01-01 to 2012-12-31. License CC BY 4.0.
- Files: `data/raw/hour.csv` (17,379 × 17) and `data/raw/day.csv` (731 × 16). These are placed by hand. Never modify them.
- Columns: instant, dteday, season, yr, mnth, hr (hour.csv only), holiday, weekday, workingday, weathersit, temp, atemp, hum, windspeed, casual, registered, cnt.
- This is a new dataset (not the Milestone 1–2 one). The report and README must include a "Dataset change justification" section with `[PREVIOUS DATASET]` and `[REASON]` placeholders for the group to fill in.

## Non-negotiable rules (from the course guide)

1. Every number, figure, model and forecast shown anywhere (report, dashboard, README) must be computed by our R code. Never type a result in by hand. The design mockups show `0.xx` / `x,xxx` placeholders: replace them with computed values, never with invented ones.
2. Split train/test BEFORE any learned preprocessing (percentile cutoffs, imputation medians, scaling). Apply learned values to test data.
3. `set.seed(2026)` wherever randomness affects results.
4. Project-relative paths only, with `here::here()`. No `C:/Users/...` paths.
5. Error handling: stop with a clear message if an input file is missing or an expected column is absent or has the wrong type.
6. Never present a significant result as causal. Say "associated with".
7. Do not fabricate rows or dates. The 165 hours missing from the hourly calendar are recorded, not filled.
8. Use `renv` and commit `renv.lock`. Target R ≥ 4.3.
9. Keep code readable and commented, so every group member can explain it in the oral defense.

## Repository structure

```
pc25-ridewise/
├─ CLAUDE.md
├─ 08_README.md                      (also copy to README.md for GitHub)
├─ 04_Analysis_Pipeline.R            (REQUIRED primary script: runs R/01–07 in order)
├─ data/raw/hour.csv, day.csv
├─ data/processed/05_Cleaned_Dataset.csv     (hourly, cleaned)
├─ data/processed/cleaned_day.csv
├─ data/06_Data_Dictionary.csv
├─ R/00_setup.R          packages, paths, seed, helper functions, input validation
├─ R/01_clean.R
├─ R/02_eda.R
├─ R/03_inference.R
├─ R/04_regression.R
├─ R/05_classification.R
├─ R/06_ancova.R
├─ R/07_timeseries.R
├─ outputs/figures/*.png
├─ outputs/tables/*.csv          (every metric the dashboard/report shows)
├─ outputs/models/*.rds
├─ dashboard/app.R               (= deliverable 03_Executive_Dashboard / app.R)
├─ dashboard/setup_credentials.R
├─ reports/01_Project_Report.Rmd  → knits to 02_Project_Report.html
├─ design/*.png                   (screen mockups to match)
└─ renv.lock
```

**Single source of truth:** scripts 01–07 save results to `outputs/` (tables as CSV, models as RDS, figures as PNG). The dashboard and the report both READ from `outputs/` (or source the same functions), so they always agree.

## Analysis specification

### 01_clean.R (Guide part A)
- Validate columns, then parse `dteday` as a Date and build `datetime` = date + hr.
- Convert to real units: temp_c = temp × 41, atemp_c = atemp × 50, humidity = hum × 100, windspeed_kmh = windspeed × 67.
- Labeled factors: season (1 Winter, 2 Spring, 3 Summer, 4 Fall per the UCI readme; document the coding), year (2011/2012), weekday, workingday (Yes/No), weather (1 Clear, 2 Mist/Cloudy, 3 Rain/Snow, with code 4 merged into 3 and the count logged).
- Windspeed 0 → NA and flagged; it is imputed later with the TRAINING median only.
- Audit: missing cells, duplicate rows, absent calendar hours, IQR outliers in cnt (flag, keep).
- `casual` and `registered` are kept in the file but never used as predictors (they sum to cnt, so using them would leak the target).
- Save the cleaned CSVs, `outputs/tables/quality_summary.csv` and `outputs/tables/cleaning_log.csv`, and write `data/06_Data_Dictionary.csv` (field, type, unit, description, source, role, transformation).

### 02_eda.R (part B)
Descriptive stats table (mean, sd, median, min, max, skew) plus at least 4 labeled ggplot2 charts:
1. Histogram of hourly cnt.
2. Mean daily rentals by weather.
3. Temperature vs daily rentals with LOESS.
4. Mean hourly rentals by hour, working day vs weekend.
5. Optional: daily time plot with 7-day average.

### 03_inference.R (part C)
- One-way ANOVA: daily cnt ~ weather. Check normality and Levene; use Welch ANOVA if variances differ. Add Tukey HSD and η².
- Welch t-test: daily cnt by workingday, with Cohen's d.
- Chi-square test: high_demand × season, with Cramér's V and expected counts.
- Report H₀/H₁, statistic, df, p, effect size and a plain-language interpretation. Note that days are not independent (autocorrelation) as a limitation.

### 04_regression.R (part D)
- Daily data, 80/20 random split with seed 2026.
- Simple model: `lm(cnt ~ temp_c)`.
- Multiple model: `lm(cnt ~ temp_c + humidity + windspeed_kmh + weather + season + workingday + year)`. Exclude atemp_c (show its VIF with temp_c > 10 as justification). Test a temp_c² term.
- Report coefficients table, R², adjusted R², test RMSE and MAE, the 4 diagnostic plots, and `car::vif`. Save the model for the dashboard's what-if `predict()` with a prediction interval.

### 05_classification.R (part E)
- Hourly data: 70/30 split stratified on target, seed 2026.
- `high_demand` = 1 if cnt > 75th percentile of TRAINING cnt.
- Predictors: hour block (night 0–5, morning peak 6–9, midday 10–15, evening peak 16–19, late 20–23), workingday, weather, temp_c, humidity, season, year.
- Fit `glm(family = binomial)`. Default threshold 0.50; also report an F1-optimal threshold chosen on TRAINING data.
- Report class balance, confusion matrix, accuracy, precision, recall, F1 and ROC AUC (pROC). Compare with the majority-class baseline and explain why its precision and F1 are undefined (0/0).
- Odds ratios with 95% CI. Save predictions at all thresholds so the dashboard slider recomputes metrics from real outputs.

### 06_ancova.R (part F)
- `aov(cnt ~ temp_c + weather)` on daily data, type III via `car::Anova`.
- Check homogeneity of slopes (temp_c × weather interaction), Levene, residual normality. Compute adjusted means with emmeans and partial η².
- Supplement: factorial ANOVA `cnt ~ weather * workingday` with an interaction plot.
- State clearly that this is observational, not a randomized experiment.

### 07_timeseries.R (part G)
- Daily cnt as `ts(frequency = 7)`. Train: 2011-01-01 to 2012-11-05 (675 days). Holdout: last 56 days.
- STL decomposition.
- Models: naive, seasonal naive (baseline), ETS, auto.arima. Compute MAE, RMSE and MAPE on the holdout; best model by MAPE; Ljung-Box check on residuals.
- Refit the best model on all 731 days and forecast 56 days with 80/95% intervals. Note that the forecast is illustrative because the data ends in 2012.

## Dashboard (part H) — Shiny + bslib, must match `design/*.png`

- Style: clean corporate. Fonts: Inter. Navy sidebar `#0E1A2B`, background `#F4F6F9`, white cards with border `#E3E8EF` and radius 10px, primary blue `#1F4FD1`, accent orange `#C2410C`, positive green `#0F766E`, muted text `#5B6B82`. Charts use blue and orange (colorblind-safe). Use `bslib::page_navbar` or `page_sidebar` plus custom CSS in `dashboard/www/styles.css`.
- Login: `shinymanager` with an encrypted SQLite credentials DB created by `dashboard/setup_credentials.R` from environment variables (`.Renviron`, git-ignored). No passwords in code. Show a wrong-password error. Style the login page like `design/10_login.png`.
- Sidebar: RideWise logo, numbered nav (01–09), the signed-in user's name and role, and a Log out button that ends the session and shows the "You're signed out" screen (`design/11_logout.png`) with a Sign in again button.
- Screens:
  - **01 Executive overview:** 4 KPI cards (total rentals, avg/day, 2012 vs 2011 growth, peak window); daily trend + 7-day average + 8-week forecast band; 4 key findings; 3 model status cards; 3 top recommendations.
  - **02 Data & quality:** source and license card, dataset-change box, 5 audit KPIs, cleaning log table, data dictionary preview, download buttons for the cleaned CSV and the dictionary.
  - **03 Explore:** filters (year, season, weather, day type, reset) that update all 4 charts, the stats table and the row count.
  - **04 Hypothesis tests:** ANOVA card (H₀/H₁, box plot, F/p/η², assumption checks, Tukey table, plain-words box), t-test card, chi-square card.
  - **05 Regression:** simple/multiple toggle, equation, 5 fit KPIs, coefficients + VIF table, what-if panel (sliders + selects → `predict()` with interval), 4 diagnostic plots, causation note.
  - **06 Classification:** target/split/balance cards, threshold slider (updates confusion matrix, metrics and ROC dot), baseline comparison, odds-ratio forest plot.
  - **07 ANCOVA:** design cards, scatter with group lines, adjusted vs raw means, ANCOVA table, assumption checks, factorial supplement.
  - **08 Forecast:** 14/28/56-day horizon toggle, forecast chart with bands, STL panel, holdout error table with the best model marked, uncertainty note.
  - **09 Recommendations:** 4 recommendation cards (owner, when, evidence link), limitations, ethics & privacy, "Run it yourself" steps.
- The app must run with `shiny::runApp("dashboard")` after `source("04_Analysis_Pipeline.R")`. If `outputs/` is missing, show a friendly message telling the user to run the pipeline.

## Report (part I) — `reports/01_Project_Report.Rmd` → HTML

- Knits from a clean session. It sources or reads the same outputs; no manual numbers.
- Sections: Executive summary; Problem & questions; Data source, license & dataset-change justification; Cleaning & quality audit; EDA; Inference; Regression (with model equations in LaTeX); Classification; ANCOVA; Time series; Recommendations; Limitations; Ethics & privacy; Reproducibility (sessionInfo); References.
- Use code folding, a floating TOC and numbered figures.

## Other deliverables

- `08_README.md`: purpose, team members & contributions (placeholders), environment & packages, run steps, data source & license, limitations.
- `09_Demo_Video_Link.txt`: placeholder line for the group to fill in.
- `.gitignore`: `.Renviron`, credential DB, `.Rhistory`, `.RData`, `renv/library`.

## How to work

- Work in phases. After each phase: run the scripts, fix errors, show me a short summary of results and files changed, and suggest a git commit message. Then wait for me before the next phase.
- Prefer tidyverse, here, janitor, car, emmeans, effectsize, pROC, forecast, broom, bslib, shinymanager, plotly (optional), DT.
