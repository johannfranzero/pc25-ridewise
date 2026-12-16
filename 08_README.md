# RideWise: Bike-Share Demand Intelligence

**PC25 – R Language w/Lab · Final Project (Week 17) · Section 3.6-BSIT · National Teachers College**

An R analytics system for a bike-share operator. It cleans two years of Capital Bikeshare rental data, tests hypotheses, fits regression, classification and ANCOVA models, forecasts demand, and presents everything in a password-protected Shiny dashboard and an HTML report.

> **Decision question:** How should the operator size the active fleet, schedule rebalancing crews and time maintenance so supply meets rental demand?

| # | Analytical question | Method |
|---|---|---|
| Q1 | Do mean daily rentals differ across weather conditions? | One-way ANOVA, Tukey HSD (+ Welch t-test, chi-square) |
| Q2 | Which factors explain daily rental volume, and by how much? | Linear regression (simple, multiple, temperature²) |
| Q3 | Can we predict which hours will be high-demand? | Logistic regression, ROC/AUC, threshold tuning |
| Q4 | What daily demand should we expect over the next 8 weeks? | STL, naive / seasonal naive / ETS / ARIMA |
| + | Does the weather effect hold once temperature is accounted for? | ANCOVA (type III), factorial ANOVA |

All results (numbers, tables, figures, models and forecasts) are **computed by the R code** and saved to `outputs/`. The dashboard and the report both read from there, so they always agree. See `02_Project_Report.html` for the results.

---

## Team members and contributions

| Member | Role | Contributions |
|---|---|---|
| Firmalan, Johann Franz F. | Leader · integration | Project planning and task assignment; shared setup (`R/00_setup.R`) and the main pipeline (`04_Analysis_Pipeline.R`); Shiny dashboard and login (`dashboard/`); renv environment and GitHub repository; final review of all deliverables |
| Suay, Joseph Miller | Data cleaning & EDA | Data validation, cleaning and quality audit (`R/01_clean.R`); cleaned dataset and data dictionary (`05_Cleaned_Dataset.csv`, `06_Data_Dictionary.csv`); descriptive statistics and EDA charts (`R/02_eda.R`) |
| Empeno, Aj | Inferential statistics | Hypothesis tests: ANOVA with Tukey HSD, Welch t-test, chi-square and assumption checks (`R/03_inference.R`); ANCOVA and factorial ANOVA (`R/06_ancova.R`) |
| Francisco, Angelo | Predictive modelling | Linear regression with diagnostics, VIF and what-if model (`R/04_regression.R`); logistic regression for high-demand hours, thresholds and ROC (`R/05_classification.R`) |
| Esgueraa, Chadimeyl | Forecasting & reporting | Time-series decomposition, holdout comparison and 8-week forecast (`R/07_timeseries.R`); recommendations (`R/08_recommendations.R`); project report and presentation (`reports/`) |

---

## Data source and license

- **Dataset:** Bike Sharing Dataset, UCI Machine Learning Repository (Fanaee-T & Gama, 2013). https://doi.org/10.24432/C5W894
- **Origin:** Capital Bikeshare system, Washington D.C., 2011-01-01 to 2012-12-31, joined with weather and holiday data.
- **Files:** `data/raw/hour.csv` (17,379 hourly rows) and `data/raw/day.csv` (731 daily rows). The raw files are never modified.
- **License:** Creative Commons Attribution 4.0 International (CC BY 4.0).

### Dataset change justification

Milestones 1–2 used a different dataset.

- **Previous dataset:** [PREVIOUS DATASET]
- **Reason for change:** [REASON]

---

## Environment and packages

- R ≥ 4.3 (developed on R 4.6.2, Windows 11).
- Package versions are pinned with **renv** in `renv.lock`.
- Main packages: tidyverse, here, janitor, scales, car, emmeans, effectsize, pROC, forecast, broom, zoo, shiny, bslib, shinymanager, RSQLite, DT, ragg, rmarkdown, knitr, bookdown.
- Knitting the report needs Pandoc (bundled with RStudio).

---

## How to run

Open `pc25-ridewise.Rproj` in RStudio (or start R in the project folder), then:

```r
# 1. Install the exact package versions
renv::restore()

# 2. Run the whole analysis (R/01 to R/08). Writes data/processed/, outputs/tables,
#    outputs/figures and outputs/models
source("04_Analysis_Pipeline.R")

# 3. Set up the dashboard login (once)
#    Copy .Renviron.example to .Renviron, replace every "change-me" value,
#    then restart R and run:
source("dashboard/setup_credentials.R")

# 4. Start the dashboard
shiny::runApp("dashboard")

# 5. Knit the report
rmarkdown::render("reports/01_Project_Report.Rmd", output_file = "02_Project_Report.html")
```

The login uses **shinymanager** with an encrypted SQLite database (`dashboard/credentials.sqlite`). Users, passwords and the database passphrase come from environment variables in `.Renviron`. That file and the database are git-ignored, so **no password is stored in code or in the repository**.

If `outputs/` is missing, the dashboard shows a message telling you to run the pipeline first.

### Demo video (optional rebuild)

The demo video is recorded from the real dashboard by scripts in `reports/demo/`. The narration is written by `make_narration.R` from `outputs/tables`, so the spoken numbers are computed too. It needs Windows (for the offline voice), Node.js and Microsoft Edge.

```bash
Rscript 04_Analysis_Pipeline.R > reports/demo/pipeline_log.txt   # run log shown in the video
Rscript reports/demo/make_narration.R                             # narration.json
cd reports/demo && npm install                                    # Playwright + ffmpeg
node -e "const n=require('./narration.json');require('fs').writeFileSync('lines.json',JSON.stringify(n.flatMap(s=>s.lines.map(l=>({id:l.id,text:l.speak})))))"
powershell -ExecutionPolicy Bypass -File tts.ps1 -InFile lines.json -OutDir audio -Voice Mark -Rate 1.05
# start the login app on port 4321 (shiny::runApp("dashboard", port = 4321))
# and the demo-session app on port 4323 (Rscript reports/demo/run_demo_app.R), then:
node record_demo.mjs                                              # build/RideWise_Demo.mp4
```

---

## Repository structure

```
04_Analysis_Pipeline.R        primary script: runs R/01–08 in order
R/00_setup.R                  packages, paths, seed (2026), validation and helper functions
R/01_clean.R                  validation, unit conversion, factors, quality audit, data dictionary
R/02_eda.R                    descriptive statistics and EDA charts
R/03_inference.R              ANOVA, Welch t-test, chi-square (+ assumptions, effect sizes)
R/04_regression.R             simple / multiple / temperature² regression, diagnostics, VIF
R/05_classification.R         logistic regression for high-demand hours, thresholds, ROC
R/06_ancova.R                 ANCOVA (type III), adjusted means, factorial ANOVA
R/07_timeseries.R             STL, holdout comparison, 8-week forecast
R/08_recommendations.R        recommendations, key findings and limitations from the outputs
data/raw/                     original UCI files (unchanged)
data/processed/05_Cleaned_Dataset.csv   cleaned hourly data
data/processed/cleaned_day.csv          cleaned daily data
data/06_Data_Dictionary.csv   field, type, unit, description, source, role, transformation
outputs/                      tables (CSV), figures (PNG), models (RDS)
dashboard/app.R               Shiny + bslib executive dashboard (9 screens)
dashboard/setup_credentials.R creates the encrypted login database from .Renviron
reports/01_Project_Report.Rmd report source → 02_Project_Report.html
reports/presentation/         slide deck source → 07_Presentation.pdf
renv.lock                     exact package versions
```

---

## Methods at a glance

- **Cleaning:** units converted to °C, %, km/h; labelled factors; windspeed 0 and humidity 0 set to NA and imputed with the **training** median only; weather code 4 merged into Rain/Snow; 165 absent hours **recorded, not filled**; IQR outliers flagged and kept; `casual` and `registered` never used as predictors (they sum to the target).
- **Splits before preprocessing:** 80/20 random split (regression) and 70/30 stratified split (classification) with `set.seed(2026)`. Cut-offs and medians are learned on training data and applied to test data.
- **Time series:** trained to 2012-11-05, tested on the final 56 days, then the best model is refit on all 731 days for the 8-week forecast.

## Limitations

- Observational data: results are **associations, not causes**.
- Days and hours are autocorrelated, so test p-values are somewhat optimistic.
- Data cover only 2011–2012 in one city; the forecast for early 2013 is illustrative.
- No station-level data, so rebalancing advice is about timing, not locations.
- Holidays and extreme events (e.g. Hurricane Sandy, late October 2012) create large forecast errors.

## Ethics and privacy

The data are public, aggregated counts with no personal information, used under CC BY 4.0 with credit. Dashboard access is protected by a login with hashed passwords in an encrypted database. Forecasts should not be used to cut service in ways that reduce equitable access.

## References

- Fanaee-T, H., & Gama, J. (2013). Event labeling combining ensemble detectors and background knowledge. *Progress in Artificial Intelligence*, 2(2), 113–127.
- Hyndman, R. J., & Athanasopoulos, G. (2021). *Forecasting: Principles and Practice* (3rd ed.). OTexts.
