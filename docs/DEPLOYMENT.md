# Deployment Guide — Nigeria Inflation Intelligence and Forecasting Platform (v2.0)

This application is architected for zero-friction deployment to **Posit Connect Cloud**, **shinyapps.io**, or local reproducible execution via `renv`.

---

## Runtime Architecture & Performance Design

- **Relative paths only:** All datasets, precomputed models (`results/models/*.rds`), chronological evaluation tables (`results/tables/*.csv`), SHAP/PDP tables, and forecasts (`results/forecasts/*.csv`) are loaded using relative paths from the repository root.
- **Fast startup:** Heavy multi-horizon expanding-window cross-validation and Python SHAP computation run offline in reproducible scripts (`scripts/01`–`06` and `python/machine_learning.py`), while the Shiny server loads precomputed outputs instantaneously and reserves live computation strictly for lightweight interactive Model Laboratory & Scenario Analysis queries.
- **No Python runtime required on Shiny host:** Python SHAP and PDP outputs are pre-exported as clean CSV tables (`results/tables/shap_*.csv`, `results/tables/pdp_*.csv`), so R-only Shiny hosts (Posit Connect Cloud / shinyapps.io) render every interactive SHAP and PDP chart natively via Plotly without needing a Python virtual environment on the server.

---

## Option 1: Posit Connect Cloud (Recommended — Direct GitHub Sync)

1. Push the `nigeria-inflation-forecasting-ml` repository to GitHub (ensuring `app.R`, `R/`, `data/processed/`, `results/`, `www/`, `DESCRIPTION`, and `renv.lock` are committed — and `.venv/` is gitignored).
2. Sign in to [https://connect.posit.cloud/](https://connect.posit.cloud/).
3. Select **Publish → Shiny** and connect your `nigeria-inflation-forecasting-ml` repository.
4. Confirm `app.R` is detected as the primary entry point and `renv.lock` is present for exact package restoration.
5. Click **Publish**.

---

## Option 2: shinyapps.io (`rsconnect`)

```r
install.packages("rsconnect")
rsconnect::setAccountInfo(
  name   = "<YOUR_ACCOUNT>",
  token  = "<YOUR_TOKEN>",
  secret = "<YOUR_SECRET>"
)

rsconnect::deployApp(
  appDir = ".",
  appName = "nigeria-inflation-forecasting-ml",
  appTitle = "Nigeria Inflation Intelligence and Forecasting Platform (v2.0)",
  appFiles = c(
    "app.R",
    "R",
    "www",
    "data/processed",
    "data/raw/original_ug_inflation_2015_2024.csv",
    "results/models",
    "results/tables",
    "results/forecasts"
  )
)
```

---

## Option 3: Local Reproducible Setup

```bash
git clone https://github.com/<your-username>/nigeria-inflation-forecasting-ml.git
cd nigeria-inflation-forecasting-ml

# 1. Restore R environment
Rscript -e "install.packages('renv'); renv::restore()"

# 2. (Optional) Re-run complete R + Python data, modeling & SHAP pipeline
Rscript scripts/01_prepare_data.R
Rscript scripts/02_exploratory_analysis.R
Rscript scripts/03_feature_engineering.R
Rscript scripts/04_train_models.R
Rscript scripts/05_evaluate_models.R
python -m venv .venv && .venv/Scripts/pip install -r requirements.txt
.venv/Scripts/python python/machine_learning.py
.venv/Scripts/python python/model_evaluation.py
.venv/Scripts/python python/forecasting.py
Rscript scripts/06_generate_forecasts.R

# 3. Verify tests
Rscript tests/run_tests.R

# 4. Launch Shiny platform
Rscript -e "shiny::runApp('.', launch.browser = TRUE)"
```
