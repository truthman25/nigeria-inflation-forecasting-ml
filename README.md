# Nigeria Inflation Forecasting 2.0: Econometric & Machine Learning Multivariate Forecasting Platform

[![Live App v2.0](https://img.shields.io/badge/Live%20Interactive%20App%20(v2.0)-Posit%20Connect%20Cloud-0F766E?logo=posit&logoColor=white)](https://01a2bb9b-269b-ed53-6c9e-a9ac00faaf4e.share.connect.posit.cloud/)
[![R](https://img.shields.io/badge/R-4.5.0-276DC3?logo=r&logoColor=white)](https://www.r-project.org/)
[![Python](https://img.shields.io/badge/Python-3.13-3776AB?logo=python&logoColor=white)](https://www.python.org/)
[![Shiny](https://img.shields.io/badge/Interactive%20Platform-R%20Shiny%20%2B%20bslib%20%2B%20Plotly-0F766E)](https://shiny.posit.co/)
[![Original Paper DOI](https://img.shields.io/badge/Original%20Paper%20DOI-10.62054%2Fijdm%2F0204.04-0F766E)](https://doi.org/10.62054/ijdm/0204.04)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)

**Live Interactive Platform (v2.0):** [https://01a2bb9b-269b-ed53-6c9e-a9ac00faaf4e.share.connect.posit.cloud/](https://01a2bb9b-269b-ed53-6c9e-a9ac00faaf4e.share.connect.posit.cloud/)

> **Research Title:** *Nigeria Inflation Forecasting 2.0: A Comparative Evaluation of Econometric and Machine Learning Models for Multivariate Inflation Forecasting in Nigeria.*
>
> **Central Research Question:** *Does incorporating macroeconomic indicators improve the out-of-sample accuracy of monthly Nigerian inflation forecasts compared with univariate time-series benchmarks?*

A reproducible computational statistics, multivariate econometrics, and machine learning research repository and interactive R Shiny application (**Nigeria Inflation Intelligence and Forecasting Platform**) extending the published undergraduate time-series study:

- **Original Published Study:** Yakubu, N., Abdulrahman, H. R., Abubakar, A., & Babando, I. A. (2025). *Modeling and Forecasting Inflation Dynamics in Nigeria: A Time Series Approach.* *International Journal of Development Mathematics (IJDM)*, 2(4), 75–85. DOI: [10.62054/ijdm/0204.04](https://doi.org/10.62054/ijdm/0204.04).
- **Original Repository (v1.0, unmodified):** [github.com/truthman25/MY-UG-Inflation-Project](https://github.com/truthman25/MY-UG-Inflation-Project)
- **Original Interactive App (v1.0):** [Posit Connect Cloud (v1.0)](https://habeebabdulrahman-nigeria-inflation-forecasting.share.connect.posit.cloud/)

---

## Key Verified Empirical Findings

All model metrics reported below are **strictly out-of-sample**, computed via chronological expanding-window cross-validation and an untouched 2024 holdout test year on the measurement-consistent pre-rebasing CPI base (`Jan 2010 – Dec 2024`, $N = 180$, zero missing observations across all 11 core indicators).

### 1. Original Published Benchmark Continuity
- **Data Alignment:** `113 / 113` exact matches (`0.0000 pp` maximum difference) between the original undergraduate dataset (`Jan 2015 – May 2024`) and live Central Bank of Nigeria (CBN) API records.
- **Exact Model Reproduction:** `SARIMA(3,2,2)(0,0,2)[12]` reproduces the published journal metrics verbatim (`AIC = 85.14`, `AICc = 86.55`, `BIC = 106.82`, $\log L = -34.57$, $\hat{\sigma}^2 = 0.1087$).

### 2. Preliminary Econometric Diagnostics (Pre-2025 Consistent Base, 2010–2024)
- **Stationarity (ADF, KPSS, PP):** All core level series (`headline_inflation`, `core_inflation`, `food_inflation`, `log_fx_ngn_usd`, `log_m2_ngn_bn`, `mpr_pct`, `log_bonny_light_usd`, `log_brent_usd`, `log_reserves_usd_bn`) are $I(1)$ (non-stationary in levels, stationary in first differences).
- **Structural Breaks (Bai-Perron & SupF):** Highly significant regime shifts detected on both the full 2010–2026 series (`SupF = 269.13, p < 0.0001`, 5 breaks including the late-2024/Jan-2025 CPI rebasing transition) and pre-2025 base (`SupF = 407.00, p < 0.0001`).
- **Johansen Cointegration:** Trace test confirms **rank $r = 2$ cointegrating vectors** at the 1% and 5% levels (`r = 0: 122.0 > 84.4`; `r <= 1: 63.2 > 60.2`; `r <= 2: 29.0 < 34.9`) among `[headline_inflation, log_fx, log_m2, mpr, log_bonny_light]`, formally justifying VECM alongside differenced VAR.
- **VAR Granger Causality:** Broad Money Supply (`log_m2_ngn_bn`) strongly Granger-causes the joint inflation-macroeconomic system (`F = 10.41, p < 0.0001`).
- **In-Sample Dynamic Regression Fit:** `SARIMAX` (`AIC = 299.1`, `BIC = 331.0`) improves substantially in-sample over `Auto-SARIMA` (`AIC = 313.2`, `BIC = 339.0`) and `Benchmark SARIMA` (`AIC = 316.0`, `BIC = 341.4`).

### 3. Primary Headline Inflation — Expanding-Window CV (`2020–2024`, 19 Origins, $h \in \{1, 3, 6, 12\}$)

| Rank | Model | Family | N_Eval | MAE (pp) | RMSE (pp) | MASE | sMAPE (%) | $h=1$ RMSE | $h=3$ RMSE | $h=6$ RMSE | $h=12$ RMSE |
|---:|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 1 | **Benchmark SARIMA(3,2,2)(0,0,2)[12]** | Univariate TS | 69 | **2.08** | **3.09** | **0.781** | **9.65** | **0.524** | **1.55** | **2.88** | **5.59** |
| 2 | **VAR (First Differences)** | Multivariate Econ | 69 | 2.27 | 3.21 | 0.853 | 10.60 | 0.578 | 1.75 | 3.22 | 5.62 |
| 3 | **Auto-ARIMA** | Univariate TS | 69 | 2.22 | 3.21 | 0.834 | 10.20 | 0.651 | 1.75 | 3.25 | 5.60 |
| 4 | **Random Forest (`ranger`)** | Machine Learning | 69 | 2.30 | 3.33 | 0.864 | 10.70 | 0.563 | 1.67 | 3.42 | 6.02 |
| 5 | **VECM (Johansen)** | Multivariate Econ | 69 | 2.37 | 3.37 | 0.888 | 11.10 | 0.668 | 1.96 | 3.51 | 5.74 |
| 6 | **XGBoost (`xgboost`)** | Machine Learning | 69 | 2.27 | 3.38 | 0.853 | 10.40 | 0.544 | 1.72 | 3.51 | 6.05 |
| 7 | **SVR (RBF, `kernlab`)** | Machine Learning | 69 | 2.57 | 3.69 | 0.963 | 12.00 | 0.555 | 1.82 | 3.57 | 6.55 |
| 8 | **Elastic Net (`glmnet`)** | Regularised Reg. | 69 | 2.82 | 3.90 | 1.060 | 12.60 | 0.595 | 2.61 | 5.06 | 5.70 |
| 9 | **Auto-SARIMA** | Univariate TS | 69 | 2.68 | 4.26 | 1.010 | 12.70 | 0.581 | 1.74 | 3.64 | 7.98 |
| 10 | **SARIMAX (Auxiliary Exog.)** | Multivariate Econ | 69 | 2.89 | 4.33 | 1.080 | 13.70 | 0.576 | 1.80 | 3.74 | 8.15 |

### 4. Untouched Chronological Holdout Test Year (`Jan–Dec 2024`, Trained $\le$ Dec 2023) & Core Inflation Experiment

- **Untouched 2024 Holdout (Headline):** **`Auto-ARIMA` (`RMSE = 1.921`, `MAE = 1.650`, `sMAPE = 5.08%`)** and **`VECM (Johansen)` (`RMSE = 2.049`, `MAE = 1.792`, `sMAPE = 5.53%`)** both outperform the Historical Benchmark `SARIMA(3,2,2)(0,0,2)[12]` (`RMSE = 2.125`, `sMAPE = 6.13%`), while **`Random Forest`** (`RMSE = 2.663`) leads the ML models.
- **Core Inflation Experiment (All Items Less Farm Produce — Zero Food Component Leakage):** **`VAR (First Differences)` ranks #1 overall (`MAE = 1.683`, `RMSE = 2.289`, `MASE = 0.565`, `sMAPE = 9.07%`)**, cutting RMSE by **12.6%** relative to `Benchmark SARIMA` (`2.618`) and **20.1%** relative to `Auto-ARIMA` (`2.864`).
- **Synthesis Answering the Research Question:** Incorporating macroeconomic indicators yields **substantial gains for Core Inflation** (where agricultural/food supply noise is stripped out, allowing monetary and FX transmission to dominate) and improves **long-run cointegrated equilibrium tracking on the untouched 2024 surge (`VECM`)**. For **Headline Inflation** across volatile shock transitions, the parsimonious published `SARIMA(3,2,2)(0,0,2)[12]` benchmark remains remarkably competitive (Diebold-Mariano tests show no statistically significant difference vs. `XGBoost`, `Random Forest`, `VAR`, or `VECM` at $h = 1, 6, 12$), while unconditional `SARIMAX` demonstrates the classic macroeconomic trade-off wherein strong in-sample fit (`AIC = 299.1`) is offset out-of-sample by uncertainty in forecasting future exogenous covariates.

---

## Visual Overview

### Inflation Dynamics & January 2025 CPI Rebasing Discontinuity
![Inflation Dynamics 2010-2026](results/figures/fig01_inflation_components_2010_2026.png)

### Expanding-Window Out-of-Sample RMSE by Forecast Horizon
![Expanding-Window CV RMSE by Horizon](results/figures/fig02_cv_rmse_by_horizon.png)

### Untouched 2024 Holdout Test Set & XGBoost Global SHAP Drivers
![Untouched 2024 Holdout](results/figures/fig03_holdout_2024_actual_vs_pred.png)
![XGBoost SHAP Importance h=1](results/figures/shap_xgboost_bar_h1.png)

### Conditional 12-Month Macroeconomic Scenario Projections
![Macroeconomic Scenario Projections](results/figures/fig04_macro_scenarios.png)

---

## Official Institutional Data Sources & 2025 CPI Rebasing Audit

| Indicator | Source Institution | Frequency | Observed Coverage | Missing (2010–2026 / Pre-2025) |
|---|---|---|---|---|
| Headline, Food & Core Inflation | Central Bank of Nigeria (CBN) / NBS API | Monthly | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 |
| Official Exchange Rate (NGN/USD) | CBN Daily FX API (monthly mean/EOM) | Daily → Monthly | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 |
| Broad Money Supply (M2) | CBN Money & Credit API | Monthly | Jan 2010 – Nov 2026 ($N = 202$) | 1 / 0 |
| Monetary Policy Rate (MPR) & T-Bill | CBN Money Market API | Monthly | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 |
| Bonny Light Crude Oil Price | CBN Crude Oil API | Monthly | Jan 2010 – Oct 2026 ($N = 202$) | 1 / 0 |
| International Brent Crude Oil | World Bank CMO Pink Sheet (XLSX) | Monthly | Jan 2010 – Dec 2024 ($N = 180$) | 23 / 0 |
| External / Foreign Reserves | CBN Daily Reserves API (USD Bn) | Daily → Monthly | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 |
| PMS / Petrol Retail Price (NGN/L) | NBS Microdata Catalog 157 (XLSX/ZIP) | Monthly | Nov 2023 – May 2026 ($N = 29$) | 174 / 166 (uninterpolated) |
| Unemployment Rate (% Labor Force) | World Bank (`SL.UEM.TOTL.ZS`) / ILO / NBS | **Annual** | 2000 – 2025 ($N = 26$ annual) | Stored separately (`unemployment_annual.csv`) |

> **2025 CPI Rebasing Note:** NBS rebased the CPI from `Nov 2009 = 100` to `2024 = 100` (COICOP 2018) in January 2025, creating a `-7.19 pp` headline discontinuity (`34.80%` → `27.61%`). Zero observations are fabricated or retroactively spliced; see [docs/data_dictionary.md](docs/data_dictionary.md) and [docs/limitations.md](docs/limitations.md).

---

## Repository Architecture

```text
nigeria-inflation-forecasting-ml/
├── app.R                           # Interactive R Shiny Platform (Sections A–J)
├── DESCRIPTION                     # R dependency manifest
├── renv.lock                       # Exact reproducible R package lockfile (R 4.5.0)
├── requirements.txt                # Python ML & SHAP dependency manifest
├── data/
│   ├── raw/                        # Immutable official CBN, NBS & World Bank downloads
│   ├── processed/                  # Harmonized panels, audits & zero-leakage ML features
│   └── README.md
├── R/                              # Modular statistical, econometric, ML & Plotly engine
│   ├── data_collection.R           ├── sarima_model.R       ├── random_forest.R
│   ├── data_cleaning.R             ├── sarimax_model.R      ├── xgboost_model.R
│   ├── exploratory_analysis.R      ├── var_model.R          ├── svr_model.R
│   ├── stationarity_tests.R        ├── vecm_model.R         ├── elastic_net.R
│   ├── feature_engineering.R       ├── model_evaluation.R   ├── forecasting.R
│   └── visualisations.R
├── python/                         # Python ML cross-verification & exact SHAP engine
│   ├── data_processing.py          ├── machine_learning.py
│   ├── model_evaluation.py         └── forecasting.py
├── scripts/                        # End-to-end reproducible execution pipeline
│   ├── 01_prepare_data.R           ├── 04_train_models.R
│   ├── 02_exploratory_analysis.R   ├── 05_evaluate_models.R
│   ├── 03_feature_engineering.R    ├── 06_generate_forecasts.R
│   └── generate_renv_lock.R
├── results/                        # Saved .rds models, evaluation CSVs, forecasts & figures
├── docs/                           # Methodology, data dictionary, model docs, deployment & refs
├── tests/                          # Automated unit & integration tests (testthat)
└── www/custom.css                  # Academic-editorial responsive stylesheet
```

---

## Installation & Quick Start

### Prerequisites
- **R `>= 4.3.0`** (verified on R 4.5.0)
- **Python `>= 3.11`** (verified on Python 3.13) for optional re-execution of the SHAP pipeline

### 1. Restore R Environment & Launch the Interactive Shiny Platform
```bash
git clone https://github.com/truthman25/nigeria-inflation-forecasting-ml.git
cd nigeria-inflation-forecasting-ml
```

In R:
```r
install.packages("renv")
renv::restore()
shiny::runApp(".", launch.browser = TRUE)
```

### 2. Reproduce the Full End-to-End Research Pipeline
```bash
Rscript scripts/01_prepare_data.R
Rscript scripts/02_exploratory_analysis.R
Rscript scripts/03_feature_engineering.R
Rscript scripts/04_train_models.R
Rscript scripts/05_evaluate_models.R

# Python ML cross-check & exact SHAP / PDP extraction
python -m venv .venv
.venv/Scripts/pip install -r requirements.txt
.venv/Scripts/python python/machine_learning.py
.venv/Scripts/python python/model_evaluation.py
.venv/Scripts/python python/forecasting.py

# Generate forward forecasts, scenarios & static figures
Rscript scripts/06_generate_forecasts.R

# Execute automated unit & integration tests
Rscript tests/run_tests.R
```

---

## Documentation Index

- [Statistical & ML Methodology](docs/methodology.md)
- [Variable Data Dictionary & 2025 Rebasing Audit](docs/data_dictionary.md)
- [Model Documentation & Diagnostics](docs/model_documentation.md)
- [Methodological Limitations & Caveats](docs/limitations.md)
- [Deployment Guide (Posit Connect Cloud & shinyapps.io)](docs/DEPLOYMENT.md)
- [Academic References & Provenance](docs/references.md)

---

## Citation

If you reference this project or its underlying published undergraduate study, please cite:

```bibtex
@article{yakubu2025modeling,
  title   = {Modeling and Forecasting Inflation Dynamics in Nigeria: A Time Series Approach},
  author  = {Yakubu, Nasiru and Abdulrahman, Habeeb R. and Abubakar, Adamu and Babando, Ikrimat A.},
  journal = {International Journal of Development Mathematics},
  volume  = {2},
  number  = {4},
  pages   = {075--085},
  year    = {2025},
  doi     = {10.62054/ijdm/0204.04}
}
```

## License

Released under the [MIT License](LICENSE).
