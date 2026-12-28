# Statistical, Econometric & Machine Learning Methodology

## 1. Research Objective & Continuity

**Nigeria Inflation Forecasting 2.0** extends the published undergraduate research study:
> Yakubu, N., Abdulrahman, H. R., Abubakar, A., & Babando, I. A. (2025). *Modeling and Forecasting Inflation Dynamics in Nigeria: A Time Series Approach.* International Journal of Development Mathematics (IJDM), 2(4), 75–85. DOI: `10.62054/ijdm/0204.04`.

Whereas the original study modeled monthly Nigerian headline inflation (`Jan 2015 – May 2024`, $N = 113$) univariately via `SARIMA(3,2,2)(0,0,2)[12]` (`AIC = 85.14`), Version 2.0 evaluates the core research question:

> **Does incorporating macroeconomic indicators improve the out-of-sample accuracy of monthly Nigerian inflation forecasts compared with univariate time-series benchmarks?**

---

## 2. Data Alignment, 2025 CPI Rebasing & Leakage Governance

1. **Consistent Measurement Base (`Jan 2010 – Dec 2024`, $N = 180$):**
   In January 2025, Nigeria's National Bureau of Statistics (NBS) rebased the CPI from `November 2009 = 100` to `2024 = 100` under COICOP 2018 (2023 weights), producing an abrupt one-month discontinuity (`-7.19 pp` headline, `-10.21 pp` food, `-3.91 pp` core). Primary comparative model evaluation is executed strictly on the measurement-consistent pre-rebasing panel (`Jan 2010 – Dec 2024`, zero missing observations across all 11 core indicators). The full official panel (`Jan 2010 – Nov 2026`, $N = 203$) retains an explicit `cpi_rebased_2025` indicator for live monitoring and forward projections.
2. **Food Inflation Target-Leakage Control:**
   Because Food CPI comprises >50% of Nigeria's Headline CPI basket, contemporaneous food inflation causes mechanical identity leakage. Primary Headline ML and econometric models **exclude** food inflation completely. Two supplementary experiments explicitly test:
   - **Core Inflation Forecasting (`core_inflation`):** Predicting non-farm core inflation using macroeconomic indicators + lagged food inflation spillover (zero identity overlap).
   - **Food-Lag Sensitivity Audit:** Measuring the empirical difference when lagged food inflation is added to Headline XGBoost models.
3. **Zero Fabrication & Frequency Discipline:**
   - Annual unemployment (`World Bank SL.UEM.TOTL.ZS`, 2000–2025) is stored in `data/processed/unemployment_annual.csv` and never artificially disaggregated to monthly.
   - Official NBS Catalog 157 *PMS Price Watch* monthly prices (`Nov 2023 – May 2026`, $N = 29$) retain explicit `NA` before Nov 2023 without silent interpolation.

---

## 3. Preliminary Time-Series Diagnostics

1. **Unit Root & Stationarity Battery (`R/stationarity_tests.R`):**
   - Augmented Dickey-Fuller (ADF), KPSS (level null), and Phillips-Perron (PP) tests across $d \in \{0, 1, 2\}$.
   - All core macroeconomic level series (`headline_inflation`, `core_inflation`, `food_inflation`, `log_fx_ngn_usd`, `log_m2_ngn_bn`, `mpr_pct`, `log_bonny_light_usd`, `log_brent_usd`, `log_reserves_usd_bn`) are $I(1)$: non-stationary in levels and stationary after first-differencing.
2. **Structural Break Testing (Bai-Perron & SupF):**
   - Multiple break segmentation (`strucchange::breakpoints`) and Andrews SupF test (`strucchange::Fstats`) detect statistically significant regime shifts ($p < 0.0001$) aligning with the 2016 FX/oil recession, 2020 COVID-19 supply shock, 2022–2023 pre-reform acceleration, and the Jan 2025 CPI rebasing transition.
3. **Johansen Cointegration Testing (`urca::ca.jo`):**
   - Trace and Max-Eigenvalue tests on the 5-variable $I(1)$ system `[headline_inflation, log_fx_ngn_usd, log_m2_ngn_bn, mpr_pct, log_bonny_light_usd]` reject $r = 0$ (`122.0 > 84.4` at 1%) and $r \le 1$ (`63.2 > 60.2` at 1%), failing to reject $r \le 2$ (`29.0 < 34.9` at 5%). This empirically confirms cointegration rank $r = 2$, justifying VECM alongside differenced VAR.

---

## 4. Direct Multi-Horizon Feature Engineering & Zero-Leakage Protocol

For horizons $h \in \{1, 3, 6, 12\}$ months, every supervised training row pairs the time-$t$ information set $\mathcal{F}_t$ (48 strictly backward-looking predictors: inflation lags $0, 1, 2, 3, 6, 12$, momentum & acceleration, right-aligned 3/6/12m rolling means and SDs, FX lags/volatility, M2 YoY/MoM growth lags, MPR level/changes and real policy rate proxy `mpr - y`, Bonny Light crude oil growth/volatility, foreign reserves growth, cyclical calendar Fourier terms `sin`/`cos`, and macro interaction terms) with the target change:

$$\Delta_h y_t = y_{t+h} - y_t, \qquad \hat{y}_{t+h \mid t} = y_t + \widehat{\Delta_h y}_t$$

Modeling $\Delta_h y_t$ prevents tree ensembles (Random Forest, XGBoost) from flat-topping below unprecedented high-inflation peaks during the 2023–2024 surge. All feature scalers (`StandardScaler` / `scale()`) and hyperparameter searches run strictly inside chronological inner validation slices within each training fold, enforcing `Target_Date <= origin` for every training observation so multi-step horizons never bleed into the test window.

---

## 5. Chronological Forecast Validation Protocol

Random train-test splitting is **strictly prohibited**. Evaluation comprises:

1. **Expanding-Window Time-Series Cross-Validation (`scripts/05_evaluate_models.R`):**
   24 chronological origins spaced every 2 months from December 2020 through November 2024 across horizons $h \in \{1, 3, 6, 12\}$, refitting every econometric and ML model strictly on data $\le T_k$.
2. **Untouched Chronological Holdout Test Year (`Jan 2024 – Dec 2024`, $N = 12$):**
   Every model trained strictly on data with `Target_Date <= Dec 2023` and scored on the unseen 2024 path.
3. **Evaluation Metrics:**
   - **MAE**: $\frac{1}{n}\sum |y_t - \hat{y}_t|$
   - **RMSE**: $\sqrt{\frac{1}{n}\sum (y_t - \hat{y}_t)^2}$
   - **MASE** (Hyndman & Koehler, 2006): $\text{MAE} / \frac{1}{T-12}\sum_{t=13}^T |y_t - y_{t-12}|$ (denominator computed strictly on training series)
   - **sMAPE**: $\frac{100}{n}\sum \frac{|y_t - \hat{y}_t|}{(|y_t| + |\hat{y}_t|)/2}$
   - **MAPE**: $\frac{100}{n}\sum \left|\frac{y_t - \hat{y}_t}{y_t}\right|$
4. **Diebold-Mariano Tests (`forecast::dm.test`):**
   HAC-adjusted squared-error equal predictive accuracy tests comparing every candidate model against the Historical Published Benchmark `SARIMA(3,2,2)(0,0,2)[12]` at each horizon.
