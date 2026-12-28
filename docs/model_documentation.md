# Model Documentation & Technical Specifications

Every model implemented in **Nigeria Inflation Forecasting 2.0** has a single authoritative implementation, explicit theoretical assumptions, transparent parameter selection, residual/stability diagnostics, saved model artifacts, and documented limitations.

---

## 1. Univariate Time-Series Models (`R/sarima_model.R`)

### A. Historical Benchmark: `SARIMA(3,2,2)(0,0,2)[12]`
- **Provenance:** Exact specification published in Yakubu et al. (2025, IJDM, DOI `10.62054/ijdm/0204.04`) and Abdulrahman (2024).
- **Theory & Assumptions:** Box-Jenkins linear Gaussian seasonal autoregressive integrated moving average with double non-seasonal differencing ($d = 2$) and seasonal moving-average terms at lags 12 and 24. Assumes white-noise homoskedastic innovations after differencing.
- **Verification:** On the original Jan 2015 – May 2024 dataset ($N = 113$), reproduces `AIC = 85.14`, `AICc = 86.55`, `BIC = 106.82`, $\log L = -34.57$, $\hat{\sigma}^2 = 0.1087$.
- **Limitations:** Purely univariate; $d = 2$ implies quadratic forecast error variance growth at medium/long horizons ($h = 6, 12$).

### B. Automatic Non-Seasonal `ARIMA(p,d,q)` & Seasonal `SARIMA(p,d,q)(P,D,Q)[12]`
- **Parameter Selection:** Hyndman-Khandakar algorithm (`forecast::auto.arima`) minimizing finite-sample corrected `AICc` strictly on each chronological training window.
- **Diagnostics:** Ljung-Box autocorrelation (lags 12 & 24, `fitdf`-adjusted), squared-residual ARCH-LM portmanteau, Shapiro-Wilk, and Jarque-Bera normality tests.

---

## 2. Multivariate Econometric Models

### C. Dynamic Regression with SARIMA Errors (`SARIMAX`, `R/sarimax_model.R`)
- **Specification:** $y_t = \beta^\top \tilde{X}_t + \eta_t$, where $\tilde{X}_t$ are training-standardized monthly macroeconomic drivers (`fx_ngn_usd_mom_pct`, `m2_yoy_pct`, `mpr_pct`, `bonny_light_mom_pct`, `reserves_usd_bn_mom_pct`) and $\eta_t \sim \text{SARIMA}(p,d,q)(P,D,Q)_{12}$.
- **Handling Future Exogenous Availability:**
  - *Unconditional Evaluation:* Auxiliary univariate `auto.arima` models are fitted to each exogenous variable strictly on the training window to project $\hat{X}_{T+1:T+h}$ — guaranteeing zero look-ahead bias.
  - *Conditional Scenario Analysis:* Accepts explicit user-specified exogenous shock paths (`Baseline`, `Adverse`, `Favourable`, `Custom`).
- **In-Sample Evidence (2010–2024):** Achieves `AIC = 299.1`, `BIC = 331.0`, outperforming univariate `Auto-SARIMA` (`AIC = 313.2`, `BIC = 339.0`) and `Benchmark SARIMA` (`AIC = 316.0`, `BIC = 341.4`).

### D. Vector Autoregression (`VAR`, `R/var_model.R`)
- **System:** $Z_t = [\text{headline\_inflation}, \log(\text{FX}), \log(\text{M2}), \text{MPR}, \log(\text{Bonny Light})]^\top$.
- **Stationarity & Estimation:** Because ADF/KPSS tests confirm all five series are $I(1)$, VAR is estimated in stationary first differences $\Delta Z_t$, lag order $p$ is chosen by Schwarz Criterion `SC(n)` (with stability fallback ensuring all companion eigenvalues satisfy $|\lambda| < 1$), and multi-step forecasts are cumulatively integrated back to inflation levels.
- **Diagnostics:** Adjusted multivariate Portmanteau test, multivariate ARCH-LM, multivariate Jarque-Bera, pairwise Granger causality tests, and 12-month bootstrapped orthogonalized Impulse Response Functions (IRFs).

### E. Vector Error Correction Model (`VECM`, `R/vecm_model.R`)
- **Gating Condition:** Estimated **only** when the Johansen trace test (`urca::ca.jo`, `ecdet = "const"`) confirms $0 < r < k$ at 5% significance on the active training sample.
- **Empirical Justification:** On the 2010–2024 consistent panel, Johansen trace confirms $r = 2$ cointegrating vectors at 1% and 5% significance; level forecasts are computed via `vars::vec2var()`.
- **Limitations:** Sensitive to structural breaks in long-run equilibrium relationships (e.g., 2023 FX float).

---

## 3. Regularised Regression & Machine Learning Models

All four learners operate in **direct multi-horizon mode** ($h \in \{1, 3, 6, 12\}$), predicting $\Delta_h y_t = y_{t+h} - y_t$ from 48 zero-leakage predictors (`R/feature_engineering.R`) and reconstructing $\hat{y}_{t+h} = y_t + \widehat{\Delta_h y}_t$. Empirical 80%/95% prediction intervals are calibrated from chronological inner-validation residual dispersion.

### F. Elastic Net (`R/elastic_net.R` + `python/machine_learning.py`)
- **Foundation:** Penalised linear regression minimizing $\frac{1}{2n}\|y - X\beta\|_2^2 + \lambda \left(\frac{1-\alpha}{2}\|\beta\|_2^2 + \alpha \|\beta\|_1\right)$, combining Ridge shrinkage (collinearity resistance across correlated macro lags) with Lasso sparsity.
- **Tuning:** Grid over $\alpha \in \{0.0, 0.2, 0.5, 0.8, 1.0\}$ and full $\lambda$ path selected strictly on chronological inner-validation RMSE (R) or `TimeSeriesSplit` (Python).

### G. Random Forest (`R/random_forest.R` + `python/machine_learning.py`)
- **Foundation:** Bagged ensemble of de-correlated regression trees (`ranger` in R, `RandomForestRegressor` in Python) capturing nonlinear threshold and interaction effects.
- **Tuning:** `mtry` / `max_features` and `min.node.size` / `min_samples_leaf` tuned chronologically inside training data.
- **Interpretability:** Permutation variable importance (R) and exact `TreeExplainer` SHAP values + 1D Partial Dependence profiles (Python).

### H. Extreme Gradient Boosting (`XGBoost`, `R/xgboost_model.R` + `python/machine_learning.py`)
- **Foundation:** Regularised additive gradient-boosted trees with L2 leaf shrinkage (`reg_lambda`), subsampling (`0.8`), column subsampling, and shallow tree depths (`max_depth` $\in \{2, 3, 4\}$) to control variance on monthly macroeconomic sample sizes.
- **Interpretability:** Gain importance (R), exact `TreeExplainer` global & per-observation SHAP distributions, local latest-origin SHAP breakdowns, and 1D Partial Dependence profiles (Python).

### I. Support Vector Regression (`SVR`, `R/svr_model.R` + `python/machine_learning.py`)
- **Foundation:** $\varepsilon$-insensitive kernel regression with Radial Basis Function (RBF) kernel (`kernlab::ksvm` in R, `sklearn.svm.SVR` in Python), robust to isolated outlier shocks via linear L1 loss outside the $\varepsilon$-tube.
- **Preprocessing & Tuning:** Feature standardization strictly fit on training folds; cost $C \in \{0.5, 1, 3, 10\}$ and $\varepsilon \in \{0.05, 0.1, 0.2\}$ tuned via chronological inner validation.
