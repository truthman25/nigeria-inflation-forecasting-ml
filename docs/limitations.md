# Research Limitations & Methodological Caveats

Transparent documentation of methodological constraints is integral to statistically credible macroeconomic forecasting. Researchers, policymakers, and reviewers should weigh the following limitations when interpreting results from **Nigeria Inflation Forecasting 2.0**:

1. **2025 NBS CPI Rebasing Discontinuity (`2009 = 100` vs. `2024 = 100`):**
   - Nigeria's January 2025 CPI rebasing (COICOP 2018, 2023 expenditure weights) produced a `-7.19 pp` one-month discontinuity in Headline YoY inflation (`34.80%` in Dec 2024 to `27.61%` in Jan 2025).
   - Because official NBS back-casted monthly rebased CPI indices for 2010–2023 are not published via the CBN JSON API, primary cross-model evaluation is restricted to the measurement-consistent pre-rebasing panel (`Jan 2010 – Dec 2024`, $N = 180$). Live forecasts initiated from late 2026 rely on a mixed-base history and must be interpreted with heightened caution until a longer post-rebasing record accumulates.

2. **Partial Historical Coverage of Official Monthly PMS (Petrol) Retail Prices:**
   - Programmatically accessible official NBS Microdata Catalog 157 *PMS Price Watch* workbooks cover `November 2023 – May 2026` ($N = 29$ months).
   - Rather than fabricating or silently interpolating 2010–2023 retail pump prices, PMS is preserved with explicit `NA` values before November 2023 and excluded from 2010–2024 core model estimation. The platform provides a user CSV/Excel import hook so researchers with archived earlier NBS PMS tables can integrate them reproducibly, and models petrol price shocks explicitly in the Scenario Analysis module as a transparent sensitivity overlay.

3. **Unemployment Frequency Mismatch:**
   - Official Nigerian unemployment statistics (`World Bank SL.UEM.TOTL.ZS` / NBS labor force surveys) are available at annual/irregular frequency rather than monthly. They are stored in `data/processed/unemployment_annual.csv` and excluded from monthly regression to prevent artificial disaggregation bias.

4. **Official vs. Parallel-Market Exchange Rate Dualism:**
   - Prior to Nigeria's June 2023 exchange rate unification, official CBN exchange rates diverged substantially from parallel (BDC) market rates where a significant share of informal import pricing occurred. While official CBN USD rates are authoritative and consistently reported from 2001–2026, they understate pre-2023 effective FX pass-through during periods of acute FX rationing.

5. **Small-Sample Constraints for High-Dimensional Machine Learning:**
   - Monthly macroeconomic series (`N = 150–180` complete supervised rows) are modest compared with typical ML datasets. Nonlinear learners (Random Forest, XGBoost, SVR) face bias-variance trade-offs and can struggle during unprecedented structural shocks (such as the 2023–2024 twin FX unification and fuel subsidy removal) not represented in earlier training regimes. Target-change modeling ($\Delta_h y = y_{t+h} - y_t$) mitigates tree-extrapolation limits, and regularised regression (Elastic Net) plus econometric models provide essential variance control.

6. **Predictive Association vs. Structural Causality:**
   - Neither machine learning SHAP attributions, Granger causality tests, nor SARIMAX scenario projections establish structural economic causality. Scenario outputs are explicitly conditional projections under hypothetical exogenous paths, not guaranteed policy outcomes.

7. **Prediction Interval Calibration under Regime Shifts:**
   - Econometric intervals assume Gaussian white-noise innovations, while residual normality tests (Shapiro-Wilk, Jarque-Bera) confirm heavy-tailed macroeconomic shocks in Nigeria. Machine learning intervals are empirically calibrated from inner-validation residual dispersion and may under-cover during abrupt policy regime transitions.
