# Data Dictionary & Variable Provenance

This document records every dependent and explanatory macroeconomic variable investigated in **Nigeria Inflation Forecasting 2.0**, specifying economic rationale, institutional source, frequency, measurement unit, historical coverage, missingness audit, and exact mathematical transformations.

> **Data Integrity Policy:** Zero observations are fabricated, and zero missing observations are silently interpolated. Annual variables are never artificially converted into monthly observations.

---

## 1. Dependent & CPI Component Variables

| Variable (`column`) | Economic Justification | Source Institution | Frequency | Unit | Observed Coverage | Missing (2010–2026 / Pre-2025 Base) | Transformation Applied |
|---|---|---|---|---|---|---|---|
| **Headline Inflation** (`headline_inflation`) | Primary dependent variable measuring annual percentage change in the national all-items Consumer Price Index (CPI). | Central Bank of Nigeria (CBN) / National Bureau of Statistics (NBS) (`GetAllInflationRates`) | Monthly | % (YoY) | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 | Levels ($y_t$); MoM pp change ($\Delta y_t$); multi-horizon change ($\Delta_h y = y_{t+h} - y_t$); lags $1, 2, 3, 6, 12$; trailing rolling mean & SD ($3, 6, 12$m). |
| **Core Inflation** (`core_inflation`) | All Items Less Farm Produce YoY inflation. Strips volatile agricultural shocks; serves as target in the separate Core Inflation forecasting experiment (zero food identity leakage). | CBN / NBS (`GetAllInflationRates`, `allItemsLessFrmProdYearOn`) | Monthly | % (YoY) | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 | Levels; MoM pp change; direct horizon target $\Delta_h \text{core}$ in Core Inflation experiment. |
| **Core Excl. Energy** (`core_ex_energy_inflation`) | All Items Less Farm Produce and Energy YoY inflation; measures underlying demand-pull persistence. | CBN / NBS (`allItemsLessFrmProdAndEnergyYearOn`) | Monthly | % (YoY) | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 | Exploratory & robustness reference. |
| **Food Inflation** (`food_inflation`) | Food CPI YoY inflation (>50% of Nigeria's CPI weight). **Excluded** from primary Headline ML predictors to eliminate component target leakage; evaluated separately as a lagged second-round spillover into Core Inflation and in an explicit leakage sensitivity audit. | CBN / NBS (`foodYearOn`) | Monthly | % (YoY) | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 | Levels; MoM pp change; `food_core_spread_pp = food - core`. |

---

## 2. Explanatory Macroeconomic Variables

| # | Variable (`column`) | Economic Justification | Source Institution | Frequency | Unit | Observed Coverage | Missing (2010–2026 / Pre-2025 Base) | Transformation Applied |
|---|---|---|---|---|---|---|---|---|
| 1 | **Official Exchange Rate** (`fx_ngn_usd`) | Exchange rate pass-through (ERPT): Naira depreciation directly increases import prices for food, refined fuel, industrial inputs, and transport costs in Nigeria's import-dependent economy. | Central Bank of Nigeria (`GetAllExchangeRates`, USD daily rates aggregated to monthly mean & EOM) | Daily -> Monthly | NGN per 1 USD | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 | Natural log (`log_fx_ngn_usd`) for VAR/VECM; MoM % & YoY % depreciation; lags ($1, 3$m); rolling 3m mean & 6m volatility. |
| 2 | **PMS / Petrol Retail Price** (`pms_price_ngn`) | Energy and logistics cost-push channel: domestic petrol pricing drives nationwide food transportation, power generation, and retail margins—especially post-May 2023 subsidy removal. | National Bureau of Statistics (NBS Microdata Catalog 157, *PMS Price Watch* official Excel workbooks) | Monthly | NGN per Litre | Nov 2023 – May 2026 ($N = 29$ observed) | 174 (85.7%) / 166 | Retained strictly as observed (`NA` prior to Nov 2023; **not** back-filled/interpolated). Excluded from 2010–2024 full-history estimation; incorporated in Data Explorer, recent shock analysis, Scenario Analysis overlay, and user CSV/Excel import hook. |
| 3 | **Broad Money Supply (M2)** (`m2_ngn_bn`) | Monetary channel (Quantity Theory / Monetarist transmission): persistent broad money expansion outpacing real output growth fuels demand-pull and liquidity-driven inflation with a 3–12 month lag. | Central Bank of Nigeria (`GetAllMoneyAndCreditStats`, genuine monthly records `tmonth %in% 1:12`, NGN millions converted to billions) | Monthly | NGN Billions | Jan 2010 – Nov 2026 ($N = 202$; 1 missing month in post-2025 record) | 1 (0.5%) / 0 | Natural log (`log_m2_ngn_bn`) for VAR/VECM; MoM % & YoY % growth (`m2_yoy_pct`); lags ($3, 6$m); trailing 6m rolling mean. |
| 4 | **Monetary Policy Rate (MPR)** (`mpr_pct`) | Central bank policy instrument signaling monetary tightening/easing, influencing commercial lending rates, credit expansion, and inflation expectations. | Central Bank of Nigeria (`GetAllMoneyMarketIndicators`) | Monthly | % per annum | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 | Levels; 1m, 3m, 12m pp changes; ex-post real policy rate proxy (`real_mpr_proxy = mpr_pct - headline_inflation`). |
| 5 | **Treasury Bill Rate** (`tbill_rate_pct`) | Market-clearing short-term interest rate capturing actual liquidity transmission beyond headline MPR announcements. | Central Bank of Nigeria (`GetAllMoneyMarketIndicators`) | Monthly | % per annum | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 | Levels (ML feature & exploratory liquidity gauge). |
| 6a | **Crude Oil Price — Bonny Light** (`bonny_light_usd`) | Nigeria's flagship export crude benchmark governing fiscal revenues, FX inflows, external balance, and imported energy cost dynamics. | Central Bank of Nigeria (`GetAllCrudeOilPrices`) | Monthly | USD per barrel | Jan 2010 – Oct 2026 ($N = 202$; Nov 2026 not yet published) | 1 (0.5%) / 0 | Natural log (`log_bonny_light_usd`); MoM % & YoY % change; lag 3m; 6m rolling volatility. |
| 6b | **Crude Oil Price — International Brent** (`brent_usd`) | Global crude benchmark verifying external oil-price concordance with CBN Bonny Light ($r > 0.99$). | World Bank Commodity Markets Pink Sheet (`CMO-Historical-Data-Monthly.xlsx`) | Monthly | USD per barrel | Jan 2010 – Dec 2024 ($N = 180$) | 23 (11.3%) / 0 | Natural log (`log_brent_usd`); MoM % & YoY % change. |
| 7 | **External / Foreign Reserves** (`reserves_usd_bn`) | External buffer supporting CBN FX market intervention capacity and sovereign risk premia; reserve drawdowns typically precede exchange rate pressures and imported inflation. | Central Bank of Nigeria (`GetAllReserves`, daily gross USD converted to billions and aggregated to monthly mean & EOM) | Daily -> Monthly | USD Billions | Jan 2010 – Nov 2026 ($N = 203$) | 0 / 0 | Natural log (`log_reserves_usd_bn`); MoM % & YoY % change; lag 3m. |
| 8 | **Unemployment Rate** (`unemployment_rate_pct`) | Phillips-curve labor-market slack indicator. **Frequency limitation:** official historical series is annual/irregular rather than monthly. | World Bank Open Data (`SL.UEM.TOTL.ZS`, ILOSTAT / NBS modeled estimates) | **Annual** | % of total labor force | 2000 – 2025 ($N = 26$ annual obs) | 0 (annual) | Stored strictly in `data/processed/unemployment_annual.csv`. **Excluded** from monthly econometric/ML regression to avoid artificial disaggregation/interpolation bias. |

---

## 3. Compatibility Audit: Original Study & 2025 CPI Rebasing

### A. Alignment with Original Published Study (Yakubu et al., 2025)
Comparing `data/raw/original_ug_inflation_2015_2024.csv` (`Jan 2015 – May 2024`, $N = 113$) against live CBN `GetAllInflationRates`:
- **Matched observations:** `113 / 113`
- **Maximum absolute difference:** `0.0000` percentage points
- **Conclusion:** Complete historical consistency with the published undergraduate research.

### B. Nigeria's January 2025 CPI Rebasing Discontinuity
In January 2025, NBS rebased the CPI from `November 2009 = 100` to `2024 = 100` (weight reference year 2023, COICOP 2018 classification covering 13 divisions and 934 varieties). Inspection of `data/processed/cpi_rebasing_2025_audit.csv` reveals an abrupt, mechanical level break between December 2024 and January 2025:

| Series | Dec 2024 (`2009 = 100` base) | Jan 2025 (`2024 = 100` base) | 1-Month Discontinuity | MoM Z-Score |
|---|---:|---:|---:|---:|
| Headline Inflation (%) | `34.80%` | `27.61%` | `-7.19 pp` | `-7.84` |
| Food Inflation (%) | `39.84%` | `29.63%` | `-10.21 pp` | `-7.57` |
| Core Inflation (%) | `28.40%` | `24.49%` | `-3.91 pp` | `-4.45` |

**Methodological Decision:**
1. No artificial splicing or retroactive rescaling is invented without official NBS back-casted CPI index numbers.
2. Primary out-of-sample model comparison (expanding-window CV and untouched 2024 holdout) is executed on the **consistent `2009 = 100` base panel (`Jan 2010 – Dec 2024`, $N = 180$, zero missing values across all 11 core indicators)**.
3. The full series (`Jan 2010 – Nov 2026`, $N = 203$) retains an explicit binary indicator (`cpi_rebased_2025 = 1` from Jan 2025 onward) and is analyzed transparently for live monitoring and forward projections with explicit structural-break disclaimers.
