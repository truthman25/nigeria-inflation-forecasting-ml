# Data Directory — Nigeria Inflation Forecasting 2.0

This directory strictly separates **immutable raw institutional downloads** (`data/raw/`) from **reproducibly cleaned, aligned analytical datasets** (`data/processed/`).

## Provenance & Integrity Rules

1. **Never edit files inside `data/raw/`**. Every file in `data/raw/` is a verbatim download from an official institutional source (or the unmodified original undergraduate CSV) logged in `data/raw/download_manifest.csv`.
2. **Zero fabricated data & zero silent interpolation**. Missing observations remain explicit `NA` values in `data/processed/`.
3. **Frequency discipline**. Annual unemployment (`SL.UEM.TOTL.ZS`, World Bank / ILOSTAT / NBS) is stored strictly in `data/processed/unemployment_annual.csv` and is **never** disaggregated into artificial monthly observations.
4. **2025 CPI Rebasing Transparency**. In January 2025, NBS rebased Nigeria's CPI from `Nov 2009 = 100` to `2024 = 100` (COICOP 2018), creating a mechanical discontinuity (`-7.19 pp` in headline YoY, `-10.21 pp` in food YoY, `-3.91 pp` in core YoY). Accordingly:
   - `data/processed/nigeria_macro_monthly.csv` preserves the full official record (`Jan 2010 – Nov 2026`, $N = 203$) with an explicit `cpi_rebased_2025` regime indicator.
   - `data/processed/nigeria_macro_monthly_pre2025_base.csv` provides the consistent pre-rebasing `2009 = 100` panel (`Jan 2010 – Dec 2024`, $N = 180$, zero missingness across all core monthly series) used for primary out-of-sample comparative model evaluation.

## Raw Sources (`data/raw/`)

| File | Source Institution | Coverage | Frequency |
|---|---|---|---|
| `original_ug_inflation_2015_2024.csv` | CBN (Original UG Study, Yakubu et al. 2025) | Jan 2015 – May 2024 | Monthly |
| `cbn_inflation_raw.json` | Central Bank of Nigeria (`GetAllInflationRates`) | Jan 2003 – Nov 2026 | Monthly |
| `cbn_money_market_raw.json` | Central Bank of Nigeria (`GetAllMoneyMarketIndicators`) | Jan 2006 – Nov 2026 | Monthly |
| `cbn_money_credit_raw.json` | Central Bank of Nigeria (`GetAllMoneyAndCreditStats`) | Monthly 2006 – Nov 2026 | Monthly |
| `cbn_exchange_rates_raw.json` | Central Bank of Nigeria (`GetAllExchangeRates`) | Dec 2001 – Dec 2026 | Daily -> Monthly |
| `cbn_reserves_raw.json` | Central Bank of Nigeria (`GetAllReserves`) | Apr 2006 – Dec 2026 | Daily -> Monthly |
| `cbn_crude_oil_raw.json` | Central Bank of Nigeria (`GetAllCrudeOilPrices`) | Jan 2006 – Oct 2026 | Monthly |
| `wb_cmo_monthly_raw.xlsx` | World Bank Commodity Markets Pink Sheet | Jan 1960 – Dec 2024 | Monthly |
| `wb_unemployment_annual_raw.json` | World Bank Open Data (`SL.UEM.TOTL.ZS`) | 2000 – 2025 | Annual |
| `nbs_pms/` & `nbs_pms_extracted_raw.csv` | NBS Microdata Catalog 157 (PMS Price Watch) | Nov 2023 – May 2026 | Monthly (29 obs) |

## Regenerating Processed Data

```bash
Rscript scripts/01_prepare_data.R
Rscript scripts/03_feature_engineering.R
```
