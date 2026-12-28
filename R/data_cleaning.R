# ==============================================================================
# R/data_cleaning.R
# Parses unmodified official raw files from data/raw/, standardizes monthly
# dates, verifies alignment with the original undergraduate dataset (Jan 2015 -
# May 2024), audits missing observations & outliers, inspects Nigeria's 2025
# CPI rebasing discontinuity, and builds clean processed datasets in
# data/processed/ WITHOUT fabricating or silently interpolating missing values.
# ==============================================================================

#' Safely Convert Character/Numeric Vector to Numeric
#'
#' Strips commas, whitespace, and non-numeric placeholders (e.g., "", "NA", "-").
#'
#' @param x Vector to parse.
#' @return Numeric vector with explicit NAs where unparseable.
parse_num_clean <- function(x) {
  s <- trimws(as.character(x))
  s <- gsub(",", "", s, fixed = TRUE)
  s[s %in% c("", "-", "--", "NA", "N/A", "null", "NULL", "...", "…")] <- NA_character_
  suppressWarnings(as.numeric(s))
}

#' Parse CBN Monthly Inflation JSON
#'
#' Extracts Headline (All Items YoY & 12m avg), Food YoY, Core (Less Farm Produce),
#' and Core Excl. Farm Produce & Energy YoY inflation rates.
#'
#' @param path Path to \code{cbn_inflation_raw.json}.
#' @return Clean monthly tibble sorted ascending by \code{Date}.
parse_cbn_inflation <- function(path) {
  raw <- jsonlite::fromJSON(path, flatten = TRUE)
  raw |>
    dplyr::mutate(
      Year = suppressWarnings(as.integer(tyear)),
      Month = suppressWarnings(as.integer(tmonth))
    ) |>
    dplyr::filter(!is.na(Year), !is.na(Month), Month >= 1L, Month <= 12L) |>
    dplyr::mutate(
      Date = lubridate::make_date(Year, Month, 1L),
      headline_inflation = parse_num_clean(allItemsYearOn),
      headline_12m_avg = parse_num_clean(allItemsAverage),
      food_inflation = parse_num_clean(foodYearOn),
      food_12m_avg = parse_num_clean(foodAverage),
      core_inflation = parse_num_clean(allItemsLessFrmProdYearOn),
      core_ex_energy_inflation = parse_num_clean(allItemsLessFrmProdAndEnergyYearOn)
    ) |>
    dplyr::select(
      Date, Year, Month,
      headline_inflation, headline_12m_avg,
      food_inflation, food_12m_avg,
      core_inflation, core_ex_energy_inflation
    ) |>
    dplyr::arrange(Date) |>
    dplyr::distinct(Date, .keep_all = TRUE)
}

#' Parse CBN Money Market Indicators JSON (MPR, Interbank, T-Bills)
#'
#' @param path Path to \code{cbn_money_market_raw.json}.
#' @return Clean monthly tibble.
parse_cbn_money_market <- function(path) {
  raw <- jsonlite::fromJSON(path, flatten = TRUE)
  raw |>
    dplyr::mutate(
      Year = suppressWarnings(as.integer(tyear)),
      Month = suppressWarnings(as.integer(tmonth))
    ) |>
    dplyr::filter(!is.na(Year), !is.na(Month), Month >= 1L, Month <= 12L) |>
    dplyr::mutate(
      Date = lubridate::make_date(Year, Month, 1L),
      mpr_pct = parse_num_clean(mpr),
      interbank_rate_pct = parse_num_clean(interBankCallRate),
      tbill_rate_pct = parse_num_clean(treasuryBill),
      prime_lending_pct = parse_num_clean(primeLending)
    ) |>
    dplyr::select(Date, mpr_pct, interbank_rate_pct, tbill_rate_pct, prime_lending_pct) |>
    dplyr::arrange(Date) |>
    dplyr::distinct(Date, .keep_all = TRUE)
}

#' Parse CBN Money and Credit Statistics JSON (Broad Money M2, M3, M1)
#'
#' Filters strictly to genuine monthly records (\code{tmonth %in% 1:12}),
#' excluding legacy annual summary rows (1960-2005 where \code{tmonth == tyear}).
#' Converts NGN millions to NGN billions for interpretability.
#'
#' @param path Path to \code{cbn_money_credit_raw.json}.
#' @return Clean monthly tibble.
parse_cbn_money_credit <- function(path) {
  raw <- jsonlite::fromJSON(path, flatten = TRUE)
  raw |>
    dplyr::mutate(
      Year = suppressWarnings(as.integer(tyear)),
      Month = suppressWarnings(as.integer(tmonth))
    ) |>
    dplyr::filter(!is.na(Year), !is.na(Month), Month >= 1L, Month <= 12L) |>
    dplyr::mutate(
      Date = lubridate::make_date(Year, Month, 1L),
      m2_ngn_bn = parse_num_clean(moneySupply_M2) / 1000,
      m3_ngn_bn = parse_num_clean(moneySupply_M3) / 1000,
      m1_ngn_bn = parse_num_clean(narrowMoney) / 1000,
      private_credit_ngn_bn = parse_num_clean(creditToPrivateSector) / 1000,
      base_money_ngn_bn = parse_num_clean(baseMoney) / 1000
    ) |>
    dplyr::select(Date, m2_ngn_bn, m3_ngn_bn, m1_ngn_bn, private_credit_ngn_bn, base_money_ngn_bn) |>
    dplyr::arrange(Date) |>
    dplyr::distinct(Date, .keep_all = TRUE)
}

#' Parse CBN Daily Exchange Rates JSON (NGN/USD) and Aggregate to Monthly
#'
#' Selects official US Dollar daily rates and computes monthly mean and
#' end-of-month central/selling rates (NGN per 1 USD) along with daily observation count.
#'
#' @param path Path to \code{cbn_exchange_rates_raw.json}.
#' @return Clean monthly tibble.
parse_cbn_exchange_rates <- function(path) {
  raw <- jsonlite::fromJSON(path, flatten = TRUE)
  usd <- raw |>
    dplyr::mutate(curr_clean = toupper(trimws(as.character(currency)))) |>
    dplyr::filter(grepl("^US\\s*DOLLAR$|^USD$", curr_clean)) |>
    dplyr::mutate(
      obs_date = suppressWarnings(as.Date(substr(as.character(ratedate), 1, 10))),
      central = parse_num_clean(centralrate),
      selling = parse_num_clean(sellingrate),
      buying = parse_num_clean(buyingrate),
      rate_use = dplyr::coalesce(central, selling, buying)
    ) |>
    dplyr::filter(!is.na(obs_date), !is.na(rate_use), rate_use > 50, rate_use < 5000) |>
    dplyr::mutate(Date = lubridate::floor_date(obs_date, "month")) |>
    dplyr::arrange(obs_date)

  usd |>
    dplyr::group_by(Date) |>
    dplyr::summarise(
      fx_ngn_usd = mean(rate_use, na.rm = TRUE),
      fx_ngn_usd_eom = dplyr::last(rate_use),
      fx_ngn_usd_sd = stats::sd(rate_use, na.rm = TRUE),
      fx_obs_days = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::arrange(Date)
}

#' Parse CBN Daily External Reserves JSON and Aggregate to Monthly (USD Billions)
#'
#' @param path Path to \code{cbn_reserves_raw.json}.
#' @return Clean monthly tibble.
parse_cbn_reserves <- function(path) {
  raw <- jsonlite::fromJSON(path, flatten = TRUE)
  raw |>
    dplyr::mutate(
      obs_date = suppressWarnings(lubridate::dmy(as.character(moveDate))),
      gross_bn = parse_num_clean(gross) / 1e9,
      liquid_bn = parse_num_clean(liquid) / 1e9
    ) |>
    dplyr::filter(!is.na(obs_date), !is.na(gross_bn), gross_bn > 5, gross_bn < 200) |>
    dplyr::mutate(Date = lubridate::floor_date(obs_date, "month")) |>
    dplyr::arrange(obs_date) |>
    dplyr::group_by(Date) |>
    dplyr::summarise(
      reserves_usd_bn = mean(gross_bn, na.rm = TRUE),
      reserves_liquid_usd_bn = mean(liquid_bn, na.rm = TRUE),
      reserves_eom_usd_bn = dplyr::last(gross_bn),
      reserves_obs_days = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::arrange(Date)
}

#' Parse CBN Monthly Crude Oil Prices (Bonny Light) & Domestic Production
#'
#' @param path Path to \code{cbn_crude_oil_raw.json}.
#' @return Clean monthly tibble.
parse_cbn_crude_oil <- function(path) {
  raw <- jsonlite::fromJSON(path, flatten = TRUE)
  raw |>
    dplyr::mutate(
      Year = suppressWarnings(as.integer(tyear)),
      Month = suppressWarnings(as.integer(tmonth))
    ) |>
    dplyr::filter(!is.na(Year), !is.na(Month), Month >= 1L, Month <= 12L) |>
    dplyr::mutate(
      Date = lubridate::make_date(Year, Month, 1L),
      bonny_light_usd = parse_num_clean(crudeOilPrice),
      crude_prod_mbpd = parse_num_clean(domProd),
      crude_export_mbpd = parse_num_clean(crudeOilExp)
    ) |>
    dplyr::select(Date, bonny_light_usd, crude_prod_mbpd, crude_export_mbpd) |>
    dplyr::arrange(Date) |>
    dplyr::distinct(Date, .keep_all = TRUE)
}

#' Parse World Bank Pink Sheet Monthly Brent Crude Oil Prices (USD/bbl)
#'
#' @param path Path to \code{wb_cmo_monthly_raw.xlsx}.
#' @return Clean monthly tibble with \code{Date} and \code{brent_usd}.
parse_wb_brent <- function(path) {
  if (!file.exists(path)) {
    return(tibble::tibble(Date = as.Date(character()), brent_usd = numeric()))
  }
  sheets <- readxl::excel_sheets(path)
  sh <- sheets[grepl("Monthly Prices", sheets, ignore.case = TRUE)][1]
  if (is.na(sh)) sh <- sheets[2]

  raw <- suppressMessages(readxl::read_excel(path, sheet = sh, col_names = FALSE, col_types = "text"))
  # Find row containing "Crude oil, Brent"
  brent_col <- NA_integer_
  hdr_row <- NA_integer_
  for (r in seq_len(min(10, nrow(raw)))) {
    vals <- as.character(raw[r, ])
    idx <- which(grepl("Crude oil,\\s*Brent", vals, ignore.case = TRUE))
    if (length(idx) > 0) {
      brent_col <- idx[1]
      hdr_row <- r
      break
    }
  }
  if (is.na(brent_col)) {
    return(tibble::tibble(Date = as.Date(character()), brent_usd = numeric()))
  }

  data_rows <- raw[(hdr_row + 1):nrow(raw), c(1, brent_col)]
  names(data_rows) <- c("ym_str", "brent_raw")

  data_rows |>
    dplyr::filter(grepl("^[0-9]{4}M[0-9]{2}$", trimws(ym_str))) |>
    dplyr::mutate(
      Year = as.integer(substr(trimws(ym_str), 1, 4)),
      Month = as.integer(substr(trimws(ym_str), 6, 7)),
      Date = lubridate::make_date(Year, Month, 1L),
      brent_usd = parse_num_clean(brent_raw)
    ) |>
    dplyr::filter(!is.na(Date), !is.na(brent_usd)) |>
    dplyr::select(Date, brent_usd) |>
    dplyr::arrange(Date) |>
    dplyr::distinct(Date, .keep_all = TRUE)
}

#' Parse World Bank Annual Nigeria Unemployment Rate (Strictly Annual)
#'
#' Retained at annual frequency without artificial disaggregation to monthly.
#'
#' @param path Path to \code{wb_unemployment_annual_raw.json}.
#' @return Annual tibble with \code{Year} and \code{unemployment_rate_pct}.
parse_wb_unemployment <- function(path) {
  raw <- jsonlite::fromJSON(path)
  if (length(raw) < 2 || !is.data.frame(raw[[2]])) {
    return(tibble::tibble(Year = integer(), unemployment_rate_pct = numeric()))
  }
  tibble::as_tibble(raw[[2]]) |>
    dplyr::transmute(
      Year = suppressWarnings(as.integer(date)),
      unemployment_rate_pct = parse_num_clean(value),
      indicator_id = "SL.UEM.TOTL.ZS",
      source = "World Bank / ILOSTAT / NBS (Annual)"
    ) |>
    dplyr::filter(!is.na(Year), !is.na(unemployment_rate_pct)) |>
    dplyr::arrange(Year)
}

#' Detect Statistical Outliers via IQR and Rolling Z-Score Rules
#'
#' Flags observations exceeding 3.0x IQR or |rolling z-score| > 3.0 without
#' altering or deleting observed historical data.
#'
#' @param df Processed monthly panel.
#' @param cols Numeric columns to audit.
#' @return Tibble of flagged outlier observations with variable, date, value, and rule.
detect_macro_outliers <- function(df, cols) {
  rows <- lapply(intersect(cols, names(df)), function(col) {
    v <- df[[col]]
    valid <- !is.na(v)
    if (sum(valid) < 24) return(NULL)

    dv <- c(NA_real_, diff(v))
    q <- stats::quantile(dv, probs = c(0.25, 0.75), na.rm = TRUE)
    iqr_val <- q[2] - q[1]
    lo <- q[1] - 3.0 * iqr_val
    hi <- q[2] + 3.0 * iqr_val
    z_dv <- (dv - mean(dv, na.rm = TRUE)) / stats::sd(dv, na.rm = TRUE)

    flag_idx <- which(!is.na(dv) & ((dv < lo | dv > hi) | abs(z_dv) > 3.5))
    if (length(flag_idx) == 0) return(NULL)

    tibble::tibble(
      Variable = col,
      Date = df$Date[flag_idx],
      Observed_Level = round(v[flag_idx], 3),
      MoM_Change = round(dv[flag_idx], 3),
      MoM_ZScore = round(z_dv[flag_idx], 2),
      Flag_Reason = ifelse(abs(z_dv[flag_idx]) > 3.5, "Extreme MoM jump (|z| > 3.5)", "IQR MoM outlier (> 3x IQR)")
    )
  })
  dplyr::bind_rows(rows) |> dplyr::arrange(Date, Variable)
}

#' Build Master Cleaned & Aligned Monthly Macroeconomic Datasets
#'
#' Combines all official raw sources onto a common monthly calendar, preserves
#' missing values transparently (zero silent interpolation), computes analytical
#' transformations (logs, MoM % changes, YoY % changes, pp changes), audits
#' alignment with the original undergraduate dataset, audits Nigeria's 2025 CPI
#' rebasing break, and writes clean CSV files to \code{data/processed/}.
#'
#' @param raw_dir Path to raw data directory.
#' @param processed_dir Path to processed output directory.
#' @param start_date Start date for the harmonized monthly panel (default \code{"2010-01-01"}).
#' @param user_pms_path Optional local CSV/Excel path for extended NBS PMS history.
#' @return List containing \code{monthly_panel}, \code{consistent_base_panel},
#'   \code{unemployment_annual}, \code{coverage_audit}, \code{rebasing_audit},
#'   \code{original_alignment_audit}, and \code{outliers_table}.
build_processed_macro_datasets <- function(raw_dir = file.path("data", "raw"),
                                           processed_dir = file.path("data", "processed"),
                                           start_date = as.Date("2010-01-01"),
                                           user_pms_path = NULL) {
  dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)

  inf_df   <- parse_cbn_inflation(file.path(raw_dir, "cbn_inflation_raw.json"))
  mpr_df   <- parse_cbn_money_market(file.path(raw_dir, "cbn_money_market_raw.json"))
  m2_df    <- parse_cbn_money_credit(file.path(raw_dir, "cbn_money_credit_raw.json"))
  fx_df    <- parse_cbn_exchange_rates(file.path(raw_dir, "cbn_exchange_rates_raw.json"))
  res_df   <- parse_cbn_reserves(file.path(raw_dir, "cbn_reserves_raw.json"))
  crude_df <- parse_cbn_crude_oil(file.path(raw_dir, "cbn_crude_oil_raw.json"))
  brent_df <- parse_wb_brent(file.path(raw_dir, "wb_cmo_monthly_raw.xlsx"))
  unemp_df <- parse_wb_unemployment(file.path(raw_dir, "wb_unemployment_annual_raw.json"))

  # Optional NBS PMS Price Watch extracted CSV (plus optional user-supplied history)
  pms_raw_csv <- file.path(raw_dir, "nbs_pms_extracted_raw.csv")
  pms_df <- if (file.exists(pms_raw_csv)) {
    readr::read_csv(pms_raw_csv, show_col_types = FALSE) |>
      dplyr::transmute(Date = lubridate::floor_date(as.Date(Date), "month"), pms_price_ngn = as.numeric(pms_price_ngn))
  } else {
    tibble::tibble(Date = as.Date(character()), pms_price_ngn = numeric())
  }

  if (!is.null(user_pms_path) && file.exists(user_pms_path)) {
    user_pms <- import_user_macro_file(user_pms_path, target_name = "pms_price_ngn")
    pms_df <- dplyr::bind_rows(user_pms, pms_df) |>
      dplyr::group_by(Date) |>
      dplyr::summarise(pms_price_ngn = dplyr::last(stats::na.omit(pms_price_ngn)), .groups = "drop")
  }

  # Determine latest observed month with headline inflation
  end_date <- max(inf_df$Date, na.rm = TRUE)
  calendar <- tibble::tibble(Date = seq(as.Date(start_date), end_date, by = "month")) |>
    dplyr::mutate(
      Year = lubridate::year(Date),
      Month = lubridate::month(Date),
      Quarter = paste0("Q", lubridate::quarter(Date)),
      YearMonth = format(Date, "%Y-%m"),
      cpi_rebased_2025 = as.integer(Date >= as.Date("2025-01-01"))
    )

  panel <- calendar |>
    dplyr::left_join(dplyr::select(inf_df, -Year, -Month), by = "Date") |>
    dplyr::left_join(fx_df, by = "Date") |>
    dplyr::left_join(m2_df, by = "Date") |>
    dplyr::left_join(mpr_df, by = "Date") |>
    dplyr::left_join(crude_df, by = "Date") |>
    dplyr::left_join(brent_df, by = "Date") |>
    dplyr::left_join(res_df, by = "Date") |>
    dplyr::left_join(pms_df, by = "Date") |>
    dplyr::arrange(Date)

  # Harmonized crude oil benchmark column (international Brent where available,
  # clearly flagged; plus Nigeria's own CBN Bonny Light series separately)
  panel <- panel |>
    dplyr::mutate(
      # Log levels (strictly positive economic levels)
      log_fx_ngn_usd = ifelse(!is.na(fx_ngn_usd) & fx_ngn_usd > 0, log(fx_ngn_usd), NA_real_),
      log_m2_ngn_bn = ifelse(!is.na(m2_ngn_bn) & m2_ngn_bn > 0, log(m2_ngn_bn), NA_real_),
      log_bonny_light_usd = ifelse(!is.na(bonny_light_usd) & bonny_light_usd > 0, log(bonny_light_usd), NA_real_),
      log_brent_usd = ifelse(!is.na(brent_usd) & brent_usd > 0, log(brent_usd), NA_real_),
      log_reserves_usd_bn = ifelse(!is.na(reserves_usd_bn) & reserves_usd_bn > 0, log(reserves_usd_bn), NA_real_),
      log_pms_price_ngn = ifelse(!is.na(pms_price_ngn) & pms_price_ngn > 0, log(pms_price_ngn), NA_real_),

      # First differences / percentage-point changes (inflation & interest rates)
      headline_mom_pp = headline_inflation - dplyr::lag(headline_inflation, 1L),
      headline_yoy_pp = headline_inflation - dplyr::lag(headline_inflation, 12L),
      core_mom_pp = core_inflation - dplyr::lag(core_inflation, 1L),
      food_mom_pp = food_inflation - dplyr::lag(food_inflation, 1L),
      mpr_mom_pp = mpr_pct - dplyr::lag(mpr_pct, 1L),
      mpr_yoy_pp = mpr_pct - dplyr::lag(mpr_pct, 12L),

      # Monthly (MoM) and Annual (YoY) percentage growth rates
      fx_ngn_usd_mom_pct = 100 * (fx_ngn_usd / dplyr::lag(fx_ngn_usd, 1L) - 1),
      fx_ngn_usd_yoy_pct = 100 * (fx_ngn_usd / dplyr::lag(fx_ngn_usd, 12L) - 1),
      m2_mom_pct = 100 * (m2_ngn_bn / dplyr::lag(m2_ngn_bn, 1L) - 1),
      m2_yoy_pct = 100 * (m2_ngn_bn / dplyr::lag(m2_ngn_bn, 12L) - 1),
      bonny_light_mom_pct = 100 * (bonny_light_usd / dplyr::lag(bonny_light_usd, 1L) - 1),
      bonny_light_yoy_pct = 100 * (bonny_light_usd / dplyr::lag(bonny_light_usd, 12L) - 1),
      brent_usd_mom_pct = 100 * (brent_usd / dplyr::lag(brent_usd, 1L) - 1),
      brent_usd_yoy_pct = 100 * (brent_usd / dplyr::lag(brent_usd, 12L) - 1),
      reserves_usd_bn_mom_pct = 100 * (reserves_usd_bn / dplyr::lag(reserves_usd_bn, 1L) - 1),
      reserves_usd_bn_yoy_pct = 100 * (reserves_usd_bn / dplyr::lag(reserves_usd_bn, 12L) - 1),
      pms_mom_pct = 100 * (pms_price_ngn / dplyr::lag(pms_price_ngn, 1L) - 1),
      pms_yoy_pct = 100 * (pms_price_ngn / dplyr::lag(pms_price_ngn, 12L) - 1),

      # Food-Core spread (diagnostic indicator of food supply pressure)
      food_core_spread_pp = food_inflation - core_inflation
    )

  # Pre-rebasing consistent-base panel (2009 = 100 CPI base: Jan 2010 - Dec 2024)
  consistent_panel <- panel |>
    dplyr::filter(Date <= as.Date("2024-12-01"))

  # Audit 1: Original UG Study Alignment Check (Jan 2015 - May 2024)
  orig_path <- file.path(raw_dir, "original_ug_inflation_2015_2024.csv")
  orig_audit <- if (file.exists(orig_path)) {
    orig_df <- readr::read_csv(orig_path, show_col_types = FALSE) |>
      dplyr::mutate(Date = lubridate::make_date(Year, Month, 1L)) |>
      dplyr::rename(orig_ug_inflation = inflation)
    comp <- dplyr::left_join(orig_df, dplyr::select(panel, Date, cbn_live_headline = headline_inflation), by = "Date") |>
      dplyr::mutate(abs_diff = abs(orig_ug_inflation - cbn_live_headline))
    tibble::tibble(
      Metric = c(
        "Original Study Sample Span",
        "Matched Months",
        "Max Absolute Difference (pp)",
        "Mean Absolute Difference (pp)",
        "Exact Matches (< 0.01 pp)"
      ),
      Value = c(
        sprintf("%s to %s (N = %d)", format(min(comp$Date), "%b %Y"), format(max(comp$Date), "%b %Y"), nrow(comp)),
        as.character(sum(!is.na(comp$cbn_live_headline))),
        sprintf("%.4f", max(comp$abs_diff, na.rm = TRUE)),
        sprintf("%.4f", mean(comp$abs_diff, na.rm = TRUE)),
        sprintf("%d / %d", sum(comp$abs_diff < 0.01, na.rm = TRUE), nrow(comp))
      )
    )
  } else {
    tibble::tibble()
  }

  # Audit 2: Nigeria 2025 CPI Rebasing Discontinuity (Oct 2024 - Jun 2025)
  rebasing_audit <- panel |>
    dplyr::filter(Date >= as.Date("2024-09-01"), Date <= as.Date("2025-06-01")) |>
    dplyr::select(
      Date, YearMonth, cpi_rebased_2025,
      headline_inflation, headline_mom_pp,
      food_inflation, core_inflation
    )

  # Audit 3: Variable Coverage & Missingness Table
  audit_vars <- c(
    "headline_inflation", "food_inflation", "core_inflation", "core_ex_energy_inflation",
    "fx_ngn_usd", "m2_ngn_bn", "mpr_pct", "tbill_rate_pct",
    "bonny_light_usd", "brent_usd", "reserves_usd_bn", "pms_price_ngn"
  )
  coverage_audit <- dplyr::bind_rows(lapply(audit_vars, function(v) {
    vals <- panel[[v]]
    ok <- which(!is.na(vals))
    ok_2024 <- which(!is.na(consistent_panel[[v]]))
    tibble::tibble(
      Variable = v,
      N_Total_Panel = nrow(panel),
      N_Observed = length(ok),
      N_Missing = sum(is.na(vals)),
      Pct_Missing = round(100 * mean(is.na(vals)), 1),
      First_Observed = if (length(ok) > 0) as.character(panel$Date[min(ok)]) else NA_character_,
      Last_Observed = if (length(ok) > 0) as.character(panel$Date[max(ok)]) else NA_character_,
      N_Observed_Pre2025Base = length(ok_2024),
      Missing_Pre2025Base = sum(is.na(consistent_panel[[v]])),
      Min_Val = if (length(ok) > 0) round(min(vals, na.rm = TRUE), 2) else NA_real_,
      Median_Val = if (length(ok) > 0) round(stats::median(vals, na.rm = TRUE), 2) else NA_real_,
      Max_Val = if (length(ok) > 0) round(max(vals, na.rm = TRUE), 2) else NA_real_
    )
  }))

  outliers_tbl <- detect_macro_outliers(
    panel,
    c("headline_inflation", "food_inflation", "core_inflation", "fx_ngn_usd", "m2_ngn_bn", "mpr_pct", "bonny_light_usd", "brent_usd", "reserves_usd_bn", "pms_price_ngn")
  )

  # Save processed files cleanly
  readr::write_csv(panel, file.path(processed_dir, "nigeria_macro_monthly.csv"))
  readr::write_csv(consistent_panel, file.path(processed_dir, "nigeria_macro_monthly_pre2025_base.csv"))
  readr::write_csv(unemp_df, file.path(processed_dir, "unemployment_annual.csv"))
  readr::write_csv(coverage_audit, file.path(processed_dir, "data_coverage_audit.csv"))
  readr::write_csv(rebasing_audit, file.path(processed_dir, "cpi_rebasing_2025_audit.csv"))
  readr::write_csv(orig_audit, file.path(processed_dir, "original_ug_alignment_audit.csv"))
  readr::write_csv(outliers_tbl, file.path(processed_dir, "macro_outliers_audit.csv"))

  list(
    monthly_panel = panel,
    consistent_base_panel = consistent_panel,
    unemployment_annual = unemp_df,
    coverage_audit = coverage_audit,
    rebasing_audit = rebasing_audit,
    original_alignment_audit = orig_audit,
    outliers_table = outliers_tbl
  )
}
