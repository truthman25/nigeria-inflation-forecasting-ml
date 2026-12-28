# ==============================================================================
# scripts/01_prepare_data.R
# Phase 3: Download official raw macroeconomic datasets, parse and audit each
# source, standardize to monthly frequency, check 2025 CPI rebasing continuity,
# and write cleaned processed datasets + data quality diagnostics.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(readxl)
  library(jsonlite)
  library(httr2)
  library(lubridate)
  library(tibble)
  library(stringr)
  library(zoo)
})

source(file.path("R", "data_collection.R"))
if (file.exists(file.path("R", "data_cleaning.R"))) {
  source(file.path("R", "data_cleaning.R"))
}

cat("=== Step 1: Downloading official CBN & World Bank raw datasets ===\n")
manifest <- collect_all_official_data(raw_dir = file.path("data", "raw"), overwrite = FALSE)
print(manifest[, c("source_id", "success", "bytes", "status_message")], n = 20)

cat("\n=== Step 2: Collecting NBS PMS (Petrol) Price Watch from Catalog 157 ===\n")
pms_df <- collect_nbs_pms_catalog(raw_dir = file.path("data", "raw"), overwrite = FALSE)
cat(sprintf("Extracted %d monthly national average PMS observations from NBS Catalog 157.\n", nrow(pms_df)))
if (nrow(pms_df) > 0) {
  readr::write_csv(pms_df, file.path("data", "raw", "nbs_pms_extracted_raw.csv"))
  cat(sprintf("PMS range: %s to %s\n", min(pms_df$Date), max(pms_df$Date)))
  print(head(pms_df, 10))
  print(tail(pms_df, 10))
}

if (exists("build_processed_macro_datasets")) {
  cat("\n=== Step 3: Building cleaned & aligned monthly macroeconomic panel ===\n")
  res <- build_processed_macro_datasets(
    raw_dir = file.path("data", "raw"),
    processed_dir = file.path("data", "processed")
  )
  cat(sprintf("Master monthly panel saved: %d rows (%s to %s), %d columns.\n",
              nrow(res$monthly_panel),
              min(res$monthly_panel$Date),
              max(res$monthly_panel$Date),
              ncol(res$monthly_panel)))
  print(res$coverage_audit, n = 30)
} else {
  cat("\n=== Step 3: Inspecting raw JSON & Excel schemas ===\n")
  for (f in c("cbn_inflation_raw.json", "cbn_money_market_raw.json",
              "cbn_money_credit_raw.json", "cbn_exchange_rates_raw.json",
              "cbn_reserves_raw.json", "cbn_crude_oil_raw.json")) {
    p <- file.path("data", "raw", f)
    if (file.exists(p) && file.info(p)$size > 10) {
      x <- jsonlite::fromJSON(p, flatten = TRUE)
      cat(sprintf("\n[%s] rows=%d | cols=%s\n", f, nrow(x), paste(names(x), collapse = ", ")))
      print(head(x, 2))
      print(tail(x, 2))
    }
  }
  wb_xl <- file.path("data", "raw", "wb_cmo_monthly_raw.xlsx")
  if (file.exists(wb_xl)) {
    cat("\n[wb_cmo_monthly_raw.xlsx] sheets:", paste(readxl::excel_sheets(wb_xl), collapse = ", "), "\n")
    sh <- readxl::excel_sheets(wb_xl)[grepl("Monthly Prices", readxl::excel_sheets(wb_xl), ignore.case = TRUE)][1]
    if (!is.na(sh)) {
      preview <- suppressMessages(readxl::read_excel(wb_xl, sheet = sh, n_max = 10))
      print(preview[, 1:min(8, ncol(preview))])
    }
  }
  wb_u <- file.path("data", "raw", "wb_unemployment_annual_raw.json")
  if (file.exists(wb_u)) {
    u_raw <- jsonlite::fromJSON(wb_u)
    if (length(u_raw) >= 2 && is.data.frame(u_raw[[2]])) {
      cat("\n[wb_unemployment_annual_raw.json] rows=", nrow(u_raw[[2]]), "\n")
      print(head(u_raw[[2]][, c("date", "value")], 12))
    }
  }
}
