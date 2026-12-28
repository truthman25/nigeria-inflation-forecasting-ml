# ==============================================================================
# R/data_collection.R
# Reproducible data acquisition pipeline from official institutional sources:
#   1. Central Bank of Nigeria (CBN) JSON Statistical APIs:
#      - Inflation (Headline, Food, Core: YoY & 12-Month Average)
#      - Money Market Indicators (MPR, Interbank Call Rate, Treasury Bill Rate)
#      - Money and Credit Statistics (M2, M3, Narrow Money M1, Credit)
#      - Exchange Rates (Daily Official NGN/USD -> Monthly Mean & EOM)
#      - External Reserves (Daily Gross & Liquid USD -> Monthly Mean & EOM)
#      - Crude Oil Prices & Production (Monthly Bonny Light USD/bbl)
#   2. World Bank Commodity Markets ("Pink Sheet" Monthly Excel):
#      - International Brent Crude Oil Price (USD/bbl)
#   3. World Bank Open Data API (v2):
#      - Nigeria Annual Unemployment Rate (SL.UEM.TOTL.ZS, ILO/NBS)
#        Kept strictly at annual frequency (never fabricated/interpolated).
#   4. National Bureau of Statistics (NBS) Microdata Catalog (Catalog 157)
#      + Optional user-supplied CSV/Excel import for PMS (Petrol) Price Watch.
#
# Raw files are saved verbatim to data/raw/ and NEVER modified in place.
# ==============================================================================

#' Official Data Source Registry
#'
#' @return Named list of official endpoint specifications and provenance metadata.
get_official_sources <- function() {
  list(
    cbn_inflation = list(
      name = "CBN Monthly Inflation Rates (Headline, Food, Core)",
      institution = "Central Bank of Nigeria (CBN) / National Bureau of Statistics (NBS)",
      url = "https://www.cbn.gov.ng/api/GetAllInflationRates",
      raw_file = "cbn_inflation_raw.json",
      format = "json",
      frequency = "Monthly"
    ),
    cbn_mpr = list(
      name = "CBN Money Market Indicators (MPR, Interbank, T-Bills)",
      institution = "Central Bank of Nigeria (CBN)",
      url = "https://www.cbn.gov.ng/api/GetAllMoneyMarketIndicators",
      raw_file = "cbn_money_market_raw.json",
      format = "json",
      frequency = "Monthly"
    ),
    cbn_m2 = list(
      name = "CBN Money and Credit Statistics (Broad Money M2, M3, M1)",
      institution = "Central Bank of Nigeria (CBN)",
      url = "https://www.cbn.gov.ng/api/GetAllMoneyAndCreditStats",
      raw_file = "cbn_money_credit_raw.json",
      format = "json",
      frequency = "Monthly"
    ),
    cbn_fx = list(
      name = "CBN Official Exchange Rates (Daily NGN/USD)",
      institution = "Central Bank of Nigeria (CBN)",
      url = "https://www.cbn.gov.ng/api/GetAllExchangeRates",
      raw_file = "cbn_exchange_rates_raw.json",
      format = "json",
      frequency = "Daily (aggregated to Monthly)"
    ),
    cbn_reserves = list(
      name = "CBN Movement in External Reserves (Daily USD)",
      institution = "Central Bank of Nigeria (CBN)",
      url = "https://www.cbn.gov.ng/api/GetAllReserves",
      raw_file = "cbn_reserves_raw.json",
      format = "json",
      frequency = "Daily (aggregated to Monthly)"
    ),
    cbn_crude = list(
      name = "CBN Crude Oil Price (Bonny Light) & Production",
      institution = "Central Bank of Nigeria (CBN)",
      url = "https://www.cbn.gov.ng/api/GetAllCrudeOilPrices",
      raw_file = "cbn_crude_oil_raw.json",
      format = "json",
      frequency = "Monthly"
    ),
    wb_brent = list(
      name = "World Bank Commodity Markets Pink Sheet (Brent Crude Oil, Monthly)",
      institution = "World Bank Commodity Markets Outlook",
      url = "https://thedocs.worldbank.org/en/doc/5d903e848db1d1b83e0ec8f744e55570-0350012021/related/CMO-Historical-Data-Monthly.xlsx",
      raw_file = "wb_cmo_monthly_raw.xlsx",
      format = "xlsx",
      frequency = "Monthly"
    ),
    wb_unemployment = list(
      name = "World Bank Nigeria Unemployment Rate (Annual, % of Total Labor Force)",
      institution = "World Bank / ILOSTAT / NBS",
      url = "https://api.worldbank.org/v2/country/NGA/indicator/SL.UEM.TOTL.ZS?format=json&date=2000:2026&per_page=100",
      raw_file = "wb_unemployment_annual_raw.json",
      format = "json",
      frequency = "Annual (not interpolated to monthly)"
    )
  )
}

#' Download a Single Raw Source File Safely (Preserving Unmodified Raw Copy)
#'
#' @param url Character URL to download.
#' @param dest_path Local destination path inside \code{data/raw/}.
#' @param overwrite Logical; whether to re-download if file already exists.
#' @param timeout_sec Numeric HTTP timeout in seconds.
#' @return List with download status, file size, timestamp, and error (if any).
download_raw_source <- function(url, dest_path, overwrite = FALSE, timeout_sec = 90) {
  dir.create(dirname(dest_path), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(dest_path) && !overwrite && file.info(dest_path)$size > 100) {
    return(list(
      success = TRUE,
      cached = TRUE,
      path = dest_path,
      bytes = file.info(dest_path)$size,
      timestamp = as.character(file.info(dest_path)$mtime),
      message = "Using existing cached raw file."
    ))
  }

  res <- tryCatch({
    req <- httr2::request(url) |>
      httr2::req_user_agent("NigeriaInflationForecasting2.0/2.0 (Academic Research Pipeline)") |>
      httr2::req_timeout(timeout_sec) |>
      httr2::req_retry(max_tries = 3, backoff = ~ 2)
    resp <- httr2::req_perform(req)
    raw_bytes <- httr2::resp_body_raw(resp)
    writeBin(raw_bytes, dest_path)
    list(
      success = TRUE,
      cached = FALSE,
      path = dest_path,
      bytes = length(raw_bytes),
      timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
      message = sprintf("Downloaded HTTP %d (%s bytes).", httr2::resp_status(resp), format(length(raw_bytes), big.mark = ","))
    )
  }, error = function(e) {
    list(
      success = FALSE,
      cached = FALSE,
      path = dest_path,
      bytes = 0L,
      timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
      message = sprintf("Download failed: %s", conditionMessage(e))
    )
  })

  res
}

#' Download All Official Macroeconomic Raw Datasets
#'
#' Downloads unmodified raw datasets into \code{raw_dir} and writes a provenance
#' manifest (\code{download_manifest.csv}).
#'
#' @param raw_dir Directory for raw unmodified files (default \code{"data/raw"}).
#' @param overwrite Logical; if TRUE, re-downloads even if files exist.
#' @return Tibble summarizing download provenance for every source.
collect_all_official_data <- function(raw_dir = file.path("data", "raw"), overwrite = FALSE) {
  dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
  sources <- get_official_sources()

  rows <- lapply(names(sources), function(key) {
    src <- sources[[key]]
    dest <- file.path(raw_dir, src$raw_file)
    dl <- download_raw_source(src$url, dest, overwrite = overwrite)
    tibble::tibble(
      source_id = key,
      name = src$name,
      institution = src$institution,
      frequency = src$frequency,
      url = src$url,
      raw_file = src$raw_file,
      success = dl$success,
      cached = dl$cached,
      bytes = as.numeric(dl$bytes),
      downloaded_at = dl$timestamp,
      status_message = dl$message
    )
  })

  manifest <- dplyr::bind_rows(rows)
  readr::write_csv(manifest, file.path(raw_dir, "download_manifest.csv"))
  manifest
}

#' Download Official NBS PMS (Petrol) Price Watch Files from Catalog 157
#'
#' Downloads available monthly NBS PMS Excel/ZIP packages from NBS Microdata
#' Catalog 157 (\code{https://microdata.nigerianstat.gov.ng/index.php/catalog/157})
#' without altering raw downloads, and extracts national average retail prices
#' (NGN/litre) where present in official Excel tables.
#'
#' @param raw_dir Directory for raw files.
#' @param overwrite Logical; whether to re-download cached files.
#' @return Tibble with columns \code{Date}, \code{pms_price_ngn}, \code{source_file}.
collect_nbs_pms_catalog <- function(raw_dir = file.path("data", "raw"), overwrite = FALSE) {
  pms_dir <- file.path(raw_dir, "nbs_pms")
  dir.create(pms_dir, recursive = TRUE, showWarnings = FALSE)

  catalog_url <- "https://microdata.nigerianstat.gov.ng/index.php/catalog/157/related-materials"
  page_res <- tryCatch({
    httr2::request(catalog_url) |>
      httr2::req_user_agent("NigeriaInflationForecasting2.0/2.0") |>
      httr2::req_timeout(30) |>
      httr2::req_perform() |>
      httr2::resp_body_string()
  }, error = function(e) NULL)

  if (is.null(page_res)) {
    warning("Could not reach NBS PMS Microdata Catalog 157.")
    return(tibble::tibble(Date = as.Date(character()), pms_price_ngn = numeric(), source_file = character()))
  }

  m <- regmatches(page_res, gregexpr("catalog/157/download/[0-9]+", page_res))[[1]]
  ids <- sort(unique(as.integer(sub(".*/", "", m))))

  extracted <- list()

  for (id in ids) {
    u <- sprintf("https://microdata.nigerianstat.gov.ng/index.php/catalog/157/download/%d", id)
    # Check filename via HEAD or download directly if xlsx/zip
    meta <- tryCatch({
      resp <- httr2::request(u) |>
        httr2::req_method("HEAD") |>
        httr2::req_user_agent("NigeriaInflationForecasting2.0/2.0") |>
        httr2::req_timeout(20) |>
        httr2::req_perform()
      cd <- httr2::resp_header(resp, "content-disposition")
      if (is.null(cd)) "" else cd
    }, error = function(e) "")

    fname <- sub('.*filename="?([^";]+)"?.*', "\\1", meta)
    if (!nzchar(fname) || identical(fname, meta)) next
    if (!grepl("\\.(xlsx|xls|zip)$", fname, ignore.case = TRUE)) next

    safe_fname <- gsub("[^A-Za-z0-9._-]", "_", fname)
    dest <- file.path(pms_dir, sprintf("%d_%s", id, safe_fname))
    dl <- download_raw_source(u, dest, overwrite = overwrite, timeout_sec = 45)
    if (!dl$success) next

    xlsx_files <- character()
    if (grepl("\\.zip$", dest, ignore.case = TRUE)) {
      ex_dir <- file.path(pms_dir, sprintf("unpacked_%d", id))
      dir.create(ex_dir, recursive = TRUE, showWarnings = FALSE)
      tryCatch(utils::unzip(dest, exdir = ex_dir), error = function(e) NULL)
      xlsx_files <- list.files(ex_dir, pattern = "\\.xlsx?$", full.names = TRUE, recursive = TRUE)
    } else {
      xlsx_files <- dest
    }

    for (xf in xlsx_files) {
      parsed <- tryCatch(parse_nbs_pms_excel(xf), error = function(e) NULL)
      if (!is.null(parsed) && nrow(parsed) > 0) {
        extracted[[length(extracted) + 1L]] <- parsed
      }
    }
  }

  if (length(extracted) == 0) {
    return(tibble::tibble(Date = as.Date(character()), pms_price_ngn = numeric(), source_file = character()))
  }

  dplyr::bind_rows(extracted) |>
    dplyr::filter(!is.na(Date), !is.na(pms_price_ngn), pms_price_ngn > 50, pms_price_ngn < 5000) |>
    dplyr::group_by(Date) |>
    dplyr::summarise(
      pms_price_ngn = dplyr::last(pms_price_ngn),
      source_file = dplyr::last(source_file),
      .groups = "drop"
    ) |>
    dplyr::arrange(Date)
}

#' Parse National Average PMS Prices from an Official NBS Excel Workbook
#'
#' Handles NBS Price Watch sheets where date columns are formatted as Excel date
#' serials or strings like \code{"Nov-23"}, \code{"Jan-2025"}, etc., and the
#' national summary row is labeled \code{"AVERAGE"} or \code{"Nigeria"}.
#'
#' @param path Path to an NBS PMS \code{.xlsx} or \code{.xls} workbook.
#' @return Tibble with \code{Date}, \code{pms_price_ngn}, \code{source_file}.
parse_nbs_pms_excel <- function(path) {
  sheets <- readxl::excel_sheets(path)
  out <- list()

  parse_col_date <- function(val) {
    if (inherits(val, "Date")) return(lubridate::floor_date(val, "month"))
    if (inherits(val, "POSIXt")) return(lubridate::floor_date(as.Date(val), "month"))
    s <- trimws(as.character(val))
    if (is.na(s) || !nzchar(s)) return(as.Date(NA))
    # Excel numeric serial date
    if (grepl("^[0-9]{5}(\\.[0-9]+)?$", s)) {
      d <- as.Date(as.numeric(s), origin = "1899-12-30")
      if (!is.na(d) && d >= as.Date("2010-01-01") && d <= as.Date("2030-12-31")) {
        return(lubridate::floor_date(d, "month"))
      }
    }
    # Strings like "Nov-23", "Nov 2023", "2024-11", "November 2024", "May-26"
    s_clean <- gsub("_", "-", s)
    d1 <- suppressWarnings(lubridate::parse_date_time(
      s_clean,
      orders = c("b-y", "b Y", "B Y", "B-Y", "b-Y", "Y-m", "Y-m-d", "d/m/Y", "m/d/Y", "Y/m/d")
    ))
    if (!is.na(d1)) {
      d_date <- lubridate::floor_date(as.Date(d1), "month")
      if (d_date >= as.Date("2010-01-01") && d_date <= as.Date("2030-12-31")) {
        return(d_date)
      }
    }
    as.Date(NA)
  }

  for (sh in sheets) {
    raw <- suppressMessages(readxl::read_excel(path, sheet = sh, col_names = FALSE, col_types = "text"))
    if (nrow(raw) < 5 || ncol(raw) < 2) next

    # Locate the AVERAGE / National row
    first_col <- toupper(trimws(as.character(raw[[1]])))
    avg_rows <- which(grepl("^AVERAGE$|^NATIONAL AVERAGE$|^NIGERIA$|^ALL STATES AVERAGE$", first_col))
    if (length(avg_rows) == 0) next
    avg_row <- avg_rows[1]

    # Locate header row (usually row 1..5 containing "State" or date headers)
    for (r_idx in seq_len(min(6, avg_row - 1))) {
      hdr <- as.character(raw[r_idx, ])
      dates <- as.Date(vapply(hdr, function(x) as.character(parse_col_date(x)), character(1)))
      valid_cols <- which(!is.na(dates))
      if (length(valid_cols) >= 1) {
        vals <- suppressWarnings(as.numeric(gsub(",", "", as.character(raw[avg_row, valid_cols]))))
        keep <- !is.na(vals)
        if (any(keep)) {
          out[[length(out) + 1L]] <- tibble::tibble(
            Date = dates[valid_cols[keep]],
            pms_price_ngn = vals[keep],
            source_file = basename(path)
          )
          break
        }
      }
    }
  }

  if (length(out) == 0) return(NULL)
  dplyr::bind_rows(out)
}

#' Import User-Supplied Macroeconomic CSV or Excel File
#'
#' Allows researchers to supply additional or updated local CSV/Excel series
#' (e.g., extended historical NBS PMS Watch CSV or updated CBN Statistical Bulletin)
#' with strict date standardization and no silent interpolation.
#'
#' @param file_path Path to local CSV or XLSX file.
#' @param date_col Name of date column (or Year/Month columns).
#' @param value_col Name of numeric indicator column.
#' @param target_name Standardized output column name.
#' @return Tibble with \code{Date} (first of month) and \code{target_name}.
import_user_macro_file <- function(file_path, date_col = "Date", value_col = NULL, target_name = NULL) {
  if (!file.exists(file_path)) {
    stop(sprintf("File not found: '%s'", file_path))
  }
  ext <- tolower(tools::file_ext(file_path))
  df <- switch(
    ext,
    csv = readr::read_csv(file_path, show_col_types = FALSE),
    xlsx = readxl::read_excel(file_path),
    xls = readxl::read_excel(file_path),
    stop("Unsupported file format. Supply .csv, .xlsx, or .xls.")
  )

  if (all(c("Year", "Month") %in% names(df)) && !(date_col %in% names(df))) {
    df$Date <- lubridate::make_date(as.integer(df$Year), as.integer(df$Month), 1L)
    date_col <- "Date"
  }

  if (!(date_col %in% names(df))) {
    stop(sprintf("Date column '%s' not found in uploaded file.", date_col))
  }

  parsed_dates <- if (inherits(df[[date_col]], "Date")) {
    lubridate::floor_date(df[[date_col]], "month")
  } else {
    lubridate::floor_date(as.Date(lubridate::parse_date_time(
      as.character(df[[date_col]]),
      orders = c("Y-m-d", "Y-m", "b-Y", "B Y", "d/m/Y", "m/d/Y", "Y/m/d")
    )), "month")
  }

  if (is.null(value_col)) {
    num_cols <- setdiff(names(df)[vapply(df, is.numeric, logical(1))], c("Year", "Month"))
    if (length(num_cols) == 0) stop("No numeric indicator column found in file.")
    value_col <- num_cols[1]
  }
  if (is.null(target_name)) target_name <- value_col

  out <- tibble::tibble(
    Date = parsed_dates,
    val = suppressWarnings(as.numeric(df[[value_col]]))
  ) |>
    dplyr::filter(!is.na(Date)) |>
    dplyr::arrange(Date) |>
    dplyr::distinct(Date, .keep_all = TRUE)

  names(out)[2] <- target_name
  out
}
