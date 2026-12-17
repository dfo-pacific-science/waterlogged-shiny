# utils_custom_import.R
# Pure (non-Shiny) helpers for importing temperature time series from
# arbitrary CSV layouts. Used by module_import_wizard.R. Everything here is
# testable from a plain R session.
#
# Output contract: build_custom_bound() returns a data frame with the same
# columns bind_logger_files() produces for TidbiT loggers:
#   site_station_code, sn, timestamp (POSIXct UTC), <watertemp_C|airtemp_C>,
#   logger_type, metric

# ---------------------------------------------------------------------------
# Format catalogues (value -> label). Shared by UI and parser.
# ---------------------------------------------------------------------------
CUSTOM_DATETIME_FORMATS <- c(
  "Year-month-day, 24-hour (2024-07-01 13:30:00 or 2024/07/01 13:30)" = "ymd_hms",
  "Year-month-day, AM/PM (2024-07-01 1:30:00 PM)"                      = "ymd_ampm",
  "Month/day/year, AM/PM (12/31/2017 6:00:00 PM)"                      = "mdy_ampm",
  "Month/day/year, 24-hour (12/31/2017 18:00)"                         = "mdy_hms",
  "Day/month/year, AM/PM (31/12/2017 6:00:00 PM)"                      = "dmy_ampm",
  "Day/month/year, 24-hour (31/12/2017 18:00)"                         = "dmy_hms",
  "ISO 8601 with UTC offset (2023-01-11T20:00:00-08:00 or ...Z)"       = "iso_offset",
  "Year-month-day, date only (2024-07-01)"                             = "ymd",
  "Month/day/year, date only (12/31/2017)"                             = "mdy",
  "Day/month/year, date only (31/12/2017)"                             = "dmy"
)

CUSTOM_DATE_FORMATS <- c(
  "Year-month-day (2024-07-01 or 2024/07/01)" = "ymd",
  "Month/day/year (12/31/2017)"               = "mdy",
  "Day/month/year (31/12/2017)"               = "dmy",
  "Excel date number (43100)"                 = "excel"
)

CUSTOM_TIME_FORMATS <- c(
  "24-hour (13:30 or 13:30:00)"           = "24h",
  "AM/PM (1:30 PM or 1:30:00 PM)"         = "ampm",
  "Excel time fraction (0.5625 = 13:30)"  = "excel"
)

# ---------------------------------------------------------------------------
# Reading
# ---------------------------------------------------------------------------

#' Read just the header line of a CSV (after skipping rows).
#' @return character vector of column names, or character(0) on failure.
peek_csv_header <- function(path, skip = 0) {
  skip <- suppressWarnings(as.integer(skip)); if (is.na(skip) || skip < 0) skip <- 0L
  out <- tryCatch(
    utils::read.csv(path, header = TRUE, skip = skip, nrows = 1,
                    check.names = FALSE, stringsAsFactors = FALSE,
                    fileEncoding = "UTF-8-BOM"),
    error = function(e) NULL
  )
  if (is.null(out)) return(character(0))
  nm <- trimws(names(out))
  nm[nm == "" | is.na(nm)] <- paste0("V", which(nm == "" | is.na(nm)))
  nm
}

#' Read a CSV with every column as character (parsing happens later, explicitly).
read_custom_csv <- function(path, skip = 0) {
  skip <- suppressWarnings(as.integer(skip)); if (is.na(skip) || skip < 0) skip <- 0L
  df <- utils::read.csv(path, header = TRUE, skip = skip,
                        check.names = FALSE, stringsAsFactors = FALSE,
                        colClasses = "character", na.strings = c("", "NA", "NaN", "NULL"),
                        fileEncoding = "UTF-8-BOM", strip.white = TRUE)
  names(df) <- trimws(names(df))
  blank <- names(df) == "" | is.na(names(df))
  names(df)[blank] <- paste0("V", which(blank))
  df
}

# ---------------------------------------------------------------------------
# Date / time parsing. All results are POSIXct in UTC (wall-clock, no DST),
# matching the rest of the app. iso_offset is the one exception: offsets are
# honoured and the result is a true UTC instant.
# ---------------------------------------------------------------------------

parse_custom_datetime <- function(x, fmt) {
  x <- trimws(as.character(x))
  orders <- switch(fmt,
    ymd_hms    = c("Ymd HMS", "Ymd HM"),
    ymd_ampm   = c("Ymd IMS p", "Ymd IM p"),
    mdy_ampm   = c("mdY IMS p", "mdY IM p", "mdy IMS p", "mdy IM p"),
    mdy_hms    = c("mdY HMS", "mdY HM", "mdy HMS", "mdy HM"),
    dmy_ampm   = c("dmY IMS p", "dmY IM p", "dmy IMS p", "dmy IM p"),
    dmy_hms    = c("dmY HMS", "dmY HM", "dmy HMS", "dmy HM"),
    iso_offset = NULL,
    ymd        = "Ymd",
    mdy        = c("mdY", "mdy"),
    dmy        = c("dmY", "dmy"),
    stop("Unknown datetime format key: ", fmt)
  )
  if (identical(fmt, "iso_offset")) {
    return(suppressWarnings(lubridate::ymd_hms(x, tz = "UTC", quiet = TRUE)))
  }
  suppressWarnings(lubridate::parse_date_time(x, orders = orders, tz = "UTC",
                                              quiet = TRUE, exact = FALSE))
}

parse_custom_date <- function(x, fmt) {
  x <- trimws(as.character(x))
  if (identical(fmt, "excel")) {
    n <- suppressWarnings(as.numeric(x))
    return(as.Date(floor(n), origin = "1899-12-30"))
  }
  orders <- switch(fmt, ymd = "Ymd", mdy = c("mdY", "mdy"), dmy = c("dmY", "dmy"),
                   stop("Unknown date format key: ", fmt))
  as.Date(suppressWarnings(lubridate::parse_date_time(x, orders = orders, tz = "UTC", quiet = TRUE)))
}

#' Returns seconds since midnight (numeric), NA where unparseable.
parse_custom_time <- function(x, fmt) {
  x <- trimws(as.character(x))
  if (identical(fmt, "excel")) {
    n <- suppressWarnings(as.numeric(x))
    return(round((n - floor(n)) * 86400))
  }
  orders <- switch(fmt, `24h` = c("HMS", "HM"), ampm = c("IMS p", "IM p"),
                   stop("Unknown time format key: ", fmt))
  p <- suppressWarnings(lubridate::parse_date_time(x, orders = orders, tz = "UTC", quiet = TRUE))
  as.numeric(lubridate::hour(p)) * 3600 + as.numeric(lubridate::minute(p)) * 60 +
    as.numeric(lubridate::second(p))
}

combine_date_time <- function(date, secs) {
  base <- as.POSIXct(as.character(date), tz = "UTC")
  out  <- base + ifelse(is.na(secs), 0, secs)
  out[is.na(date) | is.na(secs)] <- NA
  out
}

#' Convenience used by both the preview step and the full build.
parse_timestamp_spec <- function(df, spec) {
  if (isTRUE(spec$split_dt)) {
    d <- parse_custom_date(df[[spec$date_col]], spec$date_fmt)
    s <- parse_custom_time(df[[spec$time_col]], spec$time_fmt)
    combine_date_time(d, s)
  } else {
    parse_custom_datetime(df[[spec$ts_col]], spec$ts_fmt)
  }
}

# ---------------------------------------------------------------------------
# Station helpers
# ---------------------------------------------------------------------------

#' Guess a station code from a filename by looking for a station code or
#' serial number as a substring (longest match wins). NA when nothing matches.
guess_station_from_filename <- function(fname, stations, sns = NULL, sn_to_station = NULL) {
  f <- tolower(basename(fname))
  stations <- unique(stations[!is.na(stations) & nzchar(stations)])
  hit <- stations[vapply(stations, function(s) grepl(tolower(s), f, fixed = TRUE), logical(1))]
  if (length(hit)) return(hit[which.max(nchar(hit))])
  if (!is.null(sns) && !is.null(sn_to_station)) {
    sns <- as.character(sns)
    sns <- unique(sns[!is.na(sns) & nzchar(sns)])
    hit <- sns[vapply(sns, function(s) grepl(tolower(s), f, fixed = TRUE), logical(1))]
    if (length(hit)) {
      st <- unname(sn_to_station[hit[which.max(nchar(hit))]])
      if (length(st) == 1 && !is.na(st)) return(st)
    }
  }
  NA_character_
}

#' Metadata rows for a metric with parsed deploy/remove windows (UTC).
metadata_windows <- function(metadata, metric) {
  if (is.null(metadata) || nrow(metadata) == 0) return(NULL)
  m <- metadata
  m$metric <- tolower(trimws(gsub("\\s+", "", as.character(m$metric))))
  m <- m[m$metric == metric, , drop = FALSE]
  if (nrow(m) == 0) return(m)
  m$sn <- as.character(m$sn)
  m$deploy <- waterlogged::parse_dt(m$timestamp_deploy, "timestamp_deploy")
  m$remove <- waterlogged::parse_dt(m$timestamp_remove, "timestamp_remove")
  m$remove[is.na(m$remove)] <- lubridate::now(tzone = "UTC")
  m
}

#' Resolve station codes from serial numbers using deployment windows.
#' @return character vector of station codes (NA where no window matches).
resolve_station_from_sn <- function(sn, ts, windows) {
  out <- rep(NA_character_, length(sn))
  if (is.null(windows) || nrow(windows) == 0) return(out)
  sn <- as.character(sn)
  for (i in seq_len(nrow(windows))) {
    hit <- !is.na(sn) & sn == windows$sn[i] & !is.na(ts) &
      ts >= windows$deploy[i] & ts <= windows$remove[i]
    out[hit & is.na(out)] <- windows$site_station_code[i]
  }
  out
}

#' Logical: is each (station, ts) inside at least one deployment window?
in_deployment_window <- function(station, ts, windows) {
  keep <- rep(FALSE, length(station))
  if (is.null(windows) || nrow(windows) == 0) return(keep)
  for (i in seq_len(nrow(windows))) {
    keep <- keep | (!is.na(station) & station == windows$site_station_code[i] &
                      !is.na(ts) & ts >= windows$deploy[i] & ts <= windows$remove[i])
  }
  keep
}

# ---------------------------------------------------------------------------
# Orchestrator
# ---------------------------------------------------------------------------

#' Build a bound temperature data frame from custom CSVs.
#'
#' @param files data.frame with columns `name`, `datapath` (as from fileInput).
#' @param spec  list: skip, layout ("column"|"per_file"), station_col, station_key
#'   ("site_station_code"|"sn"), file_map (named chr: name -> station),
#'   shape ("wide"|"long"), param_col, value_col, param_values (chr),
#'   temp_col, ts_col, ts_fmt, split_dt, date_col, date_fmt, time_col, time_fmt,
#'   is_f (lgl), trim (lgl).
#' @param metadata metadata data.frame (raw, as in rv_raw_data$metadata).
#' @param metric "watertemp" or "airtemp".
#' @param max_rows optional cap on rows per file (for fast previews).
#' @return list(data = <bound df>, report = <list>)
build_custom_bound <- function(files, spec, metadata, metric, max_rows = NULL) {
  stopifnot(metric %in% c("watertemp", "airtemp"))
  value_name <- if (metric == "watertemp") "watertemp_C" else "airtemp_C"
  windows    <- metadata_windows(metadata, metric)
  meta_stations <- if (!is.null(windows)) unique(windows$site_station_code) else character(0)

  rep <- list(n_files = nrow(files), n_rows_read = 0L, n_ts_na = 0L, n_val_na = 0L,
              n_unmatched_station = 0L, n_trimmed = 0L, n_dups = 0L,
              unmatched_stations = character(0), warnings = character(0))

  pieces <- vector("list", nrow(files))
  for (i in seq_len(nrow(files))) {
    df <- read_custom_csv(files$datapath[i], spec$skip)
    if (!is.null(max_rows) && nrow(df) > max_rows) df <- df[seq_len(max_rows), , drop = FALSE]
    rep$n_rows_read <- rep$n_rows_read + nrow(df)
    if (nrow(df) == 0) next

    # ---- long -> wide ----
    if (identical(spec$shape, "long")) {
      need <- c(spec$param_col, spec$value_col)
      miss <- setdiff(need, names(df))
      if (length(miss)) stop("File '", files$name[i], "' is missing column(s): ", paste(miss, collapse = ", "))
      keep <- trimws(df[[spec$param_col]]) %in% spec$param_values
      df <- df[keep, , drop = FALSE]
      df$.value <- df[[spec$value_col]]
    } else {
      if (!spec$temp_col %in% names(df)) stop("File '", files$name[i], "' is missing column: ", spec$temp_col)
      df$.value <- df[[spec$temp_col]]
    }
    if (nrow(df) == 0) next

    # ---- timestamp ----
    ts_cols <- if (isTRUE(spec$split_dt)) c(spec$date_col, spec$time_col) else spec$ts_col
    miss <- setdiff(ts_cols, names(df))
    if (length(miss)) stop("File '", files$name[i], "' is missing column(s): ", paste(miss, collapse = ", "))
    df$.ts <- parse_timestamp_spec(df, spec)

    # ---- station ----
    if (identical(spec$layout, "per_file")) {
      df$.station <- spec$file_map[[files$name[i]]] %||% NA_character_
      df$.sn <- NA_character_
    } else {
      if (!spec$station_col %in% names(df)) stop("File '", files$name[i], "' is missing column: ", spec$station_col)
      key <- trimws(df[[spec$station_col]])
      if (identical(spec$station_key, "sn")) {
        df$.sn <- key
        df$.station <- resolve_station_from_sn(key, df$.ts, windows)
      } else {
        df$.station <- key
        df$.sn <- NA_character_
      }
    }
    pieces[[i]] <- df[, c(".station", ".sn", ".ts", ".value"), drop = FALSE]
  }

  all <- do.call(rbind, pieces[!vapply(pieces, is.null, logical(1))])
  if (is.null(all) || nrow(all) == 0) {
    return(list(data = NULL, report = c(rep, list(error = "No rows remained after reading and filtering."))))
  }

  # ---- values ----
  val <- suppressWarnings(as.numeric(gsub(",", "", all$.value)))
  if (isTRUE(spec$is_f)) val <- (val - 32) * 5 / 9
  rep$n_val_na <- sum(is.na(val))
  rep$n_ts_na  <- sum(is.na(all$.ts))

  out <- data.frame(
    site_station_code = all$.station,
    sn                = all$.sn,
    timestamp         = all$.ts,
    value             = val,
    stringsAsFactors  = FALSE
  )
  names(out)[names(out) == "value"] <- value_name

  # drop unusable rows
  out <- out[!is.na(out$timestamp) & !is.na(out$site_station_code) & nzchar(out$site_station_code), , drop = FALSE]
  if (nrow(out) == 0) {
    msg <- if (rep$n_ts_na == nrow(all)) {
      "No timestamps could be parsed with the selected format."
    } else {
      "No rows could be assigned to a station."
    }
    rep$n_records <- 0L; rep$n_stations <- 0L; rep$matched_stations <- character(0)
    rep$stations <- data.frame(station = character(0), records = integer(0), start = character(0),
                               end = character(0), matched = logical(0))
    return(list(data = NULL, report = c(rep, list(error = msg))))
  }

  # ---- station matching ----
  st_all <- unique(out$site_station_code)
  rep$unmatched_stations <- setdiff(st_all, meta_stations)
  rep$n_unmatched_station <- sum(out$site_station_code %in% rep$unmatched_stations)

  # ---- trim ----
  if (isTRUE(spec$trim) && !is.null(windows) && nrow(windows) > 0) {
    keep <- in_deployment_window(out$site_station_code, out$timestamp, windows)
    # rows for stations not in metadata cannot be trimmed; keep them so the report can flag them
    keep <- keep | out$site_station_code %in% rep$unmatched_stations
    rep$n_trimmed <- sum(!keep)
    out <- out[keep, , drop = FALSE]
  }

  # ---- de-duplicate & order ----
  n0 <- nrow(out)
  out <- out[!duplicated(out[, c("site_station_code", "timestamp")]), , drop = FALSE]
  rep$n_dups <- n0 - nrow(out)
  out <- out[order(out$site_station_code, out$timestamp), , drop = FALSE]
  rownames(out) <- NULL

  # ---- fill sn / logger_type from metadata ----
  if (!is.null(windows) && nrow(windows) > 0) {
    first_sn    <- tapply(windows$sn, windows$site_station_code, function(x) x[1])
    model_by_st <- tapply(as.character(windows$model), windows$site_station_code,
                          function(x) { u <- unique(x[!is.na(x)]); if (length(u) == 1) u else "CUSTOM" })
    need_sn <- is.na(out$sn)
    out$sn[need_sn] <- unname(first_sn[out$site_station_code[need_sn]])
    out$logger_type <- unname(model_by_st[out$site_station_code])
    out$logger_type[is.na(out$logger_type)] <- "CUSTOM"
  } else {
    out$logger_type <- "CUSTOM"
  }
  out$metric <- metric

  out <- out[, c("site_station_code", "sn", "timestamp", value_name, "logger_type", "metric")]

  # ---- per-station summary ----
  if (nrow(out) > 0) {
    sp <- split(out, out$site_station_code)
    rep$stations <- data.frame(
      station  = names(sp),
      records  = vapply(sp, nrow, integer(1)),
      start    = vapply(sp, function(d) format(min(d$timestamp), "%Y-%m-%d"), character(1)),
      end      = vapply(sp, function(d) format(max(d$timestamp), "%Y-%m-%d"), character(1)),
      matched  = names(sp) %in% meta_stations,
      stringsAsFactors = FALSE, row.names = NULL
    )
  } else {
    rep$stations <- data.frame(station = character(0), records = integer(0), start = character(0),
                               end = character(0), matched = logical(0))
  }
  rep$n_records  <- nrow(out)
  rep$n_stations <- length(unique(out$site_station_code))
  rep$matched_stations <- intersect(unique(out$site_station_code), meta_stations)

  list(data = out, report = rep)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
