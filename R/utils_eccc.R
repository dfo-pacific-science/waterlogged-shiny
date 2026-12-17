# =============================================================================
# ECCC (Environment and Climate Change Canada) climate data helpers
# =============================================================================
#
# Thin wrappers around the MSC GeoMet OGC API (https://api.weather.gc.ca)
# used to pull weather-station air temperature as a read-only overlay series.
#
# Collections used:
#   climate-stations  — station metadata (lon/lat from geometry, record spans)
#   climate-hourly    — hourly TEMP (subset of stations only)
#   climate-daily     — daily MEAN/MIN/MAX_TEMPERATURE
#
# Time zone note: the API's LOCAL_DATE is local *standard* time (no DST),
# i.e. PST for BC stations. The app treats logger timestamps as PST wall-clock
# labelled tz = "UTC" (see inst/misc/TODO_timezones.md), so LOCAL_DATE is
# parsed with tz = "UTC" and lines up with logger data without conversion.
#
# Licence: ECCC Data Servers End-use Licence. Attribution required:
#   "Data Source: Environment and Climate Change Canada"
#
# No Shiny code here — these are plain functions so they can be unit-tested
# from the console and reused by other modules.
# =============================================================================

ECCC_API_BASE <- "https://api.weather.gc.ca/collections"
ECCC_PAGE_LIMIT <- 10000L

# GET a collection's /items endpoint and return the parsed JSON list.
# Stops with a human-readable message on any network / HTTP / parse failure.
eccc_get_items <- function(collection, query, timeout_sec = 60) {
  url <- paste0(ECCC_API_BASE, "/", collection, "/items")
  query <- c(list(f = "json"), query)

  resp <- tryCatch(
    httr::GET(url, query = query, httr::timeout(timeout_sec),
              httr::user_agent("waterlogged-shiny (https://github.com/dfo-pacific-science/waterlogged)")),
    error = function(e) stop(paste0("Could not reach api.weather.gc.ca: ", conditionMessage(e)), call. = FALSE)
  )
  if (httr::http_error(resp)) {
    stop(sprintf("ECCC API returned HTTP %s for %s", httr::status_code(resp), collection), call. = FALSE)
  }
  txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  tryCatch(
    jsonlite::fromJSON(txt, simplifyVector = TRUE),
    error = function(e) stop("ECCC API returned a response that could not be parsed as JSON.", call. = FALSE)
  )
}

# Pull a column out of a features$properties data.frame, returning NA if absent.
.eccc_prop <- function(props, name, n) {
  if (!is.null(props) && name %in% names(props)) props[[name]] else rep(NA, n)
}

# Parse ECCC "YYYY-MM-DD HH:MM:SS" (or NULL/NA) strings into POSIXct tz="UTC".
.eccc_parse_dt <- function(x) {
  x <- as.character(x)
  x[x %in% c("", "NA", "NULL")] <- NA_character_
  out <- as.POSIXct(x, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  miss <- is.na(out) & !is.na(x)
  if (any(miss)) out[miss] <- as.POSIXct(x[miss], format = "%Y-%m-%d", tz = "UTC")
  out
}

#' Find ECCC climate stations around a point.
#'
#' @param lon,lat Centre of the search (decimal degrees).
#' @param pad_deg Half-width of the bounding box in degrees (default 1.5).
#' @param limit Max features to request (API max 10000).
#' @return data.frame with columns stn_id, climate_id, name, prov, lon, lat,
#'   elev, has_hourly, hly_first, hly_last, dly_first, dly_last, dist_km —
#'   sorted by distance. Zero-row data.frame if none found.
eccc_stations_bbox <- function(lon, lat, pad_deg = 1.5, limit = 2000L) {
  stopifnot(is.numeric(lon), is.numeric(lat), length(lon) == 1, length(lat) == 1)
  bbox <- paste(c(lon - pad_deg, lat - pad_deg, lon + pad_deg, lat + pad_deg), collapse = ",")
  js <- eccc_get_items("climate-stations", list(bbox = bbox, limit = limit))

  feats <- js$features
  empty <- data.frame(stn_id = integer(0), climate_id = character(0), name = character(0),
                      prov = character(0), lon = numeric(0), lat = numeric(0), elev = numeric(0),
                      has_hourly = logical(0),
                      hly_first = as.POSIXct(character(0), tz = "UTC"), hly_last = as.POSIXct(character(0), tz = "UTC"),
                      dly_first = as.POSIXct(character(0), tz = "UTC"), dly_last = as.POSIXct(character(0), tz = "UTC"),
                      dist_km = numeric(0), stringsAsFactors = FALSE)
  if (is.null(feats) || length(feats) == 0 || NROW(feats) == 0) return(empty)

  props <- feats$properties
  n <- NROW(props)
  # geometry$coordinates is a list of c(lon, lat) when simplified
  coords <- feats$geometry$coordinates
  if (is.list(coords)) {
    coord_mat <- do.call(rbind, lapply(coords, function(cc) if (length(cc) >= 2) as.numeric(cc[1:2]) else c(NA, NA)))
  } else {
    coord_mat <- matrix(as.numeric(coords), ncol = 2)
  }

  out <- data.frame(
    stn_id     = suppressWarnings(as.integer(.eccc_prop(props, "STN_ID", n))),
    climate_id = as.character(.eccc_prop(props, "CLIMATE_IDENTIFIER", n)),
    name       = as.character(.eccc_prop(props, "STATION_NAME", n)),
    prov       = as.character(.eccc_prop(props, "PROV_STATE_TERR_CODE", n)),
    lon        = coord_mat[, 1],
    lat        = coord_mat[, 2],
    elev       = suppressWarnings(as.numeric(.eccc_prop(props, "ELEVATION", n))),
    has_hourly = toupper(as.character(.eccc_prop(props, "HAS_HOURLY_DATA", n))) == "Y",
    hly_first  = .eccc_parse_dt(.eccc_prop(props, "HLY_FIRST_DATE", n)),
    hly_last   = .eccc_parse_dt(.eccc_prop(props, "HLY_LAST_DATE", n)),
    dly_first  = .eccc_parse_dt(.eccc_prop(props, "DLY_FIRST_DATE", n)),
    dly_last   = .eccc_parse_dt(.eccc_prop(props, "DLY_LAST_DATE", n)),
    stringsAsFactors = FALSE
  )
  # HAS_HOURLY_DATA is not always set even when an hourly record span exists
  out$has_hourly <- (out$has_hourly %in% TRUE) | !is.na(out$hly_last)
  out <- out[!is.na(out$lon) & !is.na(out$lat), , drop = FALSE]
  if (nrow(out) == 0) return(empty)

  out$dist_km <- geosphere::distHaversine(cbind(out$lon, out$lat), c(lon, lat)) / 1000
  out <- out[order(out$dist_km), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Fetch an ECCC station's air temperature series.
#'
#' @param climate_id CLIMATE_IDENTIFIER string (e.g. "1108395").
#' @param start,end Date / POSIXct / "YYYY-MM-DD" bounds (inclusive).
#' @param interval "hourly" (TEMP) or "daily" (MEAN_TEMPERATURE, plus min/max).
#' @param progress Optional function(i_page, n_rows_so_far) called after each page.
#' @return data.frame(timestamp = POSIXct tz "UTC", value = numeric) sorted by
#'   time with NA values dropped. Daily results also carry value_min / value_max.
#'   Zero-row data.frame if the station has no data in the window.
eccc_fetch_temp <- function(climate_id, start, end, interval = c("hourly", "daily"), progress = NULL) {
  interval <- match.arg(interval)
  stopifnot(length(climate_id) == 1, nzchar(climate_id))

  fmt_dt <- function(x, is_end = FALSE) {
    if (inherits(x, "POSIXt")) return(format(x, "%Y-%m-%dT%H:%M:%S", tz = "UTC"))
    d <- if (inherits(x, "Date")) x else as.Date(as.character(x), tz = "UTC")
    paste0(format(d, "%Y-%m-%d"), if (is_end) "T23:59:59" else "T00:00:00")
  }
  datetime <- paste0(fmt_dt(start), "/", fmt_dt(end, is_end = TRUE))

  if (interval == "hourly") {
    collection <- "climate-hourly"
    props <- "LOCAL_DATE,TEMP"
  } else {
    collection <- "climate-daily"
    props <- "LOCAL_DATE,MEAN_TEMPERATURE,MIN_TEMPERATURE,MAX_TEMPERATURE"
  }

  pages <- list()
  offset <- 0L
  page_i <- 0L
  repeat {
    js <- eccc_get_items(collection, list(
      CLIMATE_IDENTIFIER = climate_id,
      datetime = datetime,
      properties = props,
      sortby = "LOCAL_DATE",
      skipGeometry = "true",
      limit = ECCC_PAGE_LIMIT,
      offset = offset
    ))
    feats <- js$features
    n_ret <- if (is.null(feats)) 0L else NROW(feats)
    if (n_ret > 0) pages[[length(pages) + 1]] <- feats$properties
    page_i <- page_i + 1L
    if (is.function(progress)) progress(page_i, sum(vapply(pages, NROW, integer(1))))

    n_matched <- if (!is.null(js$numberMatched)) js$numberMatched else NA
    offset <- offset + n_ret
    if (n_ret < ECCC_PAGE_LIMIT || (!is.na(n_matched) && offset >= n_matched)) break
    if (page_i > 200) break  # safety valve (~2M rows)
  }

  empty <- data.frame(timestamp = as.POSIXct(character(0), tz = "UTC"), value = numeric(0))
  if (length(pages) == 0) return(empty)
  props_df <- do.call(rbind, lapply(pages, function(p) {
    p <- as.data.frame(p, stringsAsFactors = FALSE)
    for (col in strsplit(props, ",")[[1]]) if (!col %in% names(p)) p[[col]] <- NA
    p[, strsplit(props, ",")[[1]], drop = FALSE]
  }))

  ts <- .eccc_parse_dt(props_df$LOCAL_DATE)
  if (interval == "hourly") {
    out <- data.frame(timestamp = ts, value = suppressWarnings(as.numeric(props_df$TEMP)))
  } else {
    out <- data.frame(timestamp = ts,
                      value     = suppressWarnings(as.numeric(props_df$MEAN_TEMPERATURE)),
                      value_min = suppressWarnings(as.numeric(props_df$MIN_TEMPERATURE)),
                      value_max = suppressWarnings(as.numeric(props_df$MAX_TEMPERATURE)))
    # Fall back to (min+max)/2 when the mean is missing but both extremes exist
    fill <- is.na(out$value) & !is.na(out$value_min) & !is.na(out$value_max)
    out$value[fill] <- (out$value_min[fill] + out$value_max[fill]) / 2
  }
  out <- out[!is.na(out$timestamp) & !is.na(out$value), , drop = FALSE]
  out <- out[order(out$timestamp), , drop = FALSE]
  rownames(out) <- NULL
  out
}
