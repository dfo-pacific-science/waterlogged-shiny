# module_import_wizard.R
# Step-by-step modal wizard for importing temperature time series from
# arbitrary CSV layouts. Reusable: instantiate once per metric.
#
#   import_wizard_ui(id)                                    -> trigger button
#   import_wizard_server(id, metric, metadata, on_import)   -> module server
#
# metric    : "watertemp" | "airtemp"
# metadata  : reactive() returning the station metadata data.frame
# on_import : function(bound_df, report) called when the user clicks Import
#
# Parsing logic lives in utils_custom_import.R (pure, testable).

# =============================================================================
# UI
# =============================================================================
import_wizard_ui <- function(id, label = "Open Import Wizard") {
  ns <- NS(id)
  actionButton(ns("open"), label,
    class = "btn-primary", icon = icon("magic"), width = "100%",
    style = "color: #ffffff; background-color: #233d4d; border-color: #233d4d;")
}

# =============================================================================
# Small presentational helpers
# =============================================================================

# Spreadsheet-style example table. `highlight` = column names to tint.
.wiz_example_table <- function(df, highlight = character(0), caption = NULL) {
  th_style <- function(col) paste0(
    "padding: 4px 8px; border: 1px solid #cfd8dc; font-weight: bold; font-size: 12px; white-space: nowrap;",
    if (col %in% highlight) " background: #e3f2fd; color: #0d47a1;" else " background: #eceff1;")
  td_style <- function(col) paste0(
    "padding: 3px 8px; border: 1px solid #e0e0e0; font-size: 12px; white-space: nowrap;",
    if (col %in% highlight) " background: #f3f9ff;" else "")
  tags$div(
    style = "overflow-x: auto; margin: 8px 0 4px 0;",
    if (!is.null(caption)) tags$div(style = "font-size: 11px; color: #777; margin-bottom: 3px;", caption),
    tags$table(
      style = "border-collapse: collapse; font-family: Menlo, Consolas, monospace;",
      tags$thead(tags$tr(lapply(names(df), function(n) tags$th(style = th_style(n), n)))),
      tags$tbody(lapply(seq_len(nrow(df)), function(i)
        tags$tr(lapply(names(df), function(n) tags$td(style = td_style(n), as.character(df[i, n]))))))
    )
  )
}

.wiz_step_title <- function(n, total, text) {
  tags$div(
    style = "display: flex; align-items: center; gap: 12px; margin-bottom: 12px;",
    tags$span(style = "background: #233d4d; color: #fff; border-radius: 12px; padding: 2px 10px; font-size: 12px; font-weight: bold;",
              sprintf("Step %d of %d", n, total)),
    tags$span(style = "font-size: 17px; font-weight: bold; color: #233d4d;", text)
  )
}

.wiz_help <- function(...) tags$p(style = "font-size: 13px; color: #555; margin: 0 0 10px 0;", ...)

.wiz_error <- function(msg) {
  if (is.null(msg) || !nzchar(msg)) return(NULL)
  tags$div(style = "margin-top: 10px; padding: 8px 12px; background: #fdecea; color: #b71c1c; border-radius: 4px; font-size: 13px;",
           icon("exclamation-circle"), " ", msg)
}

.wiz_or_blank <- function(x, choices) if (!is.null(x) && x %in% choices) x else NULL

# =============================================================================
# Server
# =============================================================================
import_wizard_server <- function(id, metric, metadata, on_import) {
  stopifnot(metric %in% c("watertemp", "airtemp"))
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    metric_label <- if (metric == "watertemp") "water temperature" else "air temperature"
    value_name   <- if (metric == "watertemp") "watertemp_C" else "airtemp_C"
    N_STEPS <- 7L

    # ---- wizard state ---------------------------------------------------------
    st <- reactiveValues(
      step = 1L, error = NULL,
      files = NULL, skip_on = FALSE, skip = 0L,
      layout = "column", station_col = NULL, station_key = "site_station_code", file_map = NULL,
      shape = "wide", param_col = NULL, value_col = NULL, param_values = NULL,
      ts_col = NULL, ts_fmt = "ymd_hms", split_dt = FALSE,
      date_col = NULL, date_fmt = "ymd", time_col = NULL, time_fmt = "24h",
      temp_col = NULL, is_f = FALSE, trim = TRUE,
      preview = NULL
    )

    reset_state <- function() {
      st$step <- 1L; st$error <- NULL; st$files <- NULL; st$skip_on <- FALSE; st$skip <- 0L
      st$layout <- "column"; st$station_col <- NULL; st$station_key <- "site_station_code"; st$file_map <- NULL
      st$shape <- "wide"; st$param_col <- NULL; st$value_col <- NULL; st$param_values <- NULL
      st$ts_col <- NULL; st$ts_fmt <- "ymd_hms"; st$split_dt <- FALSE
      st$date_col <- NULL; st$date_fmt <- "ymd"; st$time_col <- NULL; st$time_fmt <- "24h"
      st$temp_col <- NULL; st$is_f <- FALSE; st$trim <- TRUE; st$preview <- NULL
    }

    # Column names: union across files, honouring skip rows
    columns <- reactive({
      f <- st$files; if (is.null(f) || nrow(f) == 0) return(character(0))
      cols <- unlist(lapply(f$datapath, peek_csv_header, skip = st$skip))
      unique(cols[!is.na(cols) & nzchar(cols)])
    })

    # Small sample of the first file (for live checks)
    sample_rows <- reactive({
      f <- st$files; if (is.null(f) || nrow(f) == 0) return(NULL)
      tryCatch(utils::read.csv(f$datapath[1], header = TRUE, skip = st$skip, nrows = 200,
                               check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character",
                               fileEncoding = "UTF-8-BOM", strip.white = TRUE),
               error = function(e) NULL)
    })

    meta_metric <- reactive({
      m <- metadata(); if (is.null(m)) return(NULL)
      m$metric <- tolower(trimws(gsub("\\s+", "", as.character(m$metric))))
      m[m$metric == metric, , drop = FALSE]
    })
    meta_stations <- reactive({ m <- meta_metric(); if (is.null(m)) character(0) else sort(unique(m$site_station_code)) })

    # ---- open / close ---------------------------------------------------------
    observeEvent(input$open, {
      reset_state()
      showModal(modalDialog(
        title = tags$span(icon("magic"), sprintf(" Import %s from custom CSV files", metric_label)),
        size = "l", easyClose = FALSE,
        uiOutput(ns("body")),
        footer = tags$div(
          style = "display: flex; justify-content: space-between; align-items: center;",
          modalButton("Cancel"),
          tags$div(
            actionButton(ns("back"), "Back", icon = icon("arrow-left"), class = "btn-default"),
            uiOutput(ns("next_btn"), inline = TRUE)
          )
        )
      ))
    })

    output$next_btn <- renderUI({
      if (st$step < N_STEPS) {
        actionButton(ns("nxt"), "Next", icon = icon("arrow-right"), class = "btn-primary",
                     style = "color:#fff; background-color:#233d4d; border-color:#233d4d; margin-left: 6px;")
      } else {
        ok <- !is.null(st$preview) && !is.null(st$preview$data) &&
          length(st$preview$report$matched_stations) > 0
        actionButton(ns("import"), "Import", icon = icon("file-import"),
                     class = if (ok) "btn-success" else "btn-default",
                     style = if (ok) "color:#fff; margin-left: 6px;" else "margin-left: 6px;",
                     disabled = if (ok) NULL else "disabled")
      }
    })

    observe({ shinyjs::toggleState("back", condition = st$step > 1L) })

    # ---- step bodies ----------------------------------------------------------
    output$body <- renderUI({
      st$error  # take dependency so errors re-render
      switch(as.character(st$step),
        "1" = step_files(), "2" = step_layout(), "3" = step_station(),
        "4" = step_shape(), "5" = step_datetime(), "6" = step_values(), "7" = step_review())
    })

    # Step 1 ------------------------------------------------------------------
    step_files <- function() {
      f <- st$files
      tagList(
        .wiz_step_title(1, N_STEPS, "Choose your CSV files"),
        .wiz_help("Select one or more CSV files containing ", metric_label, " readings. ",
                  "Nothing is imported yet; the next steps describe how the files are laid out."),
        fileInput(ns("files"), NULL, multiple = TRUE, accept = c(".csv", "text/csv"),
                  placeholder = "Choose CSV file(s)...", width = "100%"),
        if (!is.null(f) && nrow(f) > 0) tags$ul(
          style = "font-size: 12px; color: #555; padding-left: 18px; margin-top: -8px;",
          lapply(seq_len(nrow(f)), function(i) tags$li(sprintf("%s (%s KB)", f$name[i], format(round(f$size[i] / 1024), big.mark = ","))))
        ),
        checkboxInput(ns("skip_on"), "Skip header rows (file has notes or titles above the column names)", value = isTRUE(st$skip_on)),
        conditionalPanel(sprintf("input['%s'] == true", ns("skip_on")),
          numericInput(ns("skip"), "Number of rows to skip before the column-name row:", value = st$skip, min = 0, max = 100, step = 1, width = "320px"),
          .wiz_example_table(
            data.frame(` ` = c("1", "2", "3", "4"),
                       A = c("Exported from DemoLogger", "Site: FROG_WE_02", "DateTime", "2024-07-01 13:30:00"),
                       B = c("", "", "Temp_C", "12.3"), check.names = FALSE),
            caption = "Example: rows 1-2 are notes, so skip 2 rows; row 3 holds the column names.")),
        if (length(columns()) > 0) tags$div(style = "font-size: 12px; color: #2e7d32; margin-top: 6px;",
          icon("check"), " Columns detected: ", tags$code(paste(columns(), collapse = ", "))),
        .wiz_error(st$error)
      )
    }

    observeEvent(input$files, { st$files <- input$files; st$error <- NULL })
    observeEvent(input$skip_on, { st$skip_on <- isTRUE(input$skip_on); if (!st$skip_on) st$skip <- 0L })
    observeEvent(input$skip, { v <- suppressWarnings(as.integer(input$skip)); st$skip <- if (is.na(v) || v < 0) 0L else v })

    # Step 2 ------------------------------------------------------------------
    step_layout <- function() {
      tagList(
        .wiz_step_title(2, N_STEPS, "How are stations organised?"),
        radioButtons(ns("layout"), NULL, selected = st$layout, width = "100%",
          choiceNames = list(
            tags$span(tags$strong("A. "), "One file holds data for several stations, with a station or ID column"),
            tags$span(tags$strong("B. "), "Separate file(s) for each station (no station column)")),
          choiceValues = c("column", "per_file")),
        fluidRow(
          column(6, .wiz_example_table(
            data.frame(Station = c("FROG_WE_02", "FROG_WE_02", "SLUG_ST_02"),
                       DateTime = c("2024-07-01 13:00", "2024-07-01 14:00", "2024-07-01 13:00"),
                       Temp_C = c("12.3", "12.5", "15.1")),
            highlight = "Station", caption = "A: station column inside the file")),
          column(6, .wiz_example_table(
            data.frame(File = c("FROG_WE_02_spring.csv", "FROG_WE_02_fall.csv", "SLUG_ST_02.csv"),
                       Contents = c("DateTime, Temp_C", "DateTime, Temp_C", "DateTime, Temp_C")),
            highlight = "File", caption = "B: one or more files per station"))
        ),
        .wiz_error(st$error)
      )
    }
    observeEvent(input$layout, { st$layout <- input$layout })

    # Step 3 ------------------------------------------------------------------
    step_station <- function() {
      cols <- columns()
      if (st$layout == "column") {
        tagList(
          .wiz_step_title(3, N_STEPS, "Which column identifies the station?"),
          .wiz_help("Pick the column that names the station or logger, and tell us which metadata field its values match."),
          fluidRow(
            column(6, selectInput(ns("station_col"), "Station / ID column:", choices = c("-- select --" = "", cols),
                                  selected = .wiz_or_blank(st$station_col, cols), width = "100%")),
            column(6, radioButtons(ns("station_key"), "Values in this column match metadata:", selected = st$station_key,
                                   choiceNames = list(tags$code("site_station_code"), tags$span(tags$code("sn"), " (logger serial number)")),
                                   choiceValues = c("site_station_code", "sn")))
          ),
          tags$div(style = "font-size: 12px; color: #555;",
            "Stations in metadata for ", metric_label, ": ",
            if (length(meta_stations())) tags$code(paste(meta_stations(), collapse = ", ")) else tags$em("none found")),
          .wiz_error(st$error)
        )
      } else {
        f <- st$files
        m <- meta_metric()
        sn2st <- if (!is.null(m)) stats::setNames(m$site_station_code, as.character(m$sn)) else NULL
        tagList(
          .wiz_step_title(3, N_STEPS, "Assign each file to a station"),
          .wiz_help("Choose the metadata station for every file. Several files may belong to one station; they are bound together. ",
                    "Guesses are pre-filled when a station code or serial number appears in the file name."),
          if (length(meta_stations()) == 0) .wiz_error(sprintf("No stations with metric '%s' in the metadata. Upload metadata first.", metric)),
          tags$table(style = "width: 100%; font-size: 13px;",
            tags$thead(tags$tr(tags$th(style = "padding: 4px;", "File"), tags$th(style = "padding: 4px; width: 45%;", "Station"))),
            tags$tbody(lapply(seq_len(nrow(f)), function(i) {
              nm <- f$name[i]
              cur <- if (!is.null(st$file_map) && nm %in% names(st$file_map)) st$file_map[[nm]] else
                guess_station_from_filename(nm, meta_stations(), if (!is.null(m)) m$sn, sn2st)
              tags$tr(
                tags$td(style = "padding: 4px; word-break: break-all;", nm),
                tags$td(style = "padding: 4px;",
                  selectInput(ns(paste0("map_", i)), NULL, choices = c("-- select --" = "", meta_stations()),
                              selected = .wiz_or_blank(cur, meta_stations()), width = "100%")))
            }))),
          .wiz_error(st$error)
        )
      }
    }
    observeEvent(input$station_col, { st$station_col <- input$station_col })
    observeEvent(input$station_key, { st$station_key <- input$station_key })

    collect_file_map <- function() {
      f <- st$files; if (is.null(f)) return(NULL)
      vals <- vapply(seq_len(nrow(f)), function(i) { v <- input[[paste0("map_", i)]]; if (is.null(v)) "" else v }, character(1))
      stats::setNames(vals, f$name)
    }

    # Step 4 ------------------------------------------------------------------
    step_shape <- function() {
      cols <- columns()
      smp  <- sample_rows()
      param_choices <- if (st$shape == "long" && !is.null(st$param_col) && !is.null(smp) && st$param_col %in% names(smp))
        sort(unique(trimws(smp[[st$param_col]]))) else character(0)
      tagList(
        .wiz_step_title(4, N_STEPS, sprintf("How is %s stored?", metric_label)),
        radioButtons(ns("shape"), NULL, selected = st$shape, width = "100%",
          choiceNames = list(
            tags$span(tags$strong("A. "), "In its own column (wide format)"),
            tags$span(tags$strong("B. "), "In a parameter column and a value column (long format)")),
          choiceValues = c("wide", "long")),
        fluidRow(
          column(6, .wiz_example_table(
            data.frame(DateTime = c("2024-07-01 13:00", "2024-07-01 14:00"), Temp_C = c("12.3", "12.5"), Battery_V = c("3.6", "3.6")),
            highlight = "Temp_C", caption = "A: wide, one column per measurement")),
          column(6, .wiz_example_table(
            data.frame(DateTime = c("2024-07-01 13:00", "2024-07-01 13:00", "2024-07-01 14:00"),
                       Parameter = c("Temperature", "Battery", "Temperature"), Value = c("12.3", "3.6", "12.5")),
            highlight = c("Parameter", "Value"), caption = "B: long, parameter name + value"))
        ),
        conditionalPanel(sprintf("input['%s'] == 'long'", ns("shape")),
          fluidRow(
            column(6, selectInput(ns("param_col"), "Parameter (key) column:", choices = c("-- select --" = "", cols),
                                  selected = .wiz_or_blank(st$param_col, cols), width = "100%")),
            column(6, selectInput(ns("value_col"), "Value column:", choices = c("-- select --" = "", cols),
                                  selected = .wiz_or_blank(st$value_col, cols), width = "100%"))
          ),
          if (length(param_choices)) selectizeInput(ns("param_values"),
            sprintf("Which parameter value(s) are %s?", metric_label), choices = param_choices,
            selected = intersect(st$param_values, param_choices), multiple = TRUE, width = "100%")
          else tags$div(style = "font-size: 12px; color: #777;", "Choose the parameter column to list its values.")
        ),
        .wiz_error(st$error)
      )
    }
    observeEvent(input$shape, { st$shape <- input$shape })
    observeEvent(input$param_col, { st$param_col <- input$param_col })
    observeEvent(input$value_col, { st$value_col <- input$value_col })
    observeEvent(input$param_values, { st$param_values <- input$param_values }, ignoreNULL = FALSE)

    # Step 5 ------------------------------------------------------------------
    step_datetime <- function() {
      cols <- columns()
      tagList(
        .wiz_step_title(5, N_STEPS, "Date and time"),
        .wiz_help("Pick the column holding the timestamp and its format. The check below parses the first rows of your file."),
        checkboxInput(ns("split_dt"), "Date and time are in separate columns", value = isTRUE(st$split_dt)),
        conditionalPanel(sprintf("input['%s'] != true", ns("split_dt")),
          fluidRow(
            column(5, selectInput(ns("ts_col"), "Date-time column:", choices = c("-- select --" = "", cols),
                                  selected = .wiz_or_blank(st$ts_col, cols), width = "100%")),
            column(7, selectInput(ns("ts_fmt"), "Format:", choices = CUSTOM_DATETIME_FORMATS, selected = st$ts_fmt, width = "100%"))
          )),
        conditionalPanel(sprintf("input['%s'] == true", ns("split_dt")),
          fluidRow(
            column(5, selectInput(ns("date_col"), "Date column:", choices = c("-- select --" = "", cols),
                                  selected = .wiz_or_blank(st$date_col, cols), width = "100%")),
            column(7, selectInput(ns("date_fmt"), "Date format:", choices = CUSTOM_DATE_FORMATS, selected = st$date_fmt, width = "100%"))
          ),
          fluidRow(
            column(5, selectInput(ns("time_col"), "Time column:", choices = c("-- select --" = "", cols),
                                  selected = .wiz_or_blank(st$time_col, cols), width = "100%")),
            column(7, selectInput(ns("time_fmt"), "Time format:", choices = CUSTOM_TIME_FORMATS, selected = st$time_fmt, width = "100%"))
          )),
        .wiz_example_table(
          data.frame(`Single column` = c("2024-07-01 13:30:00", "12/31/2017 6:00:00 PM"),
                     `Date column` = c("2024-07-01", "12/31/2017"), `Time column` = c("13:30", "6:00 PM"), check.names = FALSE),
          caption = "Either one date-time column, or separate date and time columns."),
        uiOutput(ns("dt_check")),
        tags$div(style = "font-size: 11px; color: #777; margin-top: 6px;",
          "Times are kept as written (no time-zone conversion), except ISO 8601 values with an offset, which are converted to UTC."),
        .wiz_error(st$error)
      )
    }
    observeEvent(input$split_dt, { st$split_dt <- isTRUE(input$split_dt) })
    observeEvent(input$ts_col,   { st$ts_col   <- input$ts_col })
    observeEvent(input$ts_fmt,   { st$ts_fmt   <- input$ts_fmt })
    observeEvent(input$date_col, { st$date_col <- input$date_col })
    observeEvent(input$date_fmt, { st$date_fmt <- input$date_fmt })
    observeEvent(input$time_col, { st$time_col <- input$time_col })
    observeEvent(input$time_fmt, { st$time_fmt <- input$time_fmt })

    dt_spec <- function() list(split_dt = st$split_dt, ts_col = st$ts_col, ts_fmt = st$ts_fmt,
                               date_col = st$date_col, date_fmt = st$date_fmt, time_col = st$time_col, time_fmt = st$time_fmt)

    dt_spec_complete <- function(s) {
      if (isTRUE(s$split_dt)) nzchar(s$date_col %||% "") && nzchar(s$time_col %||% "") else nzchar(s$ts_col %||% "")
    }

    output$dt_check <- renderUI({
      smp <- sample_rows(); s <- dt_spec()
      if (is.null(smp) || !dt_spec_complete(s)) return(NULL)
      need <- if (isTRUE(s$split_dt)) c(s$date_col, s$time_col) else s$ts_col
      if (!all(need %in% names(smp))) return(.wiz_error("Selected column(s) not found in the first file."))
      head5 <- smp[seq_len(min(5, nrow(smp))), , drop = FALSE]
      parsed <- tryCatch(parse_timestamp_spec(head5, s), error = function(e) rep(as.POSIXct(NA), nrow(head5)))
      raw <- if (isTRUE(s$split_dt)) paste(head5[[s$date_col]], head5[[s$time_col]]) else head5[[s$ts_col]]
      n_ok <- sum(!is.na(parsed))
      colr <- if (n_ok == length(parsed)) "#2e7d32" else if (n_ok > 0) "#ef6c00" else "#b71c1c"
      tagList(
        tags$div(style = sprintf("font-size: 12px; font-weight: bold; color: %s; margin-top: 8px;", colr),
          sprintf("Parsed %d of %d sample values", n_ok, length(parsed))),
        .wiz_example_table(data.frame(`Your value` = raw, `Parsed as` = ifelse(is.na(parsed), "(failed)", format(parsed, "%Y-%m-%d %H:%M:%S")), check.names = FALSE))
      )
    })

    # Step 6 ------------------------------------------------------------------
    step_values <- function() {
      cols <- columns()
      tagList(
        .wiz_step_title(6, N_STEPS, sprintf("%s values", tools::toTitleCase(metric_label))),
        if (st$shape == "wide") tagList(
          .wiz_help(sprintf("Pick the column holding %s readings.", metric_label)),
          selectInput(ns("temp_col"), sprintf("%s column:", tools::toTitleCase(metric_label)),
                      choices = c("-- select --" = "", cols), selected = .wiz_or_blank(st$temp_col, cols), width = "60%")
        ) else .wiz_help(sprintf("Values come from the '%s' column where '%s' is %s.",
                                 st$value_col %||% "?", st$param_col %||% "?", paste(st$param_values, collapse = " / "))),
        tags$div(style = "margin-top: 10px; padding: 10px; background: #fafafa; border: 1px solid #e0e0e0; border-radius: 4px;",
          tags$p(style = "font-size: 13px; margin: 0 0 6px 0;",
            "Values are stored in degrees Celsius (°C). If the files are in Fahrenheit, tick the box below and the values are converted."),
          checkboxInput(ns("is_f"), "Values in Fahrenheit °F", value = isTRUE(st$is_f))),
        .wiz_example_table(data.frame(`°F in file` = c("54.1", "55.4"), `stored as °C` = c("12.3", "13.0"), check.names = FALSE),
                           caption = "Conversion applied when the box is ticked"),
        .wiz_error(st$error)
      )
    }
    observeEvent(input$temp_col, { st$temp_col <- input$temp_col })
    observeEvent(input$is_f, { st$is_f <- isTRUE(input$is_f) })

    # Step 7 ------------------------------------------------------------------
    build_spec <- function() list(
      skip = st$skip, layout = st$layout, station_col = st$station_col, station_key = st$station_key,
      file_map = st$file_map, shape = st$shape, param_col = st$param_col, value_col = st$value_col,
      param_values = st$param_values, temp_col = st$temp_col, ts_col = st$ts_col, ts_fmt = st$ts_fmt,
      split_dt = st$split_dt, date_col = st$date_col, date_fmt = st$date_fmt, time_col = st$time_col,
      time_fmt = st$time_fmt, is_f = st$is_f, trim = st$trim)

    run_preview <- function() {
      st$preview <- tryCatch(
        build_custom_bound(st$files, build_spec(), metadata(), metric),
        error = function(e) list(data = NULL, report = list(error = conditionMessage(e))))
    }

    step_review <- function() {
      pv <- st$preview
      if (is.null(pv)) return(tagList(.wiz_step_title(7, N_STEPS, "Review"), .wiz_help("Preparing preview...")))
      rp <- pv$report
      tagList(
        .wiz_step_title(7, N_STEPS, "Review and import"),
        checkboxInput(ns("trim"), "Trim records to the deployment periods in the metadata", value = isTRUE(st$trim)),
        if (!is.null(rp$error)) .wiz_error(rp$error),
        if (!is.null(pv$data)) tagList(
          tags$div(style = "display: flex; gap: 18px; flex-wrap: wrap; font-size: 13px; margin: 6px 0 10px 0;",
            tags$span(tags$strong(format(rp$n_records, big.mark = ",")), " records"),
            tags$span(tags$strong(rp$n_stations), " station(s)"),
            tags$span(tags$strong(rp$n_files), " file(s)"),
            tags$span(style = if (rp$n_ts_na > 0) "color:#ef6c00;" else "", tags$strong(format(rp$n_ts_na, big.mark = ",")), " unparsed timestamps"),
            tags$span(style = if (rp$n_val_na > 0) "color:#ef6c00;" else "", tags$strong(format(rp$n_val_na, big.mark = ",")), " non-numeric values"),
            if (isTRUE(st$trim)) tags$span(tags$strong(format(rp$n_trimmed, big.mark = ",")), " trimmed"),
            if (rp$n_dups > 0) tags$span(tags$strong(format(rp$n_dups, big.mark = ",")), " duplicates removed")),
          tags$table(class = "table table-condensed", style = "font-size: 13px; margin-bottom: 8px;",
            tags$thead(tags$tr(tags$th("Station"), tags$th("Records"), tags$th("From"), tags$th("To"), tags$th("In metadata"))),
            tags$tbody(lapply(seq_len(nrow(rp$stations)), function(i) {
              r <- rp$stations[i, ]
              tags$tr(tags$td(r$station), tags$td(format(r$records, big.mark = ",")), tags$td(r$start), tags$td(r$end),
                      tags$td(if (r$matched) tags$span(style = "color:#2e7d32;", icon("check"), " yes")
                              else tags$span(style = "color:#b71c1c;", icon("times"), " no")))
            }))),
          if (length(rp$unmatched_stations)) .wiz_error(sprintf(
            "Station(s) not in metadata for %s: %s. Their records are kept but only matched stations can be processed downstream.",
            metric, paste(rp$unmatched_stations, collapse = ", "))),
          if (length(rp$matched_stations) == 0) .wiz_error("No station matched the metadata. Check the station column, file mapping, or metadata."),
          tags$div(style = "font-size: 12px; color: #555; margin-top: 6px;", "First rows:"),
          .wiz_example_table(local({
            d <- utils::head(pv$data[, c("site_station_code", "timestamp", value_name)], 5)
            d$timestamp <- format(d$timestamp, "%Y-%m-%d %H:%M:%S"); d[[value_name]] <- round(d[[value_name]], 2); d
          }))
        ),
        .wiz_error(st$error)
      )
    }
    observeEvent(input$trim, {
      new_val <- isTRUE(input$trim)
      if (identical(new_val, isTRUE(st$trim))) return()   # re-render of step 7 echoes the stored value
      st$trim <- new_val
      if (st$step == 7L) run_preview()
    })

    # ---- navigation -----------------------------------------------------------
    validate_step <- function(s) {
      cols <- columns()
      switch(as.character(s),
        "1" = if (is.null(st$files) || nrow(st$files) == 0) "Choose at least one CSV file."
              else if (length(cols) == 0) "Could not read column names. Check the file or the number of rows to skip.",
        "2" = NULL,
        "3" = if (st$layout == "column") {
                if (!nzchar(st$station_col %||% "")) "Choose the station / ID column."
              } else {
                fm <- collect_file_map(); st$file_map <- fm
                if (any(!nzchar(fm))) "Assign a station to every file."
              },
        "4" = if (st$shape == "long") {
                if (!nzchar(st$param_col %||% "") || !nzchar(st$value_col %||% "")) "Choose the parameter and value columns."
                else if (identical(st$param_col, st$value_col)) "Parameter and value columns must differ."
                else if (length(st$param_values) == 0) "Choose which parameter value(s) hold temperature."
              },
        "5" = {
                s5 <- dt_spec()
                if (!dt_spec_complete(s5)) "Choose the date-time column(s)."
                else if (isTRUE(s5$split_dt) && identical(s5$date_col, s5$time_col)) "Date and time columns must differ."
                else {
                  smp <- sample_rows()
                  ok <- tryCatch(sum(!is.na(parse_timestamp_spec(utils::head(smp, 50), s5))), error = function(e) 0)
                  if (ok == 0) "None of the sample timestamps parsed with this format. Pick a different format."
                }
              },
        "6" = if (st$shape == "wide" && !nzchar(st$temp_col %||% "")) sprintf("Choose the %s column.", metric_label),
        NULL)
    }

    observeEvent(input$nxt, {
      err <- validate_step(st$step)
      if (!is.null(err)) { st$error <- err; return() }
      st$error <- NULL
      st$step <- min(N_STEPS, st$step + 1L)
      if (st$step == N_STEPS) run_preview()
    })
    observeEvent(input$back, {
      st$error <- NULL
      st$step <- max(1L, st$step - 1L)
    })

    observeEvent(input$import, {
      pv <- st$preview
      if (is.null(pv) || is.null(pv$data) || length(pv$report$matched_stations) == 0) {
        st$error <- "Nothing to import."; return()
      }
      rp <- pv$report
      rp$source <- "custom"; rp$file_names <- st$files$name
      on_import(pv$data, rp)
      removeModal()
      showNotification(sprintf("%s import complete: %s records from %d station(s)",
                               tools::toTitleCase(metric_label), format(rp$n_records, big.mark = ","), rp$n_stations),
                       type = "message", duration = 5)
    })

    invisible(NULL)
  })
}
