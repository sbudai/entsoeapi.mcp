#' Parse a date string to a Europe/Brussels POSIXct
#'
#' An unparseable value raises an error naming the argument and the expected
#' format, so the LLM can correct the call. Without it, `ymd()` quietly
#' returns `NA`, and the error surfacing later from entsoeapi does not say
#' which value was wrong.
#'
#' @param ts A date string in `"YYYY-MM-DD"` format, or a `POSIXct` object
#'   (passed through unchanged).
#' @param tz Time zone string passed to `lubridate::ymd()`; defaults to
#'   `"Europe/Brussels"` (CET/CEST). The legacy `"CET"` zone is missing on
#'   newer systems (e.g. Ubuntu 26.04), where R silently falls back to UTC.
#' @param arg Name used in the error message; defaults to the variable
#'   passed as `ts` (e.g. `period_start`).
#'
#' @importFrom lubridate ymd
#'
#' @return a vector of class POSIXct
#'
#' @noRd
parse_date <- function(
  ts,
  tz = "Europe/Brussels",
  arg = if (is.name(substitute(ts))) deparse(substitute(ts)) else "date"
) {
  if (inherits(x = ts, what = "POSIXct")) return(ts)
  out <- if (is.character(ts) && length(ts) == 1L && !is.na(ts)) {
    suppressWarnings(ymd(ts, tz = tz))  # nolint: object_usage_linter
  }
  if (length(out) != 1L || is.na(out)) {
    got <- paste(deparse(ts), collapse = " ")
    stop(
      arg, " must be a date in YYYY-MM-DD format (e.g. '2024-03-15'), got ",
      got,
      call. = FALSE
    )
  }
  out
}


#' Drop constant metadata columns from a tidy time-series data frame.
#'
#' entsoeapi tidy output repeats domain names, currency codes, and unit labels
#' on every row. Removing them can cut CSV payload size by 50%+ with no loss
#' of information (the LLM already knows the query context).
#'
#' Columns are dropped only when: (a) every non-NA value is identical, AND
#' (b) the column name does not match any of the "always keep" patterns below.
#'
#' @param df the dataframe for columnwise shrinkage
#' @param keep_pattern patterns for columns that are always informative
#'   even when constant
#'
#' @return the dataframe without uninformative constant columns
#'
#' @noRd
slim_ts <- function(
  df,
  keep_pattern = paste(
    "eic", "name", "start", "end", "position", "price",
    "quantity", "amount", "value", "rate", "type",
    # unit identifiers: the plant (registered resource / production unit) and
    # generator (psr) EICs are constant in a single-plant result, but they are
    # the keys the caller needs, so they must survive the pruning
    "(resource|production|psr)_mrid",
    # the constant value is the answer here: which way the volumes went, why a
    # unit is out, whether the outage was cancelled
    "direction", "reason", "status", "(acquiring|connecting)_domain_mrid",
    sep = "|"
  )
) {
  if (!is.data.frame(df) || nrow(df) == 0L) return(df)

  is_constant <- vapply(
    X = df,
    FUN = \(col) {
      vals <- col[!is.na(col)]
      length(vals) == 0L || length(unique(vals)) == 1L
    },
    FUN.VALUE = logical(1L)
  )

  keep_always <- grepl(
    pattern = keep_pattern,
    x = names(df),
    ignore.case = TRUE
  )
  df[, !(is_constant & !keep_always), drop = FALSE]
}


#' Add a Central European wall-clock twin of each point timestamp column.
#'
#' entsoeapi returns point timestamps (`ts_point_dt_start`,
#' `bid_ts_point_dt_start`) as UTC instants, but questions are asked about
#' local delivery days. The sandboxed DuckDB cannot load the ICU extension,
#' so `timezone()` / `AT TIME ZONE` are unavailable, and a fixed
#' `+ INTERVAL 2 HOUR` shift is wrong for part of every DST changeover day.
#' The conversion is therefore done here, in R, where the tz database is
#' available.
#'
#' The new column (`<col>_cet`) is placed right after its source. It holds
#' the Europe/Brussels wall-clock time (CET in winter, CEST in summer) stored
#' as a zone-less TIMESTAMP: the instant is shifted with `force_tz()` so
#' that DuckDB, which stores the UTC instant, shows the local clock reading.
#' All EU zones change clocks at the same instant, so other EU areas are a
#' constant offset from this column (GB/IE/PT -1 h, FI/Baltics/GR/RO/BG +1 h).
#'
#' @param df A data frame.
#' @param tz Reference time zone; defaults to `"Europe/Brussels"`.
#'
#' @importFrom lubridate force_tz with_tz
#'
#' @return `df` with one extra `_cet` column per POSIXct `*point_dt_start`
#'   column.
#'
#' @noRd
add_cet_time <- function(df, tz = "Europe/Brussels") {
  cols <- grep(pattern = "point_dt_start$", x = names(df), value = TRUE)
  for (col in cols) {
    if (!inherits(x = df[[col]], what = "POSIXct")) next
    new <- paste0(col, "_cet")
    old_names <- names(df)
    df[[new]] <- force_tz(  # nolint: object_usage_linter
      time = with_tz(time = df[[col]], tzone = tz),  # nolint: object_usage_linter
      tzone = "UTC"
    )
    df <- df[append(x = old_names, values = new, after = match(col, old_names))]
  }
  df
}


#' Refuse a period without a day in it.
#'
#' @param args_list Named list of the tool's arguments; checked only when it
#'   has both a `period_start` and a `period_end`.
#'
#' @return `NULL`, invisibly; raises an error naming the dates to pass.
#'
#' @noRd
check_period_args <- function(args_list) {
  period_start <- args_list[["period_start"]]
  period_end <- args_list[["period_end"]]
  if (is.null(period_start) || is.null(period_end)) return(invisible(NULL))
  from <- parse_date(ts = period_start)
  to <- parse_date(ts = period_end)
  if (to < from) {
    stop(
      "period_end (", format(to, "%Y-%m-%d"), ") is before period_start (",
      format(from, "%Y-%m-%d"), ")",
      call. = FALSE
    )
  }
  if (to == from) {
    stop(
      "period_end is exclusive, so a period from ", format(from, "%Y-%m-%d"),
      " to the same day is empty; pass period_end = '",
      format(as.Date(format(from, "%Y-%m-%d")) + 1L), "' to get that day",
      call. = FALSE
    )
  }
  invisible(NULL)
}


#' Cache a data frame in the session DuckDB and return an envelope.
#'
#' Used by the 22 time-series tools to push the full result into an in-memory
#' DuckDB table; the LLM then aggregates / filters / joins via the `sql_query`
#' tool. Constant metadata columns are dropped first via `slim_ts()` — they
#' waste DuckDB space *and* preview tokens — and `add_cet_time()` adds the
#' Central European wall-clock column next to each point timestamp.
#'
#' Falls back to `safe_to_csv()` for NULL / empty frames and non-data-frame
#' results (occasional `entsoeapi` helpers return nested lists).
#'
#' When ENTSO-E has no data for the query it answers with an acknowledgement
#' document, which entsoeapi returns as a one-row frame with only
#' `created_date_time`, `reason_code` and `reason_text`. `slim_ts()` would
#' drop all three as constant and DuckDB refuses a frame without columns, so
#' that frame is reported as `(no data)` with the API's reason instead.
#'
#' The tools pipe the `entsoeapi` call straight into this function, so `df`
#' arrives as an unevaluated promise. The cache is checked BEFORE `df` is
#' touched: when the same call was already made in this session, the API
#' request is never sent and the cached table is described instead. Do not
#' reference `df` above that check.
#'
#' A period without a day in it (`period_end` is exclusive) is explained
#' before anything else: ENTSO-E would just answer that it has no data.
#'
#' @param df A data frame, or NULL / empty / list (handled gracefully).
#' @param prefix Short label for the cached table name, e.g. `"load_actual"`.
#' @param args_list Named list of identifying args (hashed into the suffix).
#'
#' @return The envelope text produced by `db_store()` / `db_describe()`, or a
#'   fallback string.
#'
#' @importFrom DBI dbExistsTable
#'
#' @noRd
safe_to_cache <- function(df, prefix, args_list) {
  check_period_args(args_list = args_list)
  table <- db_table_name(prefix = prefix, args_list = args_list)  # nolint: object_usage_linter
  if (dbExistsTable(conn = db_con(), name = table)) {  # nolint: object_usage_linter
    return(db_describe(name = table))  # nolint: object_usage_linter
  }
  if (is.null(df) || (is.data.frame(df) && nrow(df) == 0L)) return("(no data)")
  if (!is.data.frame(df)) return(safe_to_csv(df))
  ack_cols <- c("created_date_time", "reason_code", "reason_text")
  if (all(names(df) %in% ack_cols)) {
    reason <- paste(unique(df$reason_text), collapse = "; ")
    return(paste0("(no data) ", reason))
  }
  df <- add_cet_time(df = slim_ts(df = df))
  db_store(df = df, prefix = prefix, args_list = args_list)  # nolint: object_usage_linter
}


#' Serialise a data frame to CSV, slimming and capping rows to avoid
#' overwhelming the LLM context window.
#'
#' Compared with JSON, CSV omits repeated column keys on every row, typically
#' reducing output size 60-70% for wide time-series data frames. A truncation
#' notice is appended when rows are dropped so the LLM knows data is partial.
#'
#' @param df a dataframe to convert to CSV
#' @param max_rows how many rows of the dataframe to include
#' @param slim drop constant columns with `slim_ts()`? Defaults to `TRUE`.
#'
#' @importFrom utils capture.output write.csv
#' @importFrom jsonlite toJSON
#'
#' @return a CSV string; falls back to JSON for non-data-frame inputs
#'
#' @noRd
safe_to_csv <- function(df, max_rows = 100L, slim = TRUE) {
  if (is.null(df) || (is.data.frame(df) && nrow(df) == 0L)) return("(no data)")
  if (is.data.frame(df)) {
    total_rows <- nrow(df)
    if (slim) df <- slim_ts(df)
    truncated <- nrow(df) > max_rows
    if (truncated) df <- df[seq_len(max_rows), ]
    out <- write.csv(x = df, file = stdout(), row.names = FALSE) |>
      capture.output() |>
      paste(collapse = "\n")
    if (truncated) {
      out <- paste0(
        out,
        "\n# truncated: showing ", max_rows, " of ", total_rows, " rows"
      )
    }
    return(out)
  }
  # Fallback for non-data-frame results (e.g. nested lists)
  toJSON(x = df, auto_unbox = TRUE, date_format = "ISO8601", na = "null")  # nolint: object_usage_linter
}
