# ============================================================
# Session-scoped DuckDB cache
# ============================================================
#
# Every time-series tool inserts its full result into an in-memory DuckDB
# database held inside the running R process. The LLM gets back a compact
# envelope (table name + row count + schema + 5-row preview + SQL hint)
# instead of capped CSV; aggregation happens inside the container via the
# new sql_query / list_tables / describe_table tools.
#
# Connection lifetime = container lifetime. The Docker config uses
# `docker run --rm -i`, so the DB dies when the MCP session ends - exactly
# the cleanup story we want for session scratch space.

# Package-level environment that holds the singleton connection.
# Using emptyenv() as parent prevents accidental fall-through to globalenv()
# if a NULL-returning lookup happens during lazy load.
.pkg_env <- new.env(parent = emptyenv())
# remarks on cached tables, by table name; see .range_note()
.pkg_env$notes <- list()


#' Lazy singleton in-memory DuckDB connection
#'
#' First call opens the connection; subsequent calls return the cached one.
#' If the connection has been invalidated (e.g. by a test that closed it),
#' it is re-opened transparently.
#'
#' The database is sandboxed, because `sql_query` runs whatever SQL the LLM
#' writes: no file system or network access (`read_csv()`, `COPY ... TO`,
#' `ATTACH`, extension installs), a memory cap so a runaway query errors out
#' instead of getting the process killed, and a locked configuration so the
#' SQL cannot lift these limits with `SET`.
#'
#' @param memory_limit DuckDB memory cap. Read from `ENTSOEAPI_MCP_DB_MEMORY`,
#'   default `"1GB"`.
#'
#' @return A live `duckdb_connection` valid for the package session.
#'
#' @importFrom DBI dbIsValid dbConnect dbDisconnect dbExecute
#' @importFrom duckdb duckdb
#'
#' @noRd
db_con <- function(
  memory_limit = Sys.getenv(x = "ENTSOEAPI_MCP_DB_MEMORY", unset = "1GB")
) {
  if (is.null(.pkg_env$con) || !dbIsValid(.pkg_env$con)) {  # nolint: object_usage_linter
    con <- dbConnect(drv = duckdb(), dbdir = ":memory:")  # nolint: object_usage_linter
    # Applied with SET after connecting: as startup config,
    # enable_external_access = false stops the R driver from setting its
    # temp_directory. lock_configuration must come last.
    for (stmt in c(
      "SET enable_external_access = false",
      sprintf("SET memory_limit = '%s'", memory_limit),
      "SET lock_configuration = true"
    )) {
      dbExecute(conn = con, statement = stmt)  # nolint: object_usage_linter
    }
    .pkg_env$con <- con
    # Best-effort clean shutdown when the R session exits. `try()` guards
    # against the (rare) case where the connection is already dead.
    reg.finalizer(
      e = .pkg_env,
      f = \(env) {
        try(expr = dbDisconnect(conn = env$con, shutdown = TRUE), silent = TRUE)  # nolint: object_usage_linter
      },
      onexit = TRUE
    )
  }
  .pkg_env$con
}


#' Build a deterministic, content-addressed table name
#'
#' `db_table_name("load_actual", list(eic = "...", ps = ..., pe = ...))`
#' -> `"load_actual_a3f7d2"`. Identical args always hash to the same suffix,
#' which means repeat calls within a session reuse the existing cached
#' table - no second hit to the ENTSO-E API (`safe_to_cache()` checks for
#' the table before the API call is evaluated).
#'
#' The hash is `rlang::hash()` (xxHash128 of the serialised list; rlang is
#' already a dependency of entsoeapi, mcptools and ellmer). Six hex chars
#' give a 16.7M-name space, plenty for a session-scoped cache.
#'
#' @param prefix Short, human-readable label, e.g. `"load_actual"`.
#' @param args_list Named list of arguments that uniquely identify the call.
#'
#' @return A character scalar table name.
#'
#' @importFrom rlang hash
#'
#' @noRd
db_table_name <- function(prefix, args_list) {
  h <- substr(x = hash(x = args_list), start = 1L, stop = 6L)  # nolint: object_usage_linter
  paste0(prefix, "_", h)
}


#' Turn a list or data frame column into text
#'
#' @param col A list, or a data frame with one row per value.
#'
#' @return A character vector; `NA` where the value is `NULL`.
#'
#' @noRd
.nested_text <- function(col) {
  cell <- \(x) {
    if (is.null(x)) return(NA_character_)
    if (is.data.frame(x)) return(paste0("[", toString(.nested_text(x)), "]"))
    if (is.list(x)) x <- vapply(X = x, FUN = cell, FUN.VALUE = character(1L))
    paste0("[", toString(x), "]")
  }
  if (!is.data.frame(col)) {
    return(vapply(X = col, FUN = cell, FUN.VALUE = character(1L)))
  }
  fields <- Map(
    f = \(name, value) {
      if (is.list(value)) value <- .nested_text(value)
      paste0(name, ": ", value)
    },
    names(col), col
  )
  paste0("{", do.call(what = paste, args = c(unname(fields), sep = ", ")), "}")
}


#' Write a data frame as CSV text, with the clock time of midnight kept
#'
#' `write.csv()` drops "00:00:00" from midnight values, so a column of
#' timestamps would mix dates and date-times. Text columns are quoted,
#' timestamps are not. List and struct columns, which `write.csv()` cannot
#' write, are turned into text such as `[1, 2]` and `{a: 1, b: x}`.
#'
#' @param df A data frame.
#'
#' @return A character scalar.
#'
#' @importFrom utils capture.output write.csv
#'
#' @noRd
.csv_text <- function(df) {
  # DuckDB returns a LIST as a list column and a STRUCT as a data frame column
  is_nested <- vapply(X = df, FUN = is.list, FUN.VALUE = logical(1L))
  df[is_nested] <- lapply(X = df[is_nested], FUN = .nested_text)
  is_text <- vapply(
    X = df,
    FUN = \(col) is.character(col) || is.factor(col),
    FUN.VALUE = logical(1L)
  )
  # values with fractions of a second are printed in full by write.csv()
  is_whole_time <- vapply(
    X = df,
    FUN = \(col) {
      inherits(x = col, what = "POSIXct") &&
        all(as.numeric(col) %% 1 == 0, na.rm = TRUE)
    },
    FUN.VALUE = logical(1L)
  )
  df[is_whole_time] <- lapply(
    X = df[is_whole_time], FUN = format, format = "%Y-%m-%d %H:%M:%S"
  )
  write.csv(
    x = df, file = stdout(), row.names = FALSE, quote = which(is_text)
  ) |>
    capture.output() |>
    paste(collapse = "\n")
}


#' Render a data frame to the envelope text returned to the LLM
#'
#' Plain-text format optimised for LLM comprehension. The directive block
#' is placed BEFORE the schema sample so the model reads "do not compute
#' stats from these rows" before it sees rows that look statistic-able:
#'
#' ```
#' # table: <name>
#' # rows: <n>
#' # columns: <col> <TYPE>, ...
#' # ------------------------------------------------------------
#' # IMPORTANT - read before using this result: ...
#' # ------------------------------------------------------------
#' # time: <col> is UTC; <col>_cet is Central European ...   (if present)
#' # WARNING: multiple series present in this table:   (only if detected)
#' #   ts_classification_sequence_position: 1, 2   (filter explicitly; ...)
#' # NOTE: <k> of <n> rows lie outside the requested period ...  (if any)
#' # schema sample (k of n rows; do not use for analysis):
#' <csv header>
#' <csv sample rows>
#' # suggested query: <sql aggregation>
#' ```
#'
#' @param table Character scalar; the DuckDB table name.
#' @param n_rows Integer; total row count of the cached table.
#' @param df_preview Data frame; small sample used for the schema preview.
#' @param columns Named character vector mapping column names to DuckDB type
#'   labels (as produced by `.r_type_label()`).
#' @param hint Character scalar; a suggested SQL aggregation query to display.
#' @param multi_series_lines  Character vector of pre-formatted WARNING body
#'   lines (each already prefixed with `"#   "`). Pass `character(0L)` to
#'   omit the WARNING block entirely.
#' @param note Character scalar; a further remark about the table, already
#'   prefixed with `"# "`. `NULL` for none.
#'
#' @return a data.frame and its related metadata in text format
#'
#' @importFrom utils capture.output write.csv
#'
#' @noRd
.format_envelope <- function(
  table,
  n_rows,
  df_preview,
  columns,
  hint,
  multi_series_lines = character(0L),
  note = NULL
) {
  col_descr <- paste(
    paste(names(columns), columns), collapse = ", "
  )
  preview_csv <- .csv_text(df = df_preview)
  divider <- paste0("# ", strrep(x = "-", times = 60))
  directive <- paste(
    divider,
    "# IMPORTANT - read before using this result:",
    "#   This is a CACHED TABLE, not a result set. The rows below",
    "#   are a SCHEMA SAMPLE only - they are NOT representative of",
    "#   the data, may omit other series, and MUST NOT be used for",
    "#   any analysis. NEVER compute averages, totals, min/max,",
    "#   counts, or any statistic from this sample.",
    "#   ALWAYS call sql_query(...) against the table named above",
    "#   for ANY aggregation, filter, statistic, or join.",
    divider,
    sep = "\n"
  )
  cet_cols <- grep(pattern = "_cet$", x = names(columns), value = TRUE)
  time_note <- if (length(cet_cols) > 0L) {
    paste0(
      "# time: ", sub(pattern = "_cet$", replacement = "", x = cet_cols[1L]),
      " is UTC; ", cet_cols[1L], " is the same\n",
      "#   instant in Central European wall-clock time (CET/CEST, DST\n",
      "#   handled). Group by it for local days and hours; do not shift\n",
      "#   by a fixed INTERVAL.\n"
    )
  } else {
    ""
  }
  warning_block <- if (length(multi_series_lines) > 0L) {
    paste0(
      "# WARNING: multiple series present in this table:\n",
      paste(multi_series_lines, collapse = "\n"),
      "\n"
    )
  } else {
    ""
  }
  paste0(
    "# table: ", table, "\n",
    "# rows: ", n_rows, "\n",
    "# columns: ", col_descr, "\n",
    directive, "\n",
    time_note,
    warning_block,
    if (!is.null(note)) paste0(note, "\n"),
    "# schema sample (", nrow(df_preview), " of ", n_rows,
    " rows; do not use for analysis):\n",
    preview_csv, "\n",
    "# suggested query: ", hint
  )
}


#' Detect ENTSO-E "multiple series" columns in a cached table
#'
#' ENTSO-E auction documents commonly ship more than one `TimeSeries` per
#' response (e.g. day-ahead prices: classification sequence 1 = the SDAC
#' price, sequence 2 = a second price series). The LLM needs to know this so
#' it filters explicitly before aggregating.
#'
#' A candidate column is reported only when it really separates series that
#' run side by side: several of its values occur at the *same* point
#' timestamp, beyond what the columns already reported explain. A column
#' that merely changes over time is not reported. That matters for
#' `ts_mrid`, which ENTSO-E numbers per document: a multi-day price table has
#' new ids every day, and filtering on one of them would silently keep a
#' single day. `ts_mrid` is therefore checked last, given the other reported
#' columns. Tables without a point timestamp fall back to "more than one
#' distinct value".
#'
#' The descriptive columns (production type, direction, contract type) come
#' before it for the same reason: an id says nothing to the reader.
#'
#' Actual generation has a series of its own for the consumption of a unit
#' type, e.g. pumped storage: there the area is in the `ts_out_...` column and
#' the `ts_in_...` one is empty. A table with both kinds gets a line, too.
#'
#' The candidates are a small, hand-picked list (cheap `intersect()` against
#' the actual column names); at most 10 values are listed.
#'
#' @param con A live DuckDB connection, as returned by `db_con()`.
#' @param table Character scalar; the DuckDB table name to inspect.
#'
#' @return A list with `lines`, a character vector of pre-formatted
#'   `"#   col: v1, v2, ..."` lines (`character(0L)` when nothing multi-valued
#'   is found), `cols`, the reported columns, and `where`, an SQL condition
#'   leaving out the consumption series (`NULL` when there are none).
#'
#' @importFrom DBI dbListFields dbQuoteIdentifier dbGetQuery
#'
#' @noRd
.detect_multi_series <- function(con, table) {
  cols <- dbListFields(conn = con, name = table)  # nolint: object_usage_linter
  # entsoeapi's tidy output names them ts_classification_sequence_position
  # and ts_mrid; the short names are kept for other shapes. ts_mrid comes
  # last: it is judged given the columns reported before it.
  candidates <- c(
    "ts_classification_sequence_position", "ts_resolution",
    "sequence", "time_series_mrid", "auction_type",
    "business_type", "process_type", "ts_business_type",
    "ts_curve_type", "constraint_ts_business_type",
    "ts_mkt_psr_type_def", "ts_mkt_psr_type_psr_name",
    "ts_registered_resource_name", "ts_flow_direction_def",
    "imbalance_price_category_def", "financial_price_descriptor_type_def",
    "market_agreement_type_def", "ts_mrid"
  )
  cols_to_check <- intersect(x = candidates, y = cols)

  q <- \(x) dbQuoteIdentifier(conn = con, x = x)  # nolint: object_usage_linter
  qtab <- q(table)
  time_col <- intersect(x = "ts_point_dt_start", y = cols)
  reported <- character(0L)
  out <- character(0L)

  in_col <- "ts_in_bidding_zone_domain_name"
  out_col <- "ts_out_bidding_zone_domain_name"
  where <- NULL
  if (all(c(in_col, out_col, "ts_mkt_psr_type_def") %in% cols)) {
    n <- dbGetQuery(  # nolint: object_usage_linter
      conn = con,
      statement = sprintf(
        fmt = paste(
          "SELECT COUNT(*) FILTER (%1$s IS NULL AND %2$s IS NOT NULL) AS used,",
          "COUNT(%1$s) AS generated FROM %3$s"
        ),
        in_col, out_col, qtab
      )
    )
    if (n$used > 0L && n$generated > 0L) {
      where <- paste(in_col, "IS NOT NULL")
      out <- paste0(
        "#   ", as.integer(n$used), " rows are consumption (e.g. pumped ",
        "storage), not generation:\n#   ", in_col, " is NULL there;\n",
        "#   filter ", where, " for generation"
      )
    }
  }
  # generation and consumption are already told apart
  known <- if (!is.null(where)) paste0("(", in_col, " IS NULL)")

  for (col in cols_to_check) {
    qcol <- q(col)
    vals <- dbGetQuery(  # nolint: object_usage_linter
      conn = con,
      statement = sprintf(
        fmt = paste(
          "SELECT DISTINCT %s AS v FROM %s WHERE %s IS NOT NULL",
          "ORDER BY 1 LIMIT 11"
        ),
        qcol, qtab, qcol
      )
    )$v
    if (length(vals) < 2L) next
    if (length(time_col) == 1L) {
      group_by <- paste(
        c(known, vapply(X = c(time_col, reported), FUN = q, FUN.VALUE = "")),
        collapse = ", "
      )
      side_by_side <- nrow(dbGetQuery(  # nolint: object_usage_linter
        conn = con,
        statement = sprintf(
          fmt = paste(
            "SELECT 1 FROM %s WHERE %s IS NOT NULL GROUP BY %s",
            "HAVING COUNT(DISTINCT %s) > 1 LIMIT 1"
          ),
          qtab, qcol, group_by, qcol
        )
      )) > 0L
      if (!side_by_side) next
    }
    reported <- c(reported, col)
    if (length(vals) > 10L) vals <- c(vals[1:10], "...")
    out <- c(
      out,
      sprintf(
        fmt = "#   %s: %s     (filter explicitly; do not assume one)",
        col, paste(vals, collapse = ", ")
      )
    )
  }
  list(lines = out, cols = reported, where = where)
}


#' Remark on rows outside the requested period
#'
#' ENTSO-E returns every contract or document that touches the period as a
#' whole, e.g. a weekly reserve contract for a request of one day.
#'
#' @param df The data frame to be cached.
#' @param args_list Named list of the tool's arguments.
#'
#' @return Character scalar, prefixed with `"# "`; `NULL` when every row is
#'   inside the period, or when there is no period or no point timestamp.
#'
#' @noRd
.range_note <- function(df, args_list) {
  period <- args_list[c("period_start", "period_end")]
  col <- "ts_point_dt_start"
  if (any(vapply(X = period, FUN = is.null, FUN.VALUE = logical(1L))) ||
        !inherits(x = df[[col]], what = "POSIXct")) {
    return(NULL)
  }
  from <- parse_date(ts = period$period_start)  # nolint: object_usage_linter
  to <- parse_date(ts = period$period_end)  # nolint: object_usage_linter
  n_outside <- sum(df[[col]] < from | df[[col]] >= to, na.rm = TRUE)
  if (n_outside == 0L) return(NULL)
  sprintf(
    fmt = paste0(
      "# NOTE: %d of %d rows lie outside the requested period, because\n",
      "#   ENTSO-E returns whole contracts and documents. For the\n",
      "#   requested period only, filter\n",
      "#   %s_cet >= '%s' AND %s_cet < '%s'"
    ),
    n_outside, nrow(df),
    col, format(from, "%Y-%m-%d"), col, format(to, "%Y-%m-%d")
  )
}


#' Map an R column to a DuckDB type label (best-effort, for the envelope only)
#'
#' DuckDB does the real type inference on INSERT; this is purely a human
#' label for the envelope.
#'
#' @param col the column name to map
#'
#' @return a DuckDB type label (character)
#'
#' @noRd
.r_type_label <- function(col) {
  if (inherits(x = col, what = "POSIXct")) return("TIMESTAMP")
  if (inherits(x = col, what = "Date")) return("DATE")
  if (is.integer(col)) return("INTEGER")
  if (is.numeric(col)) return("DOUBLE")
  if (is.logical(col)) return("BOOLEAN")
  "VARCHAR"
}


#' Build a SQL aggregation hint suitable for the data frame's schema
#'
#' If there's a timestamp column and at least one numeric column, suggest a
#' weekly aggregation. Otherwise fall back to `SELECT *`.
#'
#' entsoeapi's tidy frames carry identifier and period columns ahead of the
#' measured value (`ts_mrid`, `ts_classification_sequence_position`,
#' `ts_time_interval_start`), so the point timestamp and a measurement column
#' (price, quantity, amount, value, rate) are preferred over column order.
#' The Central European `_cet` twin added by `add_cet_time()` is preferred
#' over the UTC column, so weeks are cut at local midnight.
#'
#' When the table holds several series, they are kept apart: an average over
#' all of them would mean nothing.
#'
#' Auction revenue (business type B07) is an amount per point, so it is summed
#' instead of averaged.
#'
#' @param table Character scalar; the DuckDB table name used in the generated
#'   SQL.
#' @param df Data frame; used to detect timestamp and numeric columns.
#' @param series The several series in the table, as returned by
#'   `.detect_multi_series()`.
#'
#' @return a SQL aggregation hint (character)
#'
#' @noRd
.build_hint <- function(table, df, series = list()) {
  ts_col <- names(df)[vapply(
    X = df,
    FUN = \(c) {
      inherits(x = c, what = "POSIXct") || inherits(x = c, what = "Date")
    },
    FUN.VALUE = logical(1L)
  )]
  num_col <- names(df)[vapply(
    X = df,
    FUN = \(c) {
      is.numeric(c) && !inherits(x = c, what = "POSIXct") &&
        !inherits(x = c, what = "Date")
    },
    FUN.VALUE = logical(1L)
  )]
  ts_col <- c(
    grep(pattern = "point_dt_start_cet$", x = ts_col, value = TRUE),
    grep(pattern = "point_dt_start", x = ts_col, value = TRUE),
    ts_col
  )
  num_col <- num_col[!grepl(
    pattern = "mrid|position|sequence", x = num_col, ignore.case = TRUE
  )]
  num_col <- c(
    grep(
      pattern = "price|quantity|amount|value|rate", x = num_col,
      ignore.case = TRUE, value = TRUE
    ),
    num_col
  )
  if (length(ts_col) >= 1L && length(num_col) >= 1L) {
    keys <- paste(seq_len(1L + length(series$cols)), collapse = ", ")
    is_revenue <- "B07" %in% df[["ts_business_type"]]
    return(
      paste0(
        "SELECT date_trunc('week', ", ts_col[1L], ") AS wk, ",
        paste0(series$cols, ", ", recycle0 = TRUE) |> paste(collapse = ""),
        if (is_revenue) "SUM(" else "AVG(", num_col[1L], ") FROM ", table,
        if (!is.null(series$where)) paste(" WHERE", series$where),
        " GROUP BY ", keys, " ORDER BY ", keys
      )
    )
  }
  sprintf(fmt = "SELECT * FROM %s LIMIT 20", table)
}


#' Insert a data frame into the cache; return the envelope
#'
#' If a table with the same content-addressed name already exists, the
#' insert is skipped (cache hit) and the existing row count is reported.
#'
#' @param df A data frame.
#' @param prefix Short, human-readable label for the table name.
#' @param args_list Named list of identifying args (hashed into the suffix).
#' @param preview_rows  How many sample rows to include in the envelope.
#'
#' @return The envelope text described in `.format_envelope()`.
#'
#' @importFrom DBI dbExistsTable dbWriteTable dbGetQuery
#'
#' @noRd
db_store <- function(df, prefix, args_list, preview_rows = 5L) {
  con <- db_con()
  table <- db_table_name(prefix = prefix, args_list = args_list)

  # Cache hit: same args -> same table -> skip the INSERT.
  if (!dbExistsTable(conn = con, name = table)) {  # nolint: object_usage_linter
    dbWriteTable(  # nolint: object_usage_linter
      conn = con,
      name = table,
      value = df,
      overwrite = FALSE,
      append = FALSE
    )
  }

  n_rows <- dbGetQuery(  # nolint: object_usage_linter
    conn = con,
    statement = sprintf(fmt = "SELECT COUNT(*) AS n FROM %s", table)
  )$n
  columns <- vapply(X = df, FUN = .r_type_label, FUN.VALUE = character(1L))
  preview <- df[seq_len(min(preview_rows, nrow(df))), , drop = FALSE]
  ms <- .detect_multi_series(con = con, table = table)
  hint <- .build_hint(table = table, df = df, series = ms)
  # kept for db_describe(), which does not know the arguments of the call
  .pkg_env$notes[[table]] <- .range_note(df = df, args_list = args_list)

  .format_envelope(
    table = table,
    n_rows = n_rows,
    df_preview = preview,
    columns = columns,
    hint = hint,
    multi_series_lines = ms$lines,
    note = .pkg_env$notes[[table]]
  )
}


#' Execute a SQL query against the session DuckDB
#'
#' Returns CSV (consistent with the rest of the package). Caps the row
#' count at `max_rows` and appends a truncation notice so the LLM knows
#' when its result is partial. DuckDB errors are caught and returned as
#' `"# error: <msg>"` text so the LLM can read them and retry without
#' the JSON-RPC layer collapsing.
#'
#' @param sql DuckDB-dialect SQL. Any statement DuckDB accepts is fine.
#' @param max_rows Row cap for the returned CSV (default 100).
#'
#' @return CSV text, possibly with a `# truncated:` footer or `# error:` line.
#'
#' @importFrom DBI dbGetQuery
#' @importFrom utils write.csv capture.output
#'
#' @noRd
db_query <- function(sql, max_rows = 100L) {
  con <- db_con()
  result <- tryCatch(
    expr  = dbGetQuery(conn = con, statement = sql),  # nolint: object_usage_linter
    error = \(e) e
  )
  if (inherits(x = result, what = "error")) {
    return(paste0("# error: ", conditionMessage(c = result)))
  }
  if (!is.data.frame(result) || nrow(result) == 0L) return("(no rows)")
  total_rows <- nrow(result)
  truncated  <- total_rows > max_rows
  if (truncated) result <- result[seq_len(max_rows), , drop = FALSE]
  out <- .csv_text(df = result)
  if (truncated) {
    out <- paste0(
      out,
      "\n# truncated: showing ", max_rows, " of ", total_rows, " rows"
    )
  }
  out
}


#' Enumerate user tables in the session DuckDB
#'
#' Returns one row per cached table with row count and a compact schema
#' string. Internal DuckDB system tables are excluded.
#'
#' @return CSV with columns `table_name`, `rows`, `columns`.
#'
#' @importFrom DBI dbListTables dbGetQuery dbListFields dbQuoteIdentifier
#' @importFrom utils capture.output write.csv
#'
#' @noRd
db_list <- function() {
  con  <- db_con()
  tabs <- dbListTables(conn = con)  # nolint: object_usage_linter
  if (length(tabs) == 0L) return("(no cached tables)")
  rows_per <- vapply(
    X = tabs,
    FUN = \(t) {
      res <- dbGetQuery(  # nolint: object_usage_linter
        conn = con,
        statement = sprintf(
          fmt = "SELECT COUNT(*) AS n FROM %s",
          dbQuoteIdentifier(conn = con, x = t)  # nolint: object_usage_linter
        )
      )
      res$n
    },
    FUN.VALUE = numeric(1L)
  )
  cols_per <- vapply(
    X = tabs,
    FUN = \(t) {
      fields <- dbListFields(conn = con, name = t)  # nolint: object_usage_linter
      paste(fields, collapse = ";")
    },
    FUN.VALUE = character(1L)
  )
  df <- data.frame(
    table_name = tabs,
    rows = as.integer(rows_per),
    columns = cols_per
  )
  write.csv(x = df, file = stdout(), row.names = FALSE) |>
    capture.output() |>
    paste(collapse = "\n")
}


#' Describe one cached table: schema + row count + sample rows
#'
#' @param name Table name (as returned by `db_store()` or `db_list()`).
#' @param n_preview Number of sample rows to include.
#'
#' @return The same envelope text shape as `db_store()`.
#'
#' @importFrom DBI dbExistsTable dbGetQuery dbQuoteIdentifier
#'
#' @noRd
db_describe <- function(name, n_preview = 5L) {
  con <- db_con()
  if (!dbExistsTable(conn = con, name = name)) {  # nolint: object_usage_linter
    return(paste0("# error: table '", name, "' not found"))
  }
  # tables created with sql_query may have a name that needs quotes
  quoted <- dbQuoteIdentifier(conn = con, x = name)  # nolint: object_usage_linter
  preview <- dbGetQuery(  # nolint: object_usage_linter
    conn = con,
    statement = sprintf(fmt = "SELECT * FROM %s LIMIT %d", quoted, n_preview)
  )
  n_rows <- dbGetQuery(  # nolint: object_usage_linter
    conn = con,
    statement = sprintf(fmt = "SELECT COUNT(*) AS n FROM %s", quoted)
  )$n
  columns <- vapply(X = preview, FUN = .r_type_label, FUN.VALUE = character(1L))
  ms <- .detect_multi_series(con = con, table = name)
  hint <- .build_hint(table = quoted, df = preview, series = ms)

  .format_envelope(
    table = name,
    n_rows = n_rows,
    df_preview = preview,
    columns = columns,
    hint = hint,
    multi_series_lines = ms$lines,
    note = .pkg_env$notes[[name]]
  )
}


# ============================================================
# Export to files
# ============================================================
#
# sql_query cannot write files: its connection is sandboxed (see db_con()).
# db_export() copies a cached table, or a query result, into a separate,
# short-lived DuckDB connection that may write to one folder only - the
# export folder - and has its configuration locked like the session one.
# The tool result holds a summary (file name, rows, columns, size), never
# data rows, so large tables reach the user's disk without passing through
# the model's context window.

#' Resolve the export folder
#'
#' @param dir Export folder. Read from `ENTSOEAPI_MCP_EXPORT_DIR`; empty
#'   disables export.
#'
#' @return A list with `dir` (normalised path, or `NULL`) and `problem` (a
#'   sentence for the error message when `dir` is `NULL`).
#'
#' @noRd
db_export_dir <- function(
  dir = Sys.getenv(x = "ENTSOEAPI_MCP_EXPORT_DIR", unset = "")
) {
  setup_hint <- paste(
    "Ask the user to mount a folder of their computer on /home/mcp/export",
    "(e.g. -v ~/entsoe-exports:/home/mcp/export in the docker run command),",
    "or, without a container, to set ENTSOEAPI_MCP_EXPORT_DIR to a folder."
  )
  if (!nzchar(dir)) {
    return(list(dir = NULL, problem = paste(
      "export is not set up (ENTSOEAPI_MCP_EXPORT_DIR is empty).", setup_hint
    )))
  }
  if (!dir.exists(paths = dir)) {
    return(list(dir = NULL, problem = paste0(
      "export is not set up: the export folder ", dir, " does not exist ",
      "(no folder is mounted there). ", setup_hint
    )))
  }
  if (file.access(names = dir, mode = 2L) != 0L) {
    return(list(dir = NULL, problem = paste0(
      "the export folder ", dir, " is not writable by the server's user. ",
      "With Docker on Linux, start the server with ",
      "--user \"$(id -u):$(id -g)\"; with rootless Podman, add ",
      "--userns=keep-id:uid=999,gid=999; on SELinux systems (Fedora, RHEL) ",
      "also end the -v option with :Z."
    )))
  }
  # forward slashes, so a Windows path (native R) is a valid DuckDB string
  list(
    dir = normalizePath(path = dir, winslash = "/", mustWork = TRUE),
    problem = NULL
  )
}


#' Check and complete an export file name
#'
#' Only a plain file name is accepted (letters, digits, `.`, `_`, `-`; no
#' folders, no leading dot), so the file always lands in the export folder.
#' The extension of `format` is added when missing.
#'
#' @param file_name File name requested by the model.
#' @param format `"csv"` or `"parquet"`.
#'
#' @return The file name with extension, or a condition object with the
#'   reason it was refused.
#'
#' @noRd
db_export_file_name <- function(file_name, format) {
  ext <- paste0(".", format)
  if (!is.character(file_name) || length(file_name) != 1L ||
        is.na(file_name) ||
        !grepl(pattern = "^[A-Za-z0-9][A-Za-z0-9._-]{0,99}$", x = file_name)) {
    return(simpleError(message = paste(
      "file_name must be a plain file name of up to 100 characters",
      "(letters, digits, '.', '_', '-'; no folders), e.g.",
      paste0("'de_lu_prices_2025", ext, "'")
    )))
  }
  current <- tolower(x = tools::file_ext(x = file_name))
  if (current %in% c("csv", "parquet") && current != format) {
    return(simpleError(message = paste0(
      "file_name ends in .", current, " but format is '", format, "'"
    )))
  }
  if (current != format) file_name <- paste0(file_name, ext)
  file_name
}


#' Write a cached table or a query result to a CSV or Parquet file
#'
#' @param table Name of a cached table, or `NULL`.
#' @param sql A DuckDB query against the cached tables, or `NULL`. Exactly
#'   one of `table` and `sql` must be given.
#' @param format `"csv"` (with a header row) or `"parquet"`.
#' @param file_name File name inside the export folder; see
#'   `db_export_file_name()`.
#' @param overwrite Replace an existing file of that name.
#' @param export_dir Export folder; see `db_export_dir()`.
#'
#' @return A short text summary (no data rows), or `"# error: <msg>"`.
#'
#' @importFrom DBI dbConnect dbDisconnect dbExecute dbExistsTable dbGetQuery
#'   dbQuoteIdentifier
#' @importFrom duckdb duckdb duckdb_register
#'
#' @noRd
db_export <- function(
  table = NULL,
  sql = NULL,
  format = "csv",
  file_name,
  overwrite = FALSE,
  export_dir = Sys.getenv(x = "ENTSOEAPI_MCP_EXPORT_DIR", unset = "")
) {
  err <- \(msg) paste0("# error: ", msg)
  has_table <- !is.null(table) && !is.na(table) && nzchar(table)
  has_sql <- !is.null(sql) && !is.na(sql) && nzchar(sql)
  if (has_table == has_sql) {
    return(err("give either table or sql, not both and not neither"))
  }
  if (!format %in% c("csv", "parquet")) {
    return(err("format must be 'csv' or 'parquet'"))
  }
  file_name <- db_export_file_name(file_name = file_name, format = format)
  if (inherits(x = file_name, what = "error")) {
    return(err(conditionMessage(c = file_name)))
  }
  folder <- db_export_dir(dir = export_dir)
  if (is.null(folder$dir)) return(err(folder$problem))
  path <- file.path(folder$dir, file_name)
  if (file.exists(path) && !isTRUE(overwrite)) {
    return(err(paste0(
      file_name, " already exists in the export folder; choose another ",
      "file_name or pass overwrite = true"
    )))
  }

  # Read the rows from the sandboxed session database ...
  con <- db_con()
  if (has_table) {
    if (!dbExistsTable(conn = con, name = table)) {  # nolint: object_usage_linter
      return(err(paste0("table '", table, "' not found; see list_tables()")))
    }
    sql <- paste(
      "SELECT * FROM",
      dbQuoteIdentifier(conn = con, x = table)  # nolint: object_usage_linter
    )
  }
  df <- tryCatch(
    expr = dbGetQuery(conn = con, statement = sql),  # nolint: object_usage_linter
    error = \(e) e
  )
  if (inherits(x = df, what = "error")) return(err(conditionMessage(c = df)))
  if (!is.data.frame(df)) return(err("the query returned no table"))

  # ... and write them from a connection that may write the export folder
  # only. allowed_directories has to be set before external access is
  # switched off, and lock_configuration comes last, as in db_con().
  out <- dbConnect(drv = duckdb(), dbdir = ":memory:")  # nolint: object_usage_linter
  on.exit(
    expr = dbDisconnect(conn = out, shutdown = TRUE),  # nolint: object_usage_linter
    add = TRUE
  )
  quote_sql <- \(x) {
    paste0("'", gsub(pattern = "'", replacement = "''", x = x), "'")
  }
  written <- tryCatch(
    expr = {
      for (stmt in c(
        sprintf("SET allowed_directories = [%s]", quote_sql(folder$dir)),
        "SET enable_external_access = false",
        "SET lock_configuration = true"
      )) {
        dbExecute(conn = out, statement = stmt)  # nolint: object_usage_linter
      }
      duckdb_register(conn = out, name = "export_data", df = df)  # nolint: object_usage_linter
      options_sql <- switch(
        EXPR = format,
        csv = "FORMAT csv, HEADER",
        parquet = "FORMAT parquet"
      )
      dbExecute(  # nolint: object_usage_linter
        conn = out,
        statement = sprintf(
          "COPY export_data TO %s (%s)", quote_sql(path), options_sql
        )
      )
      TRUE
    },
    error = \(e) e
  )
  if (inherits(x = written, what = "error")) {
    return(err(conditionMessage(c = written)))
  }

  size <- file.size(path)
  # a few KB would show as "0.00 MB"
  size_text <- if (size < 1024) {
    sprintf("%d bytes", as.integer(size))
  } else if (size < 1024^2) {
    sprintf("%.1f KB", size / 1024)
  } else {
    sprintf("%.2f MB", size / 1024^2)
  }
  paste(
    paste0("# exported: ", file_name),
    paste0("# folder: ", folder$dir),
    paste0("# format: ", format),
    paste0("# rows: ", nrow(df)),
    paste0(
      "# columns: ", ncol(df), " (", paste(names(df), collapse = ", "), ")"
    ),
    paste0("# size: ", size_text),
    paste(
      "# The rows are in the file, not in this result. Tell the user the",
      "file name; it is in the folder they mounted for exports."
    ),
    sep = "\n"
  )
}
