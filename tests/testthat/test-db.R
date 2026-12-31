# Tests for R/db.R — the in-memory DuckDB session cache.
#
# All tests share the package-level singleton connection. To keep them
# isolated, each test that touches table state clears the DB on entry via
# .clear_db() (defined below). The connection itself is reused — tearing it
# down per test would be slow and would not match how the MCP server uses it
# in production (one connection, lifetime of the R session).

# Helper: drop every user table in the singleton DuckDB
.clear_db <- function() {
  con  <- entsoeapi.mcp:::db_con()
  tabs <- DBI::dbListTables(conn = con)
  for (t in tabs) {
    DBI::dbExecute(conn = con, statement = sprintf("DROP TABLE %s", t))
  }
}


# ── db_con() ──────────────────────────────────────────────────────────────────

testthat::test_that(
  desc = "db_con() returns a valid DuckDB connection",
  code = {
    con <- entsoeapi.mcp:::db_con()
    testthat::expect_true(object = DBI::dbIsValid(con))
    testthat::expect_s4_class(object = con, class = "duckdb_connection")
  }
)

testthat::test_that(
  desc = "db_con() is a singleton — two calls return the same connection",
  code = {
    con1 <- entsoeapi.mcp:::db_con()
    con2 <- entsoeapi.mcp:::db_con()
    testthat::expect_identical(object = con1, expected = con2)
  }
)


# ── db_table_name() ──────────────────────────────────────────────────────────

testthat::test_that(
  desc = "db_table_name() is deterministic for identical args",
  code = {
    a <- entsoeapi.mcp:::db_table_name(
      prefix    = "load_actual",
      args_list = list(eic = "10Y1001A1001A83F", ps = "2024-01-01")
    )
    b <- entsoeapi.mcp:::db_table_name(
      prefix    = "load_actual",
      args_list = list(eic = "10Y1001A1001A83F", ps = "2024-01-01")
    )
    testthat::expect_identical(object = a, expected = b)
  }
)

testthat::test_that(
  desc = "db_table_name() differs when any arg differs",
  code = {
    a <- entsoeapi.mcp:::db_table_name(
      prefix    = "load",
      args_list = list(eic = "DE", ps = "2024-01-01")
    )
    b <- entsoeapi.mcp:::db_table_name(
      prefix    = "load",
      args_list = list(eic = "FR", ps = "2024-01-01")
    )
    testthat::expect_false(object = identical(x = a, y = b))
  }
)

testthat::test_that(
  desc = "db_table_name() uses the human-readable prefix",
  code = {
    n <- entsoeapi.mcp:::db_table_name(
      prefix    = "my_prefix",
      args_list = list(x = 1)
    )
    testthat::expect_true(object = startsWith(x = n, prefix = "my_prefix_"))
  }
)


# ── db_store() ──────────────────────────────────────────────────────────────

testthat::test_that(
  desc = "db_store() inserts every row and reports the correct row count",
  code = {
    .clear_db()
    df <- data.frame(
      ts    = as.POSIXct(c("2024-01-01", "2024-01-02"), tz = "Europe/Brussels"),
      value = c(10.0, 20.0)
    )
    env <- entsoeapi.mcp:::db_store(
      df        = df,
      prefix    = "stored_test",
      args_list = list(seed = "1")
    )
    testthat::expect_true(object = grepl(pattern = "rows: 2", x = env))
    testthat::expect_true(object = grepl(pattern = "stored_test_", x = env))
  }
)

testthat::test_that(
  desc = "db_store() envelope contains preview rows from the data",
  code = {
    .clear_db()
    df <- data.frame(
      ts    = as.POSIXct(c("2024-01-01", "2024-01-02"), tz = "Europe/Brussels"),
      value = c(42L, 84L)
    )
    env <- entsoeapi.mcp:::db_store(
      df        = df,
      prefix    = "preview_test",
      args_list = list(seed = "2")
    )
    testthat::expect_true(object = grepl(pattern = "42", x = env))
    testthat::expect_true(object = grepl(pattern = "84", x = env))
    testthat::expect_true(object = grepl(
      pattern = "schema sample \\(",
      x       = env
    ))
  }
)

testthat::test_that(
  desc = "db_store() round-trips POSIXct as TIMESTAMP in the envelope label",
  code = {
    .clear_db()
    df <- data.frame(
      ts    = as.POSIXct(c("2024-01-01 00:00:00"), tz = "Europe/Brussels"),
      value = 1.0
    )
    env <- entsoeapi.mcp:::db_store(
      df        = df,
      prefix    = "ts_test",
      args_list = list(seed = "3")
    )
    testthat::expect_true(
      object = grepl(pattern = "ts TIMESTAMP", x = env)
    )
  }
)

testthat::test_that(
  desc = paste(
    "db_store() suggests a date_trunc SQL hint when a timestamp column exists"
  ),
  code = {
    .clear_db()
    df <- data.frame(
      dt_start = as.POSIXct(c("2024-01-01"), tz = "Europe/Brussels"),
      value    = 1.0
    )
    env <- entsoeapi.mcp:::db_store(
      df        = df,
      prefix    = "hint_test",
      args_list = list(seed = "4")
    )
    testthat::expect_true(object = grepl(pattern = "date_trunc", x = env))
    testthat::expect_true(object = grepl(pattern = "GROUP BY", x = env))
  }
)

testthat::test_that(
  desc = "db_store() with identical args reuses the existing table (cache hit)",
  code = {
    .clear_db()
    df <- data.frame(value = 1:5)
    args <- list(seed = "cache-hit")

    env1 <- entsoeapi.mcp:::db_store(
      df = df, prefix = "cache_test", args_list = args
    )
    env2 <- entsoeapi.mcp:::db_store(
      df = df, prefix = "cache_test", args_list = args
    )

    # Same args → same hash → same table name embedded in both envelopes
    name1 <- regmatches(
      x = env1,
      m = regexpr(pattern = "cache_test_[0-9a-f]+", text = env1)
    )
    name2 <- regmatches(
      x = env2,
      m = regexpr(pattern = "cache_test_[0-9a-f]+", text = env2)
    )
    testthat::expect_identical(object = name1, expected = name2)

    # And we only ever created one table
    con  <- entsoeapi.mcp:::db_con()
    tabs <- DBI::dbListTables(conn = con)
    testthat::expect_length(
      object = grep(pattern = "cache_test_", x = tabs), n = 1L
    )
  }
)


# ── db_query() ──────────────────────────────────────────────────────────────

testthat::test_that(
  desc = "db_query() returns CSV rows for a valid SELECT",
  code = {
    .clear_db()
    entsoeapi.mcp:::db_store(
      df        = data.frame(x = 1:3),
      prefix    = "q",
      args_list = list(seed = "select")
    )
    con <- entsoeapi.mcp:::db_con()
    tab <- grep(
      pattern = "^q_",
      x       = DBI::dbListTables(conn = con),
      value   = TRUE
    )[1L]
    out <- entsoeapi.mcp:::db_query(
      sql = sprintf("SELECT x FROM %s ORDER BY x", tab)
    )
    # write.csv quotes the header, so the row layout is:
    #   "x"\n1\n2\n3
    testthat::expect_true(object = grepl(pattern = "1\n2\n3", x = out))
    testthat::expect_true(object = grepl(pattern = "x",       x = out))
  }
)

testthat::test_that(
  desc = "db_query() caps rows at max_rows and appends a truncation notice",
  code = {
    .clear_db()
    entsoeapi.mcp:::db_store(
      df        = data.frame(x = 1:150),
      prefix    = "qt",
      args_list = list(seed = "trunc")
    )
    con <- entsoeapi.mcp:::db_con()
    tab <- grep(
      pattern = "^qt_",
      x       = DBI::dbListTables(conn = con),
      value   = TRUE
    )[1L]
    out <- entsoeapi.mcp:::db_query(
      sql      = sprintf("SELECT x FROM %s ORDER BY x", tab),
      max_rows = 100L
    )
    testthat::expect_true(object = grepl(pattern = "truncated", x = out))
    testthat::expect_true(object = grepl(pattern = "100 of 150", x = out))
  }
)

testthat::test_that(
  desc = "db_query() returns '# error:' string on invalid SQL (no exception)",
  code = {
    out <- entsoeapi.mcp:::db_query(sql = "SELECT * FROM no_such_table_xyz")
    testthat::expect_true(object = grepl(pattern = "^# error:", x = out))
  }
)

testthat::test_that(
  desc = "db_query() returns '(no rows)' for a SELECT with no results",
  code = {
    .clear_db()
    entsoeapi.mcp:::db_store(
      df        = data.frame(x = 1:3),
      prefix    = "qe",
      args_list = list(seed = "empty")
    )
    con <- entsoeapi.mcp:::db_con()
    tab <- grep(
      pattern = "^qe_",
      x       = DBI::dbListTables(conn = con),
      value   = TRUE
    )[1L]
    out <- entsoeapi.mcp:::db_query(
      sql = sprintf("SELECT x FROM %s WHERE x > 999", tab)
    )
    testthat::expect_identical(object = out, expected = "(no rows)")
  }
)


# ── db_list() ──────────────────────────────────────────────────────────────

testthat::test_that(
  desc = "db_list() returns '(no cached tables)' on an empty DB",
  code = {
    .clear_db()
    testthat::expect_identical(
      object   = entsoeapi.mcp:::db_list(),
      expected = "(no cached tables)"
    )
  }
)

testthat::test_that(
  desc = "db_list() enumerates user tables with row counts and schemas",
  code = {
    .clear_db()
    entsoeapi.mcp:::db_store(
      df        = data.frame(a = 1:3, b = 4:6),
      prefix    = "listed",
      args_list = list(seed = "list-1")
    )
    out <- entsoeapi.mcp:::db_list()
    testthat::expect_true(object = grepl(pattern = "listed_", x = out))
    testthat::expect_true(object = grepl(pattern = "a;b",     x = out))
    testthat::expect_true(object = grepl(pattern = "3",       x = out))
  }
)


# ── db_describe() ──────────────────────────────────────────────────────────

testthat::test_that(
  desc = "db_describe() returns an envelope for an existing table",
  code = {
    .clear_db()
    entsoeapi.mcp:::db_store(
      df        = data.frame(x = 1:4, y = letters[1:4]),
      prefix    = "desc",
      args_list = list(seed = "describe")
    )
    con <- entsoeapi.mcp:::db_con()
    tab <- grep(
      pattern = "^desc_",
      x       = DBI::dbListTables(conn = con),
      value   = TRUE
    )[1L]
    out <- entsoeapi.mcp:::db_describe(name = tab, n_preview = 2L)
    testthat::expect_true(object = grepl(pattern = "rows: 4",    x = out))
    testthat::expect_true(
      object = grepl(pattern = "schema sample \\(2 of 4", x = out)
    )
  }
)

testthat::test_that(
  desc = "db_describe() returns '# error:' for an unknown table",
  code = {
    out <- entsoeapi.mcp:::db_describe(name = "nope_xyz_123")
    testthat::expect_true(object = grepl(pattern = "^# error:", x = out))
  }
)


# ── safe_to_cache() end-to-end ─────────────────────────────────────────────

testthat::test_that(
  desc = "safe_to_cache() returns '(no data)' for NULL and empty data frames",
  code = {
    testthat::expect_identical(
      object   = entsoeapi.mcp:::safe_to_cache(
        df = NULL, prefix = "x", args_list = list()
      ),
      expected = "(no data)"
    )
    testthat::expect_identical(
      object   = entsoeapi.mcp:::safe_to_cache(
        df = data.frame(a = integer(0)), prefix = "x", args_list = list()
      ),
      expected = "(no data)"
    )
  }
)

testthat::test_that(
  desc = paste(
    "safe_to_cache() reports the API's no-data acknowledgement instead of",
    "caching a frame slim_ts() would empty"
  ),
  code = {
    # shape of a real entsoeapi 1.3.0 acknowledgement (countertrading NL->DE)
    ack <- data.frame(
      created_date_time = as.POSIXct(x = "2026-10-20 06:47:24", tz = "UTC"),
      reason_code = "999",
      reason_text = paste(
        "No matching data found for Data item COUNTERTRADING_R3 [13.1.B]"
      )
    )
    out <- entsoeapi.mcp:::safe_to_cache(
      df = ack, prefix = "ack_test", args_list = list(a = 1)
    )
    testthat::expect_identical(
      object = out,
      expected = paste(
        "(no data) No matching data found for Data item COUNTERTRADING_R3",
        "[13.1.B]"
      )
    )
    testthat::expect_false(
      object = any(
        startsWith(
          x = DBI::dbListTables(conn = entsoeapi.mcp:::db_con()),
          prefix = "ack_test"
        )
      )
    )
  }
)

testthat::test_that(
  desc = paste(
    "safe_to_cache() falls back to safe_to_csv() (JSON) for non-data-frame",
    "input"
  ),
  code = {
    out <- entsoeapi.mcp:::safe_to_cache(
      df        = list(a = 1, b = "two"),
      prefix    = "ignored",
      args_list = list()
    )
    parsed <- jsonlite::fromJSON(txt = out)
    testthat::expect_equal(object = parsed$a, expected = 1)
    testthat::expect_equal(object = parsed$b, expected = "two")
  }
)

# ── envelope v0.3.0: directive + WARNING block ─────────────────────────────

testthat::test_that(
  desc = "db_store() envelope leads with the 'NEVER compute' directive",
  code = {
    .clear_db()
    env <- entsoeapi.mcp:::db_store(
      df        = data.frame(value = 1:3),
      prefix    = "directive_test",
      args_list = list(seed = "directive")
    )
    testthat::expect_true(object = grepl(pattern = "NEVER compute", x = env))
    testthat::expect_true(object = grepl(
      pattern = "ALWAYS call sql_query",
      x       = env
    ))
  }
)

testthat::test_that(
  desc = "db_store() envelope uses 'schema sample' wording (not 'preview')",
  code = {
    .clear_db()
    env <- entsoeapi.mcp:::db_store(
      df        = data.frame(value = 1:3),
      prefix    = "rename_test",
      args_list = list(seed = "rename")
    )
    testthat::expect_true(object = grepl(pattern = "schema sample", x = env))
    # The literal old wording must not appear anywhere in the envelope.
    testthat::expect_false(object = grepl(
      pattern = "# preview \\(first",
      x       = env
    ))
  }
)

testthat::test_that(
  desc = paste(
    "db_store() emits multi-series WARNING when a 'sequence' column has > 1",
    "distinct value"
  ),
  code = {
    .clear_db()
    df <- data.frame(
      ts = as.POSIXct(
        c("2024-01-01", "2024-01-02", "2024-01-03"),
        tz = "Europe/Brussels"
      ),
      value = c(10.0, 20.0, 30.0),
      sequence = c(1L, 2L, 1L)
    )
    env <- entsoeapi.mcp:::db_store(
      df        = df,
      prefix    = "ms_test",
      args_list = list(seed = "multi-series")
    )
    testthat::expect_true(object = grepl(
      pattern = "WARNING: multiple series present",
      x       = env
    ))
    # Both distinct sequence values should be listed.
    testthat::expect_true(object = grepl(pattern = "sequence:", x = env))
  }
)

testthat::test_that(
  desc = paste(
    "db_store() warns about multiple series in entsoeapi's tidy column names",
    "and suggests a query on the price, not on an id column"
  ),
  code = {
    .clear_db()
    # shape of a real energy_prices table (AT, 2026-10-12): the identifier
    # and period columns come before the point timestamp and the price
    df <- data.frame(
      ts_time_interval_start = as.POSIXct(
        rep("2026-10-11 22:00", 4L), tz = "UTC"
      ),
      ts_mrid = c(1, 1, 2, 2),
      ts_point_dt_start = as.POSIXct(
        rep(c("2026-10-11 22:00", "2026-10-11 22:15"), 2L), tz = "UTC"
      ),
      ts_point_price_amount = c(195.36, 190.12, 190.0, 186.5),
      ts_classification_sequence_position = c(2, 2, 1, 1)
    )
    env <- entsoeapi.mcp:::db_store(
      df        = df,
      prefix    = "ms_tidy_test",
      args_list = list(seed = "multi-series-tidy")
    )
    testthat::expect_match(object = env, regexp = "WARNING: multiple series")
    testthat::expect_match(
      object = env,
      regexp = "ts_classification_sequence_position: ",
      fixed = TRUE
    )
    # ts_mrid only mirrors the sequence position here, so filtering on the
    # position is enough and ts_mrid is not listed
    testthat::expect_no_match(object = env, regexp = "ts_mrid: ", fixed = TRUE)
    testthat::expect_match(
      object = env,
      regexp = paste0(
        "date_trunc('week', ts_point_dt_start) AS wk, ",
        "ts_classification_sequence_position, AVG(ts_point_price_amount)"
      ),
      fixed = TRUE
    )
  }
)

testthat::test_that(
  desc = paste(
    "db_store() does not list a ts_mrid that only changes from day to day",
    "(filtering on one id would keep a single day)"
  ),
  code = {
    .clear_db()
    # shape of a real two-day DE-LU price table (2026-10-24/25): positions
    # 1 and 2 run side by side, ts_mrid is 1-2 on day one and 3-4 on day two
    t <- as.POSIXct(
      c("2026-10-23 22:00", "2026-10-23 22:15",
        "2026-10-24 22:00", "2026-10-24 22:15"),
      tz = "UTC"
    )
    df <- data.frame(
      ts_mrid = c(1, 1, 3, 3, 2, 2, 4, 4),
      ts_point_dt_start = rep(t, 2L),
      ts_point_price_amount = c(34.2, 25.5, 30.1, 28.0, 40.0, 38.0, 35.5, 33.0),
      ts_classification_sequence_position = rep(c(2, 1), each = 4L)
    )
    env <- entsoeapi.mcp:::db_store(
      df        = df,
      prefix    = "ms_days_test",
      args_list = list(seed = "multi-series-days")
    )
    testthat::expect_match(
      object = env,
      regexp = "ts_classification_sequence_position: 1, 2",
      fixed = TRUE
    )
    testthat::expect_no_match(object = env, regexp = "ts_mrid: ", fixed = TRUE)
  }
)

testthat::test_that(
  desc = paste(
    "db_store() lists ts_mrid when the same series repeats under two ids",
    "at the same timestamps"
  ),
  code = {
    .clear_db()
    t <- as.POSIXct(c("2026-10-23 22:00", "2026-10-23 22:15"), tz = "UTC")
    df <- data.frame(
      ts_mrid = c(1, 1, 2, 2),
      ts_point_dt_start = rep(t, 2L),
      ts_point_price_amount = c(34.2, 25.5, 34.2, 25.5),
      ts_classification_sequence_position = 1
    )
    env <- entsoeapi.mcp:::db_store(
      df        = df,
      prefix    = "ms_dup_test",
      args_list = list(seed = "multi-series-dup")
    )
    testthat::expect_match(object = env, regexp = "ts_mrid: 1, 2", fixed = TRUE)
    testthat::expect_no_match(
      object = env,
      regexp = "ts_classification_sequence_position:",
      fixed = TRUE
    )
  }
)

testthat::test_that(
  desc = "the suggested query sums auction revenue and averages the rest",
  code = {
    .clear_db()
    # shape of a real auction_revenue() table (BA <- HR, 2026-11-10)
    df <- data.frame(
      ts_business_type = "B07",
      ts_point_dt_start = as.POSIXct(
        c("2026-11-09 23:00", "2026-11-10 00:00"), tz = "UTC"
      ),
      ts_point_price_amount = c(13.26, 6.63)
    )
    env <- entsoeapi.mcp:::db_store(
      df = df, prefix = "hint_test", args_list = list(seed = "revenue")
    )
    sums <- "SUM(ts_point_price_amount) FROM hint_test"
    testthat::expect_match(object = env, regexp = sums, fixed = TRUE)
    # describe_table knows only the table
    table <- sub(
      pattern = "^# table: (\\S+).*", replacement = "\\1", x = env
    )
    testthat::expect_match(
      object = entsoeapi.mcp:::db_describe(name = table),
      regexp = "SUM(ts_point_price_amount) FROM", fixed = TRUE
    )
    df$ts_business_type <- "A62"
    env <- entsoeapi.mcp:::db_store(
      df = df, prefix = "hint_test", args_list = list(seed = "price")
    )
    testthat::expect_match(
      object = env, regexp = "AVG(ts_point_price_amount)", fixed = TRUE
    )
  }
)

testthat::test_that(
  desc = "db_store() names the contract types of overlapping series, not ids",
  code = {
    .clear_db()
    # shape of a real total_nominated_capacity() table (BA <- HR, 2026-12-09)
    t <- as.POSIXct(c("2026-12-09 00:00", "2026-12-09 01:00"), tz = "UTC")
    agreements <- c("Daily contract", "Long term contract", "Intraday contract")
    df <- data.frame(
      market_agreement_type_def = rep(agreements, each = 2L),
      ts_mrid = rep(1:3, each = 2L),
      ts_point_dt_start = rep(t, 3L),
      ts_point_quantity = c(346, 346, 1, 1, 352, 354)
    )
    env <- entsoeapi.mcp:::db_store(
      df = df, prefix = "ms_contract_test",
      args_list = list(seed = "multi-series-contract")
    )
    testthat::expect_match(
      object = env,
      regexp = paste(
        "market_agreement_type_def: Daily contract, Intraday contract,",
        "Long term contract"
      ),
      fixed = TRUE
    )
    testthat::expect_no_match(object = env, regexp = "ts_mrid: ", fixed = TRUE)
    # one contract after the other is not an overlap
    env <- entsoeapi.mcp:::db_store(
      df = df[c(1L, 4L), ], prefix = "ms_contract_test",
      args_list = list(seed = "multi-series-contract-in-turn")
    )
    testthat::expect_no_match(object = env, regexp = "WARNING: multiple series")
  }
)

testthat::test_that(
  desc = paste(
    "db_store() does not warn about a column that only changes over time"
  ),
  code = {
    .clear_db()
    df <- data.frame(
      ts_point_dt_start = as.POSIXct(
        c("2026-10-23 22:00", "2026-10-24 22:00"), tz = "UTC"
      ),
      ts_point_quantity = c(1, 2),
      ts_business_type = c("A96", "A97")
    )
    env <- entsoeapi.mcp:::db_store(
      df        = df,
      prefix    = "ms_time_test",
      args_list = list(seed = "multi-series-time")
    )
    testthat::expect_no_match(object = env, regexp = "WARNING: multiple series")
  }
)

testthat::test_that(
  desc = paste(
    "db_store() omits the WARNING block when no series-discriminator",
    "column exists"
  ),
  code = {
    .clear_db()
    env <- entsoeapi.mcp:::db_store(
      df        = data.frame(x = 1:3),
      prefix    = "no_ms_test",
      args_list = list(seed = "no-multi-series")
    )
    testthat::expect_false(object = grepl(pattern = "WARNING:", x = env))
  }
)


testthat::test_that(
  desc = "safe_to_cache() drops constant columns via slim_ts() before caching",
  code = {
    .clear_db()
    df <- data.frame(
      ts       = as.POSIXct(
        c("2024-01-01", "2024-01-02"),
        tz = "Europe/Brussels"
      ),
      value    = c(1.0, 2.0),
      junk_col = c("X", "X") # constant; not in keep_pattern → dropped
    )
    env <- entsoeapi.mcp:::safe_to_cache(
      df        = df,
      prefix    = "slim_test",
      args_list = list(seed = "slim")
    )
    testthat::expect_false(object = grepl(pattern = "junk_col", x = env))
    testthat::expect_true(object  = grepl(pattern = "value",    x = env))
  }
)


testthat::test_that(
  desc = paste(
    "safe_to_cache() stores a DST-safe _cet column and points the envelope",
    "at it"
  ),
  code = {
    .clear_db()
    # 2026-10-25 in Vienna: clocks go back, the delivery day has 25 hours
    utc <- seq(
      from = as.POSIXct("2026-10-24 22:00", tz = "UTC"),
      to = as.POSIXct("2026-10-25 22:45", tz = "UTC"),
      by = "15 min"
    )
    env <- entsoeapi.mcp:::safe_to_cache(
      df = data.frame(
        ts_point_dt_start = utc,
        ts_point_price_amount = as.numeric(seq_along(utc))
      ),
      prefix = "dst_test",
      args_list = list(seed = "dst")
    )
    testthat::expect_match(
      object = env, regexp = "ts_point_dt_start_cet TIMESTAMP", fixed = TRUE
    )
    testthat::expect_match(
      object = env,
      regexp = "# time: ts_point_dt_start is UTC; ts_point_dt_start_cet",
      fixed = TRUE
    )
    testthat::expect_match(
      object = env,
      regexp = "date_trunc('week', ts_point_dt_start_cet)",
      fixed = TRUE
    )
    # local midnight keeps its clock in the sample (as.character drops it)
    testthat::expect_match(
      object = env,
      regexp = "2026-10-24 22:00:00,2026-10-25 00:00:00,",
      fixed = TRUE
    )
    tbl <- regmatches(x = env, m = regexpr("dst_test_[0-9a-f]+", env))
    by_day <- DBI::dbGetQuery(
      conn = entsoeapi.mcp:::db_con(),
      statement = sprintf(
        fmt = paste(
          "SELECT CAST(ts_point_dt_start_cet AS DATE) AS d, COUNT(*) AS n",
          "FROM %s GROUP BY 1"
        ),
        tbl
      )
    )
    testthat::expect_identical(object = nrow(by_day), expected = 1L)
    testthat::expect_identical(object = as.integer(by_day$n), expected = 100L)
  }
)

testthat::test_that(
  desc = "db_store() lists multi-series values in sorted order",
  code = {
    .clear_db()
    env <- entsoeapi.mcp:::db_store(
      df = data.frame(ts_mrid = c(3, 1, 2, 3), x = 1:4),
      prefix = "sorted_ms_test",
      args_list = list(seed = "sorted")
    )
    testthat::expect_match(
      object = env, regexp = "ts_mrid: 1, 2, 3", fixed = TRUE
    )
  }
)

testthat::test_that(
  desc = "db_store() omits the time note when there is no _cet column",
  code = {
    .clear_db()
    env <- entsoeapi.mcp:::db_store(
      df = data.frame(x = 1:3),
      prefix = "no_time_test",
      args_list = list(seed = "no-time")
    )
    testthat::expect_false(object = grepl(pattern = "# time:", x = env))
  }
)

testthat::test_that(
  desc = "safe_to_cache() does not evaluate the fetch when the table exists",
  code = {
    .clear_db()
    calls <- 0L
    fetch <- \() {
      calls <<- calls + 1L
      data.frame(value = c(1.0, 2.0))
    }
    args <- list(seed = "lazy-fetch")
    env1 <- fetch() |>
      entsoeapi.mcp:::safe_to_cache(prefix = "lazy_test", args_list = args)
    env2 <- fetch() |>
      entsoeapi.mcp:::safe_to_cache(prefix = "lazy_test", args_list = args)
    testthat::expect_identical(object = calls, expected = 1L)
    testthat::expect_true(object = grepl(pattern = "# rows: 2", x = env2))
    testthat::expect_true(
      object = grepl(pattern = "# table: lazy_test_", x = env2)
    )
  }
)


testthat::test_that(
  desc = "safe_to_cache() fetches again when the args differ",
  code = {
    .clear_db()
    calls <- 0L
    fetch <- \() {
      calls <<- calls + 1L
      data.frame(value = 1.0)
    }
    fetch() |>
      entsoeapi.mcp:::safe_to_cache(prefix = "lazy2", args_list = list(a = 1))
    fetch() |>
      entsoeapi.mcp:::safe_to_cache(prefix = "lazy2", args_list = list(a = 2))
    testthat::expect_identical(object = calls, expected = 2L)
  }
)


# ── sandbox ──────────────────────────────────────────────────────────────────

testthat::test_that(
  desc = "sql_query cannot read or write files",
  code = {
    out_file <- tempfile(fileext = ".csv")
    read_res <- entsoeapi.mcp:::db_query(
      sql = sprintf("SELECT * FROM read_csv('%s')", tempfile())
    )
    write_res <- entsoeapi.mcp:::db_query(
      sql = sprintf("COPY (SELECT 1) TO '%s'", out_file)
    )
    testthat::expect_match(object = read_res, regexp = "^# error: Permission")
    testthat::expect_match(object = write_res, regexp = "^# error: Permission")
    testthat::expect_false(object = file.exists(out_file))
  }
)


testthat::test_that(
  desc = "sql_query cannot lift the sandbox settings",
  code = {
    for (stmt in c(
      "SET enable_external_access = true",
      "SET memory_limit = '100GB'",
      "SET lock_configuration = false"
    )) {
      testthat::expect_match(
        object = entsoeapi.mcp:::db_query(sql = stmt),
        regexp = "^# error:"
      )
    }
  }
)


testthat::test_that(
  desc = "the sandboxed connection still supports temp tables and queries",
  code = {
    .clear_db()
    con <- entsoeapi.mcp:::db_con()
    DBI::dbExecute(
      conn = con,
      statement = "CREATE TEMP TABLE tmp_t AS SELECT 7 AS v"
    )
    testthat::expect_match(
      object = entsoeapi.mcp:::db_query(sql = "SELECT v FROM tmp_t"),
      regexp = "7"
    )
    DBI::dbExecute(conn = con, statement = "DROP TABLE tmp_t")
  }
)


# ── db_export() ──────────────────────────────────────────────────────────────

# Helper: one small cached table and an empty export folder per test (under
# tempdir(), which R removes at the end of the session)
.export_fixture <- function() {
  .clear_db()
  DBI::dbWriteTable(
    conn = entsoeapi.mcp:::db_con(),
    name = "prices_abc123",
    value = data.frame(
      ts_point_dt_start_cet = as.POSIXct(
        x = "2025-01-01 00:00",
        tz = "Europe/Brussels"
      ) + 0:3 * 3600,
      ts_point_price_amount = c(80.5, NA, 75, 90.25),
      zone = c("DE-LU", "DE-LU", "it's", "FR")
    )
  )
  dir <- tempfile(pattern = "export-")
  dir.create(path = dir)
  dir
}

testthat::test_that(
  desc = "db_export() writes a cached table as CSV and returns no rows",
  code = {
    dir <- .export_fixture()
    out <- entsoeapi.mcp:::db_export(
      table = "prices_abc123", file_name = "prices", export_dir = dir
    )
    testthat::expect_match(object = out, regexp = "# exported: prices.csv")
    testthat::expect_match(object = out, regexp = "# rows: 4")
    testthat::expect_match(object = out, regexp = "# columns: 3")
    # a small file is reported in bytes or KB, not as "0.00 MB"
    testthat::expect_match(object = out, regexp = "# size: [0-9.]+ (bytes|KB)")
    testthat::expect_no_match(object = out, regexp = "80.5")
    back <- utils::read.csv(file = file.path(dir, "prices.csv"))
    testthat::expect_identical(object = nrow(back), expected = 4L)
    testthat::expect_identical(object = back$zone[3L], expected = "it's")
    testthat::expect_true(object = is.na(back$ts_point_price_amount[2L]))
  }
)

testthat::test_that(
  desc = "db_export() writes a query result as Parquet",
  code = {
    dir <- .export_fixture()
    out <- entsoeapi.mcp:::db_export(
      sql = paste(
        "SELECT zone, ts_point_price_amount FROM prices_abc123",
        "WHERE zone = 'DE-LU'"
      ),
      format = "parquet",
      file_name = "de_lu.parquet",
      export_dir = dir
    )
    testthat::expect_match(object = out, regexp = "# exported: de_lu.parquet")
    testthat::expect_match(object = out, regexp = "# rows: 2")
    con <- DBI::dbConnect(drv = duckdb::duckdb())
    back <- DBI::dbGetQuery(
      conn = con,
      statement = sprintf(
        "SELECT * FROM read_parquet('%s')", file.path(dir, "de_lu.parquet")
      )
    )
    DBI::dbDisconnect(conn = con, shutdown = TRUE)
    testthat::expect_identical(object = nrow(back), expected = 2L)
    testthat::expect_named(
      object = back,
      expected = c("zone", "ts_point_price_amount")
    )
  }
)

testthat::test_that(
  desc = "db_export() refuses unsafe or mismatched file names",
  code = {
    dir <- .export_fixture()
    for (bad in c("../x", "sub/x", ".hidden", "a b", "", "x;rm")) {
      testthat::expect_match(
        object = entsoeapi.mcp:::db_export(
          table = "prices_abc123", file_name = bad, export_dir = dir
        ),
        regexp = "^# error: file_name must be a plain file name"
      )
    }
    testthat::expect_match(
      object = entsoeapi.mcp:::db_export(
        table = "prices_abc123", file_name = "x.parquet", export_dir = dir
      ),
      regexp = "ends in .parquet but format is 'csv'"
    )
    testthat::expect_length(object = list.files(path = dir), n = 0L)
  }
)

testthat::test_that(
  desc = "db_export() needs exactly one of table and sql, and a known format",
  code = {
    dir <- .export_fixture()
    testthat::expect_match(
      object = entsoeapi.mcp:::db_export(file_name = "x", export_dir = dir),
      regexp = "give either table or sql"
    )
    testthat::expect_match(
      object = entsoeapi.mcp:::db_export(
        table = "prices_abc123", sql = "SELECT 1", file_name = "x",
        export_dir = dir
      ),
      regexp = "give either table or sql"
    )
    testthat::expect_match(
      object = entsoeapi.mcp:::db_export(
        table = "prices_abc123", format = "xlsx", file_name = "x",
        export_dir = dir
      ),
      regexp = "format must be 'csv' or 'parquet'"
    )
  }
)

testthat::test_that(
  desc = "db_export() reports unknown tables and SQL errors",
  code = {
    dir <- .export_fixture()
    testthat::expect_match(
      object = entsoeapi.mcp:::db_export(
        table = "nope", file_name = "x", export_dir = dir
      ),
      regexp = "table 'nope' not found"
    )
    testthat::expect_match(
      object = entsoeapi.mcp:::db_export(
        sql = "SELECT * FROM nope", file_name = "x", export_dir = dir
      ),
      regexp = "^# error: .*nope"
    )
  }
)

testthat::test_that(
  desc = "db_export() does not overwrite unless asked",
  code = {
    dir <- .export_fixture()
    args <- list(table = "prices_abc123", file_name = "p", export_dir = dir)
    testthat::expect_match(
      object = do.call(entsoeapi.mcp:::db_export, args),
      regexp = "# exported"
    )
    testthat::expect_match(
      object = do.call(entsoeapi.mcp:::db_export, args),
      regexp = "p.csv already exists"
    )
    testthat::expect_match(
      object = do.call(
        entsoeapi.mcp:::db_export, c(args, list(overwrite = TRUE))
      ),
      regexp = "# exported"
    )
  }
)

testthat::test_that(
  desc = "db_export() explains a missing or unset export folder",
  code = {
    .export_fixture()
    testthat::expect_match(
      object = entsoeapi.mcp:::db_export(
        table = "prices_abc123", file_name = "x", export_dir = ""
      ),
      regexp = "export is not set up"
    )
    testthat::expect_match(
      object = entsoeapi.mcp:::db_export(
        table = "prices_abc123", file_name = "x",
        export_dir = file.path(tempdir(), "no-such-folder-x7")
      ),
      regexp = "does not exist"
    )
  }
)

testthat::test_that(
  desc = "export leaves the sql_query sandbox closed",
  code = {
    dir <- .export_fixture()
    entsoeapi.mcp:::db_export(
      table = "prices_abc123", file_name = "p", export_dir = dir
    )
    out <- entsoeapi.mcp:::db_query(
      sql = sprintf("COPY prices_abc123 TO '%s'", file.path(dir, "q.csv"))
    )
    testthat::expect_match(object = out, regexp = "^# error: Permission Error")
    out <- entsoeapi.mcp:::db_query(
      sql = sprintf("SELECT * FROM read_csv('%s')", file.path(dir, "p.csv"))
    )
    testthat::expect_match(object = out, regexp = "^# error: Permission Error")
    testthat::expect_false(object = file.exists(file.path(dir, "q.csv")))
  }
)


testthat::test_that(
  desc = "table names that need quotes work in list_tables and describe_table",
  code = {
    con <- entsoeapi.mcp:::db_con()
    DBI::dbExecute(con, 'CREATE TABLE "my-table" AS SELECT 7 AS val')
    withr::defer(DBI::dbExecute(con, 'DROP TABLE "my-table"'))

    testthat::expect_match(
      object = entsoeapi.mcp:::db_list(), regexp = '"my-table",1,"val"'
    )
    out <- entsoeapi.mcp:::db_describe(name = "my-table")
    testthat::expect_match(object = out, regexp = "# rows: 1\n")
    # the suggested query has to run as it is
    hint <- sub(pattern = ".*# suggested query: ", replacement = "", x = out)
    testthat::expect_match(
      object = entsoeapi.mcp:::db_query(sql = hint), regexp = "7"
    )
  }
)


testthat::test_that(
  desc = "db_query() prints midnight with its time",
  code = {
    out <- entsoeapi.mcp:::db_query(sql = paste(
      "SELECT * FROM (VALUES (TIMESTAMP '2026-01-01 00:00:00', 'a'),",
      "(TIMESTAMP '2026-01-01 00:15:00', NULL), (NULL, 'c')) t(ts, txt)"
    ))
    testthat::expect_identical(
      object = out,
      expected = paste(
        '"ts","txt"', '2026-01-01 00:00:00,"a"', "2026-01-01 00:15:00,NA",
        'NA,"c"', sep = "\n"
      )
    )
    # fractions of a second are not cut off
    testthat::expect_match(
      object = entsoeapi.mcp:::db_query(
        sql = "SELECT TIMESTAMP '2026-01-01 00:00:01.5' AS ts"
      ),
      regexp = "00:00:01.5",
      fixed = TRUE
    )
  }
)


# ── several series: hint, consumption, range ─────────────────────────────────

# a day of actual generation as Austria reports it: generation of two types,
# and the consumption of the pumped storage in series of its own
.gen_df <- function() {
  t <- as.POSIXct(c("2026-12-14 23:00", "2026-12-14 23:15"), tz = "UTC")
  at <- "Austria"
  data.frame(
    ts_in_bidding_zone_domain_name = c(at, at, at, at, NA, NA),
    ts_out_bidding_zone_domain_name = c(NA, NA, NA, NA, at, at),
    ts_mkt_psr_type_def = rep(c("Solar", "Pumped", "Pumped"), each = 2L),
    ts_mrid = c(1, 1, 2, 2, 3, 3),
    ts_point_dt_start = rep(t, 3L),
    ts_point_quantity = c(10, 20, 100, 200, 0, 0)
  )
}

.hint_of <- function(env) {
  sub(pattern = ".*# suggested query: ", replacement = "", x = env)
}


testthat::test_that(
  desc = "the suggested query keeps the reported series apart",
  code = {
    .clear_db()
    df <- data.frame(
      ts_point_dt_start = as.POSIXct(
        rep(c("2026-10-11 22:00", "2026-10-11 22:15"), 2L), tz = "UTC"
      ),
      ts_point_price_amount = c(100, 200, 10, 20),
      ts_classification_sequence_position = c(1, 1, 2, 2)
    )
    env <- entsoeapi.mcp:::db_store(
      df = df, prefix = "hint_ms", args_list = list(seed = "hint")
    )
    con <- entsoeapi.mcp:::db_con()
    for (text in c(env, entsoeapi.mcp:::db_describe(name = sub(
      pattern = "^# table: (\\S+).*", replacement = "\\1", x = env
    )))) {
      result <- DBI::dbGetQuery(conn = con, statement = .hint_of(text))
      testthat::expect_equal(
        object = result$ts_classification_sequence_position, expected = 1:2
      )
      testthat::expect_equal(object = result[[3L]], expected = c(150, 15))
    }
  }
)


testthat::test_that(
  desc = "consumption series are reported and left out of the suggested query",
  code = {
    .clear_db()
    env <- entsoeapi.mcp:::db_store(
      df = .gen_df(), prefix = "gen_actual", args_list = list(seed = "at")
    )
    testthat::expect_match(object = env, regexp = "consumption")
    testthat::expect_match(
      object = env,
      regexp = "ts_in_bidding_zone_domain_name IS NOT NULL",
      fixed = TRUE
    )
    testthat::expect_match(
      object = env, regexp = "ts_mkt_psr_type_def: Pumped, Solar", fixed = TRUE
    )
    # type and direction tell the series apart, the ids add nothing
    testthat::expect_no_match(object = env, regexp = "ts_mrid: ", fixed = TRUE)
    result <- DBI::dbGetQuery(
      conn = entsoeapi.mcp:::db_con(), statement = .hint_of(env)
    )
    testthat::expect_equal(
      object = result$ts_mkt_psr_type_def, expected = c("Pumped", "Solar")
    )
    testthat::expect_equal(object = result[[3L]], expected = c(150, 15))

    # both ends given (flows) or generation only: nothing to report
    both <- .gen_df()
    both$ts_in_bidding_zone_domain_name <- "Austria"
    both$ts_out_bidding_zone_domain_name <- "Hungary"
    for (df in list(both, .gen_df()[1:4, ])) {
      env <- entsoeapi.mcp:::db_store(
        df = df, prefix = "gen_other", args_list = list(seed = nrow(df))
      )
      testthat::expect_no_match(object = env, regexp = "consumption")
    }
  }
)


testthat::test_that(
  desc = "a long list of series values is marked as cut",
  code = {
    .clear_db()
    env_of <- function(n) {
      entsoeapi.mcp:::db_store(
        df = data.frame(
          ts_point_dt_start = as.POSIXct("2026-12-14 23:00", tz = "UTC"),
          ts_mrid = seq_len(n),
          ts_point_quantity = 1
        ),
        prefix = "many", args_list = list(n = n)
      )
    }
    testthat::expect_match(
      object = env_of(11L), regexp = "ts_mrid: 1, 2, .*, 10, \\.\\.\\.  "
    )
    testthat::expect_match(object = env_of(10L), regexp = "ts_mrid: .*, 10  ")
  }
)


testthat::test_that(
  desc = "rows outside the requested period are reported",
  code = {
    .clear_db()
    # a weekly contract returned for a request of one day (15 December)
    t <- as.POSIXct("2026-12-13 23:00", tz = "UTC") + 86400 * 0:6
    df <- data.frame(ts_point_dt_start = t, ts_point_quantity = 1:7)
    args <- list(period_start = "2026-12-15", period_end = "2026-12-16")
    env <- entsoeapi.mcp:::safe_to_cache(
      df = df, prefix = "range", args_list = args
    )
    testthat::expect_match(
      object = env, regexp = "6 of 7 rows lie outside the requested period"
    )
    # the filter of the note keeps the requested day
    where <- regmatches(
      x = env, m = regexpr(pattern = "ts_point_dt_start_cet >= [^\n]*", env)
    )
    table <- sub(pattern = "^# table: (\\S+).*", replacement = "\\1", x = env)
    kept <- DBI::dbGetQuery(
      conn = entsoeapi.mcp:::db_con(),
      statement = paste("SELECT * FROM", table, "WHERE", where)
    )
    testthat::expect_equal(object = kept$ts_point_quantity, expected = 2)
    # a repeated call and describe_table say so, too
    testthat::expect_match(
      object = entsoeapi.mcp:::db_describe(name = table),
      regexp = "6 of 7 rows lie outside"
    )
    # nothing to report when every row is inside
    testthat::expect_no_match(
      object = entsoeapi.mcp:::safe_to_cache(
        df = df, prefix = "range",
        args_list = list(period_start = "2026-12-14", period_end = "2026-12-21")
      ),
      regexp = "outside the requested period"
    )
  }
)


testthat::test_that(
  desc = "db_query() prints list and struct columns",
  code = {
    out <- entsoeapi.mcp:::db_query(sql = paste(
      "SELECT [1, 2] AS l, {'a': 1, 'b': 'x'} AS s, 'text' AS t",
      "UNION ALL SELECT NULL, {'a': 2, 'b': NULL}, NULL"
    ))
    testthat::expect_match(object = out, regexp = "[1, 2]", fixed = TRUE)
    testthat::expect_match(object = out, regexp = "{a: 1, b: x}", fixed = TRUE)
    testthat::expect_match(object = out, regexp = '"text"', fixed = TRUE)
    testthat::expect_no_match(object = out, regexp = "# error")
  }
)
