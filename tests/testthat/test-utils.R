testthat::test_that(
  desc = "parse_date() converts YYYY-MM-DD strings to Europe/Brussels POSIXct",
  code = {
    result <- entsoeapi.mcp:::parse_date(ts = "2024-03-15")
    expect_s3_class(result, "POSIXct")
    testthat::expect_equal(
      object = format(result, "%Y-%m-%d"),
      expected = "2024-03-15"
    )
    testthat::expect_equal(
      object = attr(x = result, which = "tzone"),
      expected = "Europe/Brussels"
    )
  }
)

testthat::test_that(
  desc = "parse_date() passes POSIXct through unchanged",
  code = {
    ts <- as.POSIXct(x = "2024-03-15 12:00:00", tz = "UTC")
    expect_identical(
      object = entsoeapi.mcp:::parse_date(ts = ts),
      expected = ts
    )
  }
)

testthat::test_that(
  desc = "parse_date() handles start-of-year boundary",
  code = {
    result <- entsoeapi.mcp:::parse_date(ts = "2024-01-01")
    testthat::expect_equal(
      object = format(x = result, format = "%Y-%m-%d"),
      expected = "2024-01-01"
    )
  }
)


# ── slim_ts() ────────────────────────────────────────────────────────────────

testthat::test_that(
  desc = "slim_ts() drops columns where all non-NA values are identical",
  code = {
    df <- data.frame(
      datetime  = as.POSIXct(
        x = c("2024-01-01", "2024-01-02"),
        tz = "Europe/Brussels"
      ),
      value     = c(100, 200),
      unit      = c("MW", "MW"), # constant — will be dropped
      # constant, but 'name' matches keep_pattern
      area_name = c("Germany", "Germany")
    )
    result <- entsoeapi.mcp:::slim_ts(df = df)
    testthat::expect_false(object = "unit" %in% names(result))
    testthat::expect_true(object = "area_name" %in% names(result))
    testthat::expect_true(object = "value" %in% names(result))
    testthat::expect_true(object = "datetime" %in% names(result))
  }
)

testthat::test_that(
  desc = "slim_ts() keeps columns whose name matches the keep_pattern",
  code = {
    df <- data.frame(
      eic_code = rep("10Y1001A1001A83F", 3),  # constant, but 'eic' matches
      price    = rep(50.0, 3),                # constant, but 'price' matches
      junk     = rep("X", 3)                  # constant, no match → dropped
    )
    result <- entsoeapi.mcp:::slim_ts(df = df)
    testthat::expect_true(object = "eic_code" %in% names(result))
    testthat::expect_true(object = "price" %in% names(result))
    testthat::expect_false(object = "junk" %in% names(result))
  }
)

testthat::test_that(
  desc = "slim_ts() keeps constant unit EICs (plant and generator mrid)",
  code = {
    df <- data.frame(
      ts_registered_resource_mrid = rep("46WPU0000000062N", 3),
      ts_production_mrid = rep("11W0-0000-0708-1", 3),
      ts_production_psr_mrid = rep("11W0-0000-0245-J", 3),
      ts_mkt_psr_type_psr_mrid = rep("46WGU0000000001C", 3),
      ts_mrid = rep("abc", 3),  # time series id: constant, still dropped
      ts_point_quantity = c(1, 2, 3)
    )
    result <- entsoeapi.mcp:::slim_ts(df = df)
    testthat::expect_true(
      object = all(
        c(
          "ts_registered_resource_mrid", "ts_production_mrid",
          "ts_production_psr_mrid", "ts_mkt_psr_type_psr_mrid"
        ) %in% names(result)
      )
    )
    testthat::expect_false(object = "ts_mrid" %in% names(result))
  }
)

testthat::test_that(
  desc = "slim_ts() returns empty data frame unchanged",
  code = {
    df <- data.frame(a = integer(0), b = character(0))
    testthat::expect_identical(
      object = entsoeapi.mcp:::slim_ts(df),
      expected = df
    )
  }
)

testthat::test_that(
  desc = "slim_ts() returns non-data-frame input unchanged",
  code = {
    x <- list(a = 1)
    testthat::expect_identical(
      object = entsoeapi.mcp:::slim_ts(x),
      expected = x
    )
  }
)

testthat::test_that(
  desc = "slim_ts() keeps varying columns regardless of name",
  code = {
    df <- data.frame(
      x = c(1, 2, 3),
      y = c("a", "a", "b")
    )
    result <- entsoeapi.mcp:::slim_ts(df = df)
    testthat::expect_true(object = all(c("x", "y") %in% names(result)))
  }
)


# ── add_cet_time() ───────────────────────────────────────────────────────────

# quarter-hourly UTC points covering one Central European delivery day
.qh_day <- function(from_utc, to_utc) {
  seq(
    from = as.POSIXct(from_utc, tz = "UTC"),
    to = as.POSIXct(to_utc, tz = "UTC") - 15L * 60L,
    by = "15 min"
  )
}

testthat::test_that(
  desc = "add_cet_time() adds the _cet column right after its source",
  code = {
    df <- data.frame(
      ts_mrid = 1,
      ts_point_dt_start = as.POSIXct(
        c("2026-07-01 10:00", "2026-01-15 10:00"), tz = "UTC"
      ),
      ts_point_price_amount = c(50, 60)
    )
    out <- entsoeapi.mcp:::add_cet_time(df = df)
    testthat::expect_identical(
      object = names(out),
      expected = c(
        "ts_mrid", "ts_point_dt_start", "ts_point_dt_start_cet",
        "ts_point_price_amount"
      )
    )
    # summer is UTC+2 (CEST), winter UTC+1 (CET); stored as a UTC clock
    testthat::expect_identical(
      object = format(out$ts_point_dt_start_cet, tz = "UTC"),
      expected = c("2026-07-01 12:00:00", "2026-01-15 11:00:00")
    )
    testthat::expect_identical(
      object = out$ts_point_dt_start, expected = df$ts_point_dt_start
    )
  }
)

testthat::test_that(
  desc = "add_cet_time() keeps DST changeover days whole (100 and 92 points)",
  code = {
    autumn <- entsoeapi.mcp:::add_cet_time(
      df = data.frame(
        ts_point_dt_start = .qh_day("2026-10-24 22:00", "2026-10-25 23:00")
      )
    )
    testthat::expect_identical(
      object = table(as.Date(autumn$ts_point_dt_start_cet, tz = "UTC")),
      expected = table(as.Date(rep("2026-10-25", 100L)))
    )
    spring <- entsoeapi.mcp:::add_cet_time(
      df = data.frame(
        ts_point_dt_start = .qh_day("2027-03-27 23:00", "2027-03-28 22:00")
      )
    )
    testthat::expect_identical(
      object = table(as.Date(spring$ts_point_dt_start_cet, tz = "UTC")),
      expected = table(as.Date(rep("2027-03-28", 92L)))
    )
    # the 02:00 local hour is skipped in spring
    testthat::expect_false(
      object = any(
        format(spring$ts_point_dt_start_cet, "%H", tz = "UTC") == "02"
      )
    )
  }
)

testthat::test_that(
  desc = "add_cet_time() handles bid_ts_ columns and skips everything else",
  code = {
    df <- data.frame(
      bid_ts_point_dt_start = as.POSIXct("2026-07-01 10:00", tz = "UTC"),
      ts_time_interval_start = as.POSIXct("2026-07-01 10:00", tz = "UTC"),
      ts_point_dt_start = "2026-07-01 10:00"  # not POSIXct: left alone
    )
    out <- entsoeapi.mcp:::add_cet_time(df = df)
    testthat::expect_identical(
      object = names(out),
      expected = c(
        "bid_ts_point_dt_start", "bid_ts_point_dt_start_cet",
        "ts_time_interval_start", "ts_point_dt_start"
      )
    )
    testthat::expect_identical(
      object = entsoeapi.mcp:::add_cet_time(df = data.frame(x = 1:2)),
      expected = data.frame(x = 1:2)
    )
  }
)


# ── safe_to_csv() ────────────────────────────────────────────────────────────

testthat::test_that(
  desc = "safe_to_csv() returns '(no data)' for NULL",
  code = {
    testthat::expect_equal(
      object = entsoeapi.mcp:::safe_to_csv(df = NULL),
      expected = "(no data)"
    )
  }
)

testthat::test_that(
  desc = "safe_to_csv() returns '(no data)' for zero-row data frame",
  code = {
    testthat::expect_equal(
      object = data.frame(a = integer(0)) |>
        entsoeapi.mcp:::safe_to_csv(),
      expected = "(no data)"
    )
  }
)

testthat::test_that(
  desc = "safe_to_csv() returns valid CSV with header row",
  code = {
    df <- data.frame(
      time = c("2024-01-01", "2024-01-02"),
      value = c(10L, 20L)
    )
    out <- entsoeapi.mcp:::safe_to_csv(df = df)
    lines <- strsplit(x = out, split = "\n")[[1]]
    testthat::expect_true(object = grepl(pattern = "time", x = lines[1]))
    testthat::expect_true(object = grepl(pattern = "value", x = lines[1]))
    # header + 2 data rows
    testthat::expect_equal(object = length(lines), expected = 3L)
  }
)

testthat::test_that(
  desc = "safe_to_csv() truncates to max_rows and appends notice",
  code = {
    df <- data.frame(x = seq_len(150L))
    out <- entsoeapi.mcp:::safe_to_csv(df = df, max_rows = 100L)
    lines <- strsplit(x = out, split = "\n")[[1]]
    # header + 100 data rows + 1 truncation comment = 102
    testthat::expect_equal(object = length(lines), expected = 102L)
    testthat::expect_true(object = grepl(pattern = "truncated", x = out))
    testthat::expect_true(object = grepl(pattern = "100 of 150", x = out))
  }
)

testthat::test_that(
  desc = paste(
    "safe_to_csv() does NOT append truncation notice",
    "when rows <= max_rows"
  ),
  code = {
    out <- data.frame(x = seq_len(50L)) |>
      entsoeapi.mcp:::safe_to_csv(max_rows = 100L)
    testthat::expect_false(object = grepl(pattern = "truncated", x = out))
  }
)

testthat::test_that(
  desc = "safe_to_csv() falls back to JSON for list input",
  code = {
    x <- list(a = 1, b = "two")
    out <- entsoeapi.mcp:::safe_to_csv(df = x)
    # JSON output should be parseable
    parsed <- jsonlite::fromJSON(txt = out)
    testthat::expect_equal(object = parsed$a, expected = 1)
    testthat::expect_equal(object = parsed$b, expected = "two")
  }
)


# ── parse_date() validation ──────────────────────────────────────────────────

testthat::test_that(
  desc = "parse_date() names the argument and expected format on bad input",
  code = {
    period_start <- "Oct 1"
    testthat::expect_error(
      object = entsoeapi.mcp:::parse_date(period_start),
      regexp = "^period_start must be a date in YYYY-MM-DD format.*Oct 1"
    )
  }
)

testthat::test_that(
  desc = "parse_date() rejects NA, empty, non-character and vector input",
  code = {
    my_list <- list(NA_character_, "", 20240315, c("2024-01-01", "2024-01-02"))
    for (bad in my_list) {
      testthat::expect_error(
        object = entsoeapi.mcp:::parse_date(ts = bad),
        regexp = "must be a date in YYYY-MM-DD format"
      )
    }
  }
)

testthat::test_that(
  desc = "parse_date() errors without warnings for impossible dates",
  code = {
    testthat::expect_no_warning(
      object = try(entsoeapi.mcp:::parse_date(ts = "2024-02-30"), silent = TRUE)
    )
    testthat::expect_error(
      object = entsoeapi.mcp:::parse_date(ts = "2024-02-30"),
      regexp = "^date must be a date in YYYY-MM-DD format.*2024-02-30"
    )
  }
)


testthat::test_that(
  desc = "slim_ts() keeps constant columns that carry meaning",
  code = {
    df <- data.frame(
      ts_flow_direction = "A02",
      ts_flow_direction_def = "DOWN",
      reason_text = "Foreseen maintenance",
      ts_reason_code = "B19",
      doc_status = "Cancelled",
      ts_acquiring_domain_mrid = "10YAT-APG------L",
      ts_connecting_domain_mrid = "10YHU-MAVIR----U",
      revision_number = 1,
      ts_resolution = "PT15M",
      ts_point_quantity = c(1, 2)
    )
    testthat::expect_named(
      object = entsoeapi.mcp:::slim_ts(df = df),
      expected = setdiff(names(df), c("revision_number", "ts_resolution"))
    )
  }
)


testthat::test_that(
  desc = "safe_to_csv(slim = FALSE) keeps constant columns",
  code = {
    out <- entsoeapi.mcp:::safe_to_csv(
      df = data.frame(title = "T", description = "D"), slim = FALSE
    )
    testthat::expect_identical(
      object = out, expected = "\"title\",\"description\"\n\"T\",\"D\""
    )
  }
)


testthat::test_that(
  desc = "a period without a day in it is explained, and nothing is fetched",
  code = {
    fetched <- FALSE
    call <- \(from, to) {
      entsoeapi.mcp:::safe_to_cache(
        df = {
          fetched <<- TRUE
          NULL
        },
        prefix = "load_actual",
        args_list = list(period_start = from, period_end = to)
      )
    }
    testthat::expect_error(
      object = call("2026-12-31", "2026-12-31"),
      regexp = "exclusive.*'2027-01-01'"
    )
    testthat::expect_error(
      object = call("2026-12-10", "2026-12-01"),
      regexp = "period_end .*before.* period_start"
    )
    testthat::expect_false(object = fetched)
    testthat::expect_equal(
      object = call("2026-12-10", "2026-12-11"), expected = "(no data)"
    )
    testthat::expect_true(object = fetched)
  }
)
