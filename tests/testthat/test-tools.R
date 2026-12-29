# ── .eic_filter() ────────────────────────────────────────────────────────────

testthat::test_that(
  desc = ".eic_filter() keeps only the five key columns, drops everything else",
  code = {
    df <- data.frame(
      eic_code = "X001",
      eic_display_name = "Zone A",
      eic_long_name = "Zone Alpha",
      market_participant_iso_country_code = "DE",
      eic_type_function_list = "Y",
      postal_code = "12345",
      vat_code = "VAT123"
    )
    result <- entsoeapi.mcp:::.eic_filter(df = df, query = NULL)
    testthat::expect_equal(
      object = sort(names(result)),
      expected = c(
        "eic_code", "eic_display_name", "eic_long_name",
        "market_participant_iso_country_code", "eic_type_function_list"
      ) |>
        sort()
    )
  }
)


testthat::test_that(
  desc = ".eic_filter() returns all rows when query is NULL",
  code = {
    df <- data.frame(
      eic_code = c("X001", "X002", "X003"),
      eic_display_name = c("Alpha", "Beta", "Gamma")
    )
    result <- entsoeapi.mcp:::.eic_filter(df = df, query = NULL)
    testthat::expect_equal(object = nrow(result), expected = 3L)
  }
)


testthat::test_that(
  desc = ".eic_filter() returns all rows when query is empty or whitespace",
  code = {
    df <- data.frame(
      eic_code = c("X001", "X002"),
      eic_display_name = c("Alpha", "Beta")
    )
    testthat::expect_equal(
      object = entsoeapi.mcp:::.eic_filter(df = df, query = "") |> nrow(),
      expected = 2L
    )
    testthat::expect_equal(
      object = entsoeapi.mcp:::.eic_filter(df = df, query = "   ") |> nrow(),
      expected = 2L
    )
  }
)


testthat::test_that(
  desc = ".eic_filter() filters rows case-insensitively on any key column",
  code = {
    df <- data.frame(
      eic_code = c("X001", "X002", "X003"),
      eic_display_name = c("Germany", "France", "Austria"),
      market_participant_iso_country_code = c("DE", "FR", "AT")
    )
    # Lowercase match on display name
    lower <- entsoeapi.mcp:::.eic_filter(df = df, query = "germany")
    testthat::expect_equal(object = nrow(lower), expected = 1L)
    testthat::expect_equal(object = lower$eic_code, expected = "X001")

    # Uppercase match on country code
    upper <- entsoeapi.mcp:::.eic_filter(df = df, query = "fr")
    testthat::expect_equal(object = nrow(upper), expected = 1L)
    testthat::expect_equal(object = upper$eic_code, expected = "X002")
  }
)


testthat::test_that(
  desc = ".eic_filter() returns zero rows when query matches nothing",
  code = {
    df <- data.frame(
      eic_code = c("X001", "X002"),
      eic_display_name = c("Germany", "France")
    )
    result <- entsoeapi.mcp:::.eic_filter(df = df, query = "zzznomatch")
    testthat::expect_equal(object = nrow(result), expected = 0L)
  }
)


testthat::test_that(
  desc = ".eic_filter() handles df that contains only a subset of key columns",
  code = {
    df <- data.frame(
      eic_code = c("X001", "X002"),
      eic_long_name = c("Zone Alpha", "Zone Beta"),
      irrelevant = c("drop", "me")
    )
    result <- entsoeapi.mcp:::.eic_filter(df = df, query = NULL)
    testthat::expect_true(object = "eic_code" %in% names(result))
    testthat::expect_true(object = "eic_long_name" %in% names(result))
    testthat::expect_false(object = "irrelevant" %in% names(result))
    # Columns absent from the input must not appear in the output
    testthat::expect_false(object = "eic_display_name" %in% names(result))
  }
)


# ── tool argument names ──────────────────────────────────────────────────────
# arguments is an ellmer::TypeObject (S7); parameter names live in @properties.

testthat::test_that(
  desc = "tool_load exposes eic, period_start, period_end, and type arguments",
  code = {
    arg_names <- attr(
      x = entsoeapi.mcp:::tool_load,
      which = "arguments"
    )@properties |>
      names()
    testthat::expect_true(
      object = all(
        c("eic", "period_start", "period_end", "type") %in% arg_names
      )
    )
  }
)


testthat::test_that(
  desc = paste(
    "tool_gen_capacity exposes eic, year, per_unit, and psr_type arguments"
  ),
  code = {
    arg_names <- attr(
      x = entsoeapi.mcp:::tool_gen_capacity,
      which = "arguments"
    )@properties |>
      names()
    testthat::expect_true(
      object = all(c("eic", "year", "per_unit", "psr_type") %in% arg_names)
    )
  }
)


testthat::test_that(
  desc = "cross-border tools expose eic_in and eic_out, not bare eic",
  code = {
    border_tools <- list(
      entsoeapi.mcp:::tool_net_transfer_capacities,
      entsoeapi.mcp:::tool_day_ahead_commercial_sched,
      entsoeapi.mcp:::tool_cross_border_physical_flows,
      entsoeapi.mcp:::tool_outages_transmission_grid,
      entsoeapi.mcp:::tool_forecasted_transfer_capacities
    )
    for (t in border_tools) {
      nm        <- attr(x = t, which = "name")
      arg_names <- names(attr(x = t, which = "arguments")@properties)
      testthat::expect_true(
        object = all(c("eic_in", "eic_out") %in% arg_names),
        label = paste(nm, "should have eic_in and eic_out")
      )
      testthat::expect_false(
        object = "eic" %in% arg_names,
        label = paste(nm, "should not have bare 'eic'")
      )
    }
  }
)


# ── error paths (no network calls needed) ────────────────────────────────────
# parse_date() is network-free; the stop() fires inside switch() before any
# entsoeapi function is invoked.

testthat::test_that(
  desc = "tool_load errors with an informative message for an unknown type",
  code = {
    testthat::expect_error(
      object = entsoeapi.mcp:::tool_load(
        eic = "10Y1001A1001A83F",
        period_start = "2024-01-01",
        period_end = "2024-01-02",
        type = "not_a_valid_type"
      ),
      regexp = "Unknown type"
    )
  }
)


testthat::test_that(
  desc = paste(
    "tool_gen_time_series errors with an informative message for an",
    "unknown type"
  ),
  code = {
    testthat::expect_error(
      object = entsoeapi.mcp:::tool_gen_time_series(
        eic = "10Y1001A1001A83F",
        period_start = "2024-01-01",
        period_end = "2024-01-02",
        type = "not_a_valid_type"
      ),
      regexp = "Unknown type"
    )
  }
)


# ── dispatch logic ───────────────────────────────────────────────────────────
# entsoeapi functions live in the *imports environment* (parent of the
# namespace), not the namespace itself, so with_mocked_bindings(.package=)
# cannot reach them. The imports env is locked, but lockEnvironment() only
# prevents *adding* new bindings — individual bindings can still be temporarily
# unlocked with unlockBinding() / lockBinding().  All mocked functions must
# therefore exist in the imports env first (NAMESPACE importFrom declarations
# required). safe_to_csv IS in the namespace, so it stays with
# with_mocked_bindings.

.with_imp_bindings <- function(bindings, expr) {
  env <- getNamespace(name = "entsoeapi.mcp") |> parent.env()
  nms <- names(bindings)

  old_vals <- setNames(
    object = lapply(X = nms, FUN = \(nm) get(x = nm, envir = env)),
    nm = nms
  )
  for (nm in nms) {
    unlockBinding(sym = nm, env = env)
    assign(x = nm, value = bindings[[nm]], envir = env)
  }

  on.exit(
    expr = {
      for (nm in nms) {
        assign(x = nm, value = old_vals[[nm]], envir = env)
        lockBinding(sym = nm, env = env)
      }
    },
    add = TRUE
  )

  force(expr)
}


testthat::test_that(
  desc = paste(
    "tool_gen_capacity calls gen_installed_capacity_per_pt when",
    "per_unit = FALSE"
  ),
  code = {
    called <- NULL
    .with_imp_bindings(
      bindings = list(
        gen_installed_capacity_per_pt = \(...) {
          called <<- "per_pt"
          data.frame(x = 1L)
        },
        gen_installed_capacity_per_pu = \(...) {
          called <<- "per_pu"
          data.frame(x = 1L)
        }
      ),
      expr = testthat::with_mocked_bindings(
        safe_to_csv = \(df, ...) {
          force(df)
          "csv"
        },
        safe_to_cache = \(df, ...) {
          force(df)
          "csv"
        },
        .package = "entsoeapi.mcp",
        entsoeapi.mcp:::tool_gen_capacity(
          eic = "X",
          year = 2024L,
          per_unit = FALSE
        )
      )
    )
    testthat::expect_equal(object = called, expected = "per_pt")
  }
)


testthat::test_that(
  desc = paste(
    "tool_gen_capacity calls gen_installed_capacity_per_pu when",
    "per_unit = TRUE"
  ),
  code = {
    called <- NULL
    .with_imp_bindings(
      bindings = list(
        gen_installed_capacity_per_pt = \(...) {
          called <<- "per_pt"
          data.frame(x = 1L)
        },
        gen_installed_capacity_per_pu = \(...) {
          called <<- "per_pu"
          data.frame(x = 1L)
        }
      ),
      expr = testthat::with_mocked_bindings(
        safe_to_csv = \(df, ...) {
          force(df)
          "csv"
        },
        safe_to_cache = \(df, ...) {
          force(df)
          "csv"
        },
        .package = "entsoeapi.mcp",
        entsoeapi.mcp:::tool_gen_capacity(
          eic = "X",
          year = 2024L,
          per_unit = TRUE
        )
      )
    )
    testthat::expect_equal(object = called, expected = "per_pu")
  }
)


testthat::test_that(
  desc = "tool_load dispatches to load_actual_total for type = 'actual'",
  code = {
    called <- NULL
    .with_imp_bindings(
      bindings = list(
        load_actual_total = \(...) {
          called <<- "load_actual_total"
          data.frame(x = 1L)
        }
      ),
      expr = testthat::with_mocked_bindings(
        safe_to_csv = \(df, ...) {
          force(df)
          "csv"
        },
        safe_to_cache = \(df, ...) {
          force(df)
          "csv"
        },
        .package = "entsoeapi.mcp",
        entsoeapi.mcp:::tool_load(
          eic = "10Y1001A1001A83F",
          period_start = "2024-01-01",
          period_end = "2024-01-02",
          type = "actual"
        )
      )
    )
    testthat::expect_equal(object = called, expected = "load_actual_total")
  }
)


testthat::test_that(
  desc = paste(
    "tool_load dispatches to load_day_ahead_total_forecast for",
    "type = 'day_ahead'"
  ),
  code = {
    called <- NULL
    .with_imp_bindings(
      bindings = list(
        load_day_ahead_total_forecast = \(...) {
          called <<- "load_day_ahead_total_forecast"
          data.frame(x = 1L)
        }
      ),
      expr = testthat::with_mocked_bindings(
        safe_to_csv = \(df, ...) {
          force(df)
          "csv"
        },
        safe_to_cache = \(df, ...) {
          force(df)
          "csv"
        },
        .package = "entsoeapi.mcp",
        entsoeapi.mcp:::tool_load(
          eic = "10Y1001A1001A83F",
          period_start = "2024-01-01",
          period_end = "2024-01-02",
          type = "day_ahead"
        )
      )
    )
    testthat::expect_equal(
      object = called,
      expected = "load_day_ahead_total_forecast"
    )
  }
)


# ── full-coverage tool invocation helper ─────────────────────────────────────
# Mocks one (or more) entsoeapi function(s) in the *imports* env and
# safe_to_csv in the *namespace*, then invokes the tool with `call_args`.
# Verifies (a) the mocked fn(s) ran and (b) the closure returned the mocked
# CSV string. Each generated mock closure must `force(nm)` so its captured
# name is bound by value, not by lazy reference into the lapply frame.
.expect_tool_calls <- function(tool_obj, entsoeapi_fns, call_args) {
  called <- character()
  bindings <- lapply(
    X = entsoeapi_fns,
    FUN = \(nm) {
      force(nm)
      \(...) {
        called <<- c(called, nm)
        data.frame(x = 1L)
      }
    }
  )
  names(bindings) <- entsoeapi_fns
  result <- .with_imp_bindings(
    bindings = bindings,
    expr = testthat::with_mocked_bindings(
      safe_to_csv = \(df, ...) {
        force(df)
        "csv"
      },
      safe_to_cache = \(df, ...) {
        force(df)
        "csv"
      },
      .package = "entsoeapi.mcp",
      do.call(what = tool_obj, args = call_args)
    )
  )
  testthat::expect_setequal(object = called, expected = entsoeapi_fns)
  testthat::expect_equal(object = result, expected = "csv")
}


# ── EIC lookup tools (no date arguments) ─────────────────────────────────────

testthat::test_that(
  desc = "tool_area_eic invokes entsoeapi::area_eic",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_area_eic,
    entsoeapi_fns = "area_eic",
    call_args = list()
  )
)


testthat::test_that(
  desc = "tool_party_eic invokes entsoeapi::party_eic",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_party_eic,
    entsoeapi_fns = "party_eic",
    call_args = list()
  )
)


testthat::test_that(
  desc = "tool_all_approved_eic invokes entsoeapi::all_approved_eic",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_all_approved_eic,
    entsoeapi_fns = "all_approved_eic",
    call_args = list()
  )
)


testthat::test_that(
  desc = "tool_resource_object_eic invokes entsoeapi::resource_object_eic",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_resource_object_eic,
    entsoeapi_fns = "resource_object_eic",
    call_args = list()
  )
)


testthat::test_that(
  desc = "tool_get_news invokes entsoeapi::get_news with the requested n",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_get_news,
    entsoeapi_fns = "get_news",
    call_args = list(n = 5L)
  )
)


# ── tool_load remaining switch() branches ────────────────────────────────────

testthat::test_that(
  desc = "tool_load dispatches to load_week_ahead_total_forecast",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_load,
    entsoeapi_fns = "load_week_ahead_total_forecast",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-08",
      type = "week_ahead"
    )
  )
)


testthat::test_that(
  desc = "tool_load dispatches to load_month_ahead_total_forecast",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_load,
    entsoeapi_fns = "load_month_ahead_total_forecast",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-02-01",
      type = "month_ahead"
    )
  )
)


testthat::test_that(
  desc = "tool_load dispatches to load_year_ahead_total_forecast",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_load,
    entsoeapi_fns = "load_year_ahead_total_forecast",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2025-01-01",
      type = "year_ahead"
    )
  )
)


testthat::test_that(
  desc = "tool_load dispatches to load_year_ahead_forecast_margin",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_load,
    entsoeapi_fns = "load_year_ahead_forecast_margin",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2025-01-01",
      type = "margin"
    )
  )
)


# ── tool_gen_time_series switch() branches ───────────────────────────────────

testthat::test_that(
  desc = "tool_gen_time_series dispatches to gen_per_prod_type for 'actual'",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_gen_time_series,
    entsoeapi_fns = "gen_per_prod_type",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02",
      type = "actual"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_gen_time_series dispatches to gen_wind_solar_forecasts for",
    "'wind_solar'"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_gen_time_series,
    entsoeapi_fns = "gen_wind_solar_forecasts",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02",
      type = "wind_solar"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_gen_time_series dispatches to gen_day_ahead_forecast for",
    "'day_ahead'"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_gen_time_series,
    entsoeapi_fns = "gen_day_ahead_forecast",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02",
      type = "day_ahead"
    )
  )
)


testthat::test_that(
  desc = "tool_gen_time_series dispatches to gen_per_gen_unit for 'per_unit'",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_gen_time_series,
    entsoeapi_fns = "gen_per_gen_unit",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02",
      type = "per_unit"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_gen_time_series dispatches to gen_storage_mean_filling_rate for",
    "'storage'"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_gen_time_series,
    entsoeapi_fns = "gen_storage_mean_filling_rate",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02",
      type = "storage"
    )
  )
)


# ── market tools ─────────────────────────────────────────────────────────────

testthat::test_that(
  desc = "tool_energy_prices invokes entsoeapi::energy_prices",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_energy_prices,
    entsoeapi_fns = "energy_prices",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = "tool_intraday_prices invokes entsoeapi::intraday_prices",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_intraday_prices,
    entsoeapi_fns = "intraday_prices",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_net_transfer_capacities invokes",
    "entsoeapi::net_transfer_capacities"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_net_transfer_capacities,
    entsoeapi_fns = "net_transfer_capacities",
    call_args = list(
      eic_in = "10Y1001A1001A83F",
      eic_out = "10YFR-RTE------C",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_day_ahead_commercial_sched invokes",
    "entsoeapi::day_ahead_commercial_sched"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_day_ahead_commercial_sched,
    entsoeapi_fns = "day_ahead_commercial_sched",
    call_args = list(
      eic_in = "10Y1001A1001A83F",
      eic_out = "10YFR-RTE------C",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_explicit_offered_transfer_capacities invokes",
    "entsoeapi::explicit_offered_transfer_capacities"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_explicit_offered_transfer_capacities,
    entsoeapi_fns = "explicit_offered_transfer_capacities",
    call_args = list(
      eic_in = "10Y1001A1001A83F",
      eic_out = "10YFR-RTE------C",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_flow_based_allocations invokes entsoeapi::flow_based_allocations"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_flow_based_allocations,
    entsoeapi_fns = "flow_based_allocations",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = "tool_congestion_income invokes entsoeapi::congestion_income",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_congestion_income,
    entsoeapi_fns = "congestion_income",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_allocated_transfer_capacities_3rd_countries invokes",
    "entsoeapi::allocated_transfer_capacities_3rd_countries"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_allocated_transfer_capacities_3rd_countries,
    entsoeapi_fns = "allocated_transfer_capacities_3rd_countries",
    call_args = list(
      eic_in = "10Y1001A1001A83F",
      eic_out = "10YFR-RTE------C",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


# ── transmission tools ───────────────────────────────────────────────────────

testthat::test_that(
  desc = paste(
    "tool_cross_border_physical_flows invokes",
    "entsoeapi::cross_border_physical_flows"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_cross_border_physical_flows,
    entsoeapi_fns = "cross_border_physical_flows",
    call_args = list(
      eic_in = "10Y1001A1001A83F",
      eic_out = "10YFR-RTE------C",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_total_commercial_sched invokes entsoeapi::total_commercial_sched"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_total_commercial_sched,
    entsoeapi_fns = "total_commercial_sched",
    call_args = list(
      eic_in = "10Y1001A1001A83F",
      eic_out = "10YFR-RTE------C",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = "tool_net_positions invokes entsoeapi::net_positions",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_net_positions,
    entsoeapi_fns = "net_positions",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_forecasted_transfer_capacities invokes",
    "entsoeapi::forecasted_transfer_capacities"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_forecasted_transfer_capacities,
    entsoeapi_fns = "forecasted_transfer_capacities",
    call_args = list(
      eic_in = "10Y1001A1001A83F",
      eic_out = "10YFR-RTE------C",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


# ── outages tools ────────────────────────────────────────────────────────────

testthat::test_that(
  desc = "tool_outages_gen_units invokes entsoeapi::outages_gen_units",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_outages_gen_units,
    entsoeapi_fns = "outages_gen_units",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = "tool_outages_prod_units invokes entsoeapi::outages_prod_units",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_outages_prod_units,
    entsoeapi_fns = "outages_prod_units",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_outages_transmission_grid invokes",
    "entsoeapi::outages_transmission_grid"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_outages_transmission_grid,
    entsoeapi_fns = "outages_transmission_grid",
    call_args = list(
      eic_in = "10Y1001A1001A83F",
      eic_out = "10YFR-RTE------C",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


# ── balancing tools ──────────────────────────────────────────────────────────

testthat::test_that(
  desc = "tool_imbalance_prices invokes entsoeapi::imbalance_prices",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_imbalance_prices,
    entsoeapi_fns = "imbalance_prices",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = "tool_imbalance_volumes invokes entsoeapi::imbalance_volumes",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_imbalance_volumes,
    entsoeapi_fns = "imbalance_volumes",
    call_args = list(
      eic = "10Y1001A1001A83F",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


testthat::test_that(
  desc = "tool_contracted_reserves invokes entsoeapi::contracted_reserves",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_contracted_reserves,
    entsoeapi_fns = "contracted_reserves",
    call_args = list(
      eic = "10Y1001A1001A83F",
      market_agreement_type = "A01",
      period_start = "2024-01-01",
      period_end = "2024-01-02"
    )
  )
)


# ── .eic_filter() matching rules ─────────────────────────────────────────────

testthat::test_that(
  desc = ".eic_filter() treats the query as a case-insensitive regex",
  code = {
    df <- data.frame(
      eic_code = c("X1", "X2", "X3"),
      eic_display_name = c("DE-LU", "AT", "FR")
    )
    result <- entsoeapi.mcp:::.eic_filter(df = df, query = "de|at")
    testthat::expect_equal(object = result$eic_code, expected = c("X1", "X2"))
  }
)

testthat::test_that(
  desc = ".eic_filter() matches an invalid regex literally, without warnings",
  code = {
    df <- data.frame(
      eic_code = c("X1", "X2"),
      eic_display_name = c("Unit C++ 1", "Unit C 2")
    )
    testthat::expect_no_warning(
      object = result <- entsoeapi.mcp:::.eic_filter(df = df, query = "c++")
    )
    testthat::expect_equal(object = result$eic_code, expected = "X1")
  }
)

testthat::test_that(
  desc = ".eic_filter() never matches NA cells",
  code = {
    df <- data.frame(
      eic_code = c("X1", "X2"),
      eic_long_name = c(NA, "Natural gas")
    )
    result <- entsoeapi.mcp:::.eic_filter(df = df, query = "NA")
    testthat::expect_equal(object = result$eic_code, expected = "X2")
  }
)

testthat::test_that(
  desc = ".eic_filter() returns zero rows, not an error, when nothing matches",
  code = {
    df <- data.frame(eic_code = c("X1", "X2"))
    result <- entsoeapi.mcp:::.eic_filter(df = df, query = "zzz")
    testthat::expect_equal(object = nrow(result), expected = 0L)
  }
)


# ── tool_gen_time_series: wind_solar process_type ────────────────────────────

testthat::test_that(
  desc = paste(
    "tool_gen_time_series passes process_type to gen_wind_solar_forecasts",
    "and defaults it to A01 (day-ahead)"
  ),
  code = {
    seen <- character()
    run <- \(...) {
      .with_imp_bindings(
        bindings = list(
          gen_wind_solar_forecasts = \(..., process_type) {
            seen <<- c(seen, process_type)
            data.frame(x = 1L)
          }
        ),
        expr = testthat::with_mocked_bindings(
          safe_to_cache = \(df, ...) {
            force(df)
            "csv"
          },
          .package = "entsoeapi.mcp",
          entsoeapi.mcp:::tool_gen_time_series(
            eic = "10Y1001A1001A82H",
            period_start = "2026-09-01",
            period_end = "2026-09-02",
            type = "wind_solar",
            ...
          )
        )
      )
    }
    run()
    run(process_type = "A40")
    run(process_type = "A18")
    testthat::expect_identical(
      object = seen, expected = c("A01", "A40", "A18")
    )
  }
)


testthat::test_that(
  desc = paste(
    "tool_gen_time_series caches each wind_solar process_type separately",
    "and leaves process_type out of the other types' cache key"
  ),
  code = {
    keys <- list()
    run <- \(...) {
      .with_imp_bindings(
        bindings = list(
          gen_wind_solar_forecasts = \(...) data.frame(x = 1L),
          gen_per_prod_type = \(...) data.frame(x = 1L)
        ),
        expr = testthat::with_mocked_bindings(
          safe_to_cache = \(df, prefix, args_list) {
            keys[[length(keys) + 1L]] <<- args_list
            "csv"
          },
          .package = "entsoeapi.mcp",
          entsoeapi.mcp:::tool_gen_time_series(
            eic = "10Y1001A1001A82H",
            period_start = "2026-09-01",
            period_end = "2026-09-02",
            ...
          )
        )
      )
    }
    run(type = "wind_solar", process_type = "A40")
    run(type = "actual", process_type = "A40")
    testthat::expect_identical(
      object = keys[[1L]]$process_type, expected = "A40"
    )
    testthat::expect_null(object = keys[[2L]]$process_type)
  }
)


# ── tool_border_capacity ─────────────────────────────────────────────────────

testthat::test_that(
  desc = "tool_border_capacity dispatches every type to its entsoeapi function",
  code = {
    fns <- c(
      implicit_offered = "implicit_offered_transfer_capacities",
      continuous_offered = "continuous_offered_transfer_capacities",
      allocated = "already_allocated_total_capacity",
      nominated = "total_nominated_capacity",
      auction_revenue = "auction_revenue",
      dc_link_limits = "intraday_cross_border_transfer_limits"
    )
    border <- list(
      eic_in = "10YBA-JPCC-----D", eic_out = "10YHR-HEP------M",
      period_start = "2026-12-08", period_end = "2026-12-10"
    )
    for (type in names(fns)) {
      .expect_tool_calls(
        tool_obj = entsoeapi.mcp:::tool_border_capacity,
        entsoeapi_fns = fns[[type]],
        call_args = c(border, type = type)
      )
    }
    # the default type
    .expect_tool_calls(
      tool_obj = entsoeapi.mcp:::tool_border_capacity,
      entsoeapi_fns = "implicit_offered_transfer_capacities",
      call_args = border
    )
  }
)


testthat::test_that(
  desc = paste(
    "tool_border_capacity passes the direction and the contract type, asks for",
    "the tidy output and uses a distinct cache prefix per type"
  ),
  code = {
    got <- list()
    cached <- list()
    # auction_revenue() and already_allocated_total_capacity() are not tidy by
    # default
    fake <- \(...) {
      got[[length(got) + 1L]] <<- list(...)
      data.frame(x = 1L)
    }
    run <- \(...) {
      .with_imp_bindings(
        bindings = list(
          implicit_offered_transfer_capacities = fake,
          already_allocated_total_capacity = fake,
          auction_revenue = fake
        ),
        expr = testthat::with_mocked_bindings(
          safe_to_cache = \(df, prefix, args_list) {
            force(df)
            cached[[length(cached) + 1L]] <<- c(prefix = prefix, args_list)
            "csv"
          },
          .package = "entsoeapi.mcp",
          entsoeapi.mcp:::tool_border_capacity(
            eic_in = "10YBA-JPCC-----D", eic_out = "10YHR-HEP------M",
            period_start = "2026-12-08", period_end = "2026-12-10", ...
          )
        )
      )
    }
    run()
    run(type = "allocated", contract_type = "A03")
    run(type = "auction_revenue", contract_type = "A04")
    for (args in got) {
      testthat::expect_identical(object = args$eic_in, "10YBA-JPCC-----D")
      testthat::expect_identical(object = args$eic_out, "10YHR-HEP------M")
      testthat::expect_true(object = args$tidy_output)
    }
    testthat::expect_identical(
      object = vapply(got, \(a) a$contract_type, ""),
      expected = c("A01", "A03", "A04")
    )
    testthat::expect_identical(
      object = vapply(cached, \(a) a$prefix, ""),
      expected = paste0(
        "border_capacity_",
        c("implicit_offered", "allocated", "auction_revenue")
      )
    )
    # the contract type is part of the cache key
    testthat::expect_identical(
      object = vapply(cached, \(a) a$contract_type, ""),
      expected = c("A01", "A03", "A04")
    )
  }
)


testthat::test_that(
  desc = "tool_border_capacity names the valid types for an unknown one",
  code = {
    testthat::expect_error(
      object = entsoeapi.mcp:::tool_border_capacity(
        eic_in = "10YBA-JPCC-----D", eic_out = "10YHR-HEP------M",
        period_start = "2026-12-08", period_end = "2026-12-10",
        type = "ntc"
      ),
      regexp = "Unknown type 'ntc'.*implicit_offered.*dc_link_limits"
    )
  }
)


testthat::test_that(
  desc = "the border_capacity description warns about its traps",
  code = {
    text <- entsoeapi.mcp:::tool_border_capacity@description
    # nominated series overlap, revenue is an amount per point
    testthat::expect_match(object = text, regexp = "never add them up")
    testthat::expect_match(object = text, regexp = "SUM it for the total")
    # the bidding zone of GB has no DC link limits
    testthat::expect_match(object = text, regexp = "11Y0-0000-0265-K")
  }
)


# ── tool_congestion_management switch() branches ─────────────────────────────

testthat::test_that(
  desc = paste(
    "tool_congestion_management dispatches to redispatching_internal by",
    "default"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_congestion_management,
    entsoeapi_fns = "redispatching_internal",
    call_args = list(
      eic = "10YNL----------L",
      period_start = "2026-09-01",
      period_end = "2026-09-02"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_congestion_management dispatches to redispatching_cross_border for",
    "'redispatching_cross_border'"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_congestion_management,
    entsoeapi_fns = "redispatching_cross_border",
    call_args = list(
      eic_in = "10YDE-EON------1",
      eic_out = "10YAT-APG------L",
      period_start = "2026-09-01",
      period_end = "2026-09-03",
      type = "redispatching_cross_border"
    )
  )
)


testthat::test_that(
  desc = "tool_congestion_management dispatches to countertrading",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_congestion_management,
    entsoeapi_fns = "countertrading",
    call_args = list(
      eic_in = "10YFR-RTE------C",
      eic_out = "10YES-REE------0",
      period_start = "2026-09-01",
      period_end = "2026-09-03",
      type = "countertrading"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_congestion_management dispatches to costs_of_congestion_management",
    "for 'costs'"
  ),
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_congestion_management,
    entsoeapi_fns = "costs_of_congestion_management",
    call_args = list(
      eic = "10YBE----------2",
      period_start = "2025-01-01",
      period_end = "2025-12-31",
      type = "costs"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_congestion_management passes eic_in / eic_out in order and uses a",
    "distinct cache prefix per type"
  ),
  code = {
    got <- NULL
    prefixes <- character()
    run <- \(type) {
      .with_imp_bindings(
        bindings = list(
          redispatching_cross_border = \(eic_in, eic_out, ...) {
            got <<- c(eic_in, eic_out)
            data.frame(x = 1L)
          },
          countertrading = \(...) data.frame(x = 1L)
        ),
        expr = testthat::with_mocked_bindings(
          safe_to_cache = \(df, prefix, ...) {
            force(df)
            prefixes <<- c(prefixes, prefix)
            "csv"
          },
          .package = "entsoeapi.mcp",
          entsoeapi.mcp:::tool_congestion_management(
            eic_in = "10YDE-EON------1",
            eic_out = "10YAT-APG------L",
            period_start = "2026-09-01",
            period_end = "2026-09-03",
            type = type
          )
        )
      )
    }
    run(type = "redispatching_cross_border")
    run(type = "countertrading")
    testthat::expect_identical(
      object = got, expected = c("10YDE-EON------1", "10YAT-APG------L")
    )
    testthat::expect_identical(
      object = prefixes,
      expected = c(
        "congestion_redispatching_cross_border", "congestion_countertrading"
      )
    )
  }
)


testthat::test_that(
  desc = paste(
    "tool_congestion_management errors with an informative message for an",
    "unknown type"
  ),
  code = {
    testthat::expect_error(
      object = entsoeapi.mcp:::tool_congestion_management(
        eic = "10YNL----------L",
        period_start = "2026-09-01",
        period_end = "2026-09-02",
        type = "not_a_valid_type"
      ),
      regexp = "Unknown type"
    )
  }
)


testthat::test_that(
  desc = paste(
    "tool_congestion_management asks costs_of_congestion_management for the",
    "tidy output and passes event_nature through"
  ),
  code = {
    seen <- NULL
    .with_imp_bindings(
      bindings = list(
        costs_of_congestion_management = \(..., event_nature, tidy_output) {
          seen <<- list(event_nature = event_nature, tidy_output = tidy_output)
          data.frame(x = 1L)
        }
      ),
      expr = testthat::with_mocked_bindings(
        safe_to_cache = \(df, ...) {
          force(df)
          "csv"
        },
        .package = "entsoeapi.mcp",
        entsoeapi.mcp:::tool_congestion_management(
          eic = "10YBE----------2",
          period_start = "2025-01-01",
          period_end = "2026-01-01",
          type = "costs",
          event_nature = "B03"
        )
      )
    )
    testthat::expect_identical(
      object = seen, expected = list(event_nature = "B03", tidy_output = TRUE)
    )
  }
)


# ── tool_balancing switch() branches ─────────────────────────────────────────

.balancing_branches <- list(
  procured_capacity = "procured_balancing_capacity",
  activated_prices = "activated_balancing_prices",
  rr_frr_sharing = "sharing_of_rr_and_frr_capacity",
  bid_availability = "changes_to_bid_availability",
  current_state = "current_balancing_state",
  aggregated_bids = "aggregated_balancing_energy_bids",
  financial = "financial_expenses_and_income",
  fcr_total = "fcr_total_capacity",
  fcr_shares = "shares_of_fcr_capacity",
  rr_frr_capacity = "rr_and_frr_actual_capacity",
  netted_volumes = "netted_volumes",
  exchanged_volumes = "exchanged_volumes",
  border_volumes = "netted_volumes_per_border",
  border_capacity_limit = "balancing_border_cap_limit"
)

for (.type in names(.balancing_branches)) {
  local({
    type <- .type
    fn <- .balancing_branches[[type]]
    testthat::test_that(
      desc = paste0("tool_balancing dispatches '", type, "' to ", fn),
      code = .expect_tool_calls(
        tool_obj = entsoeapi.mcp:::tool_balancing,
        entsoeapi_fns = fn,
        call_args = list(
          eic = "10YCZ-CEPS-----N",
          eic_in = "10YBE----------2",
          eic_out = "10YFR-RTE------C",
          period_start = "2026-12-10",
          period_end = "2026-12-11",
          type = type
        )
      )
    )
  })
}


testthat::test_that(
  desc = "tool_balancing dispatches to procured_balancing_capacity by default",
  code = .expect_tool_calls(
    tool_obj = entsoeapi.mcp:::tool_balancing,
    entsoeapi_fns = "procured_balancing_capacity",
    call_args = list(
      eic = "10YCZ-CEPS-----N",
      period_start = "2026-12-10",
      period_end = "2026-12-11"
    )
  )
)


testthat::test_that(
  desc = paste(
    "tool_balancing fills in the default process_type, keeps an explicit one",
    "and uses a distinct cache prefix per type"
  ),
  code = {
    seen <- list()
    prefixes <- character()
    run <- \(type, process_type = NULL) {
      .with_imp_bindings(
        bindings = list(
          procured_balancing_capacity = \(..., process_type) {
            seen[["procured"]] <<- process_type
            data.frame(x = 1L)
          },
          rr_and_frr_actual_capacity = \(..., process_type) {
            seen[["rr_frr"]] <<- process_type
            data.frame(x = 1L)
          },
          netted_volumes_per_border = \(..., process_type) {
            seen[["border"]] <<- process_type
            data.frame(x = 1L)
          }
        ),
        expr = testthat::with_mocked_bindings(
          safe_to_cache = \(df, prefix, ...) {
            force(df)
            prefixes <<- c(prefixes, prefix)
            "csv"
          },
          .package = "entsoeapi.mcp",
          entsoeapi.mcp:::tool_balancing(
            eic = "10YCZ-CEPS-----N",
            eic_in = "10YBE----------2",
            eic_out = "10YFR-RTE------C",
            period_start = "2026-12-10",
            period_end = "2026-12-11",
            type = type,
            process_type = process_type
          )
        )
      )
    }
    run(type = "procured_capacity")
    run(type = "rr_frr_capacity")
    run(type = "border_volumes", process_type = "A51")
    testthat::expect_identical(
      object = seen,
      expected = list(procured = "A51", rr_frr = "A56", border = "A51")
    )
    testthat::expect_identical(
      object = prefixes,
      expected = c(
        "balancing_procured_capacity", "balancing_rr_frr_capacity",
        "balancing_border_volumes"
      )
    )
  }
)


testthat::test_that(
  desc = paste(
    "tool_balancing maps eic_in / eic_out to the acquiring / connecting area",
    "of netted_volumes_per_border"
  ),
  code = {
    got <- NULL
    .with_imp_bindings(
      bindings = list(
        netted_volumes_per_border = \(acquiring_eic, connecting_eic, ...) {
          got <<- c(acquiring_eic, connecting_eic)
          data.frame(x = 1L)
        }
      ),
      expr = testthat::with_mocked_bindings(
        safe_to_cache = \(df, ...) {
          force(df)
          "csv"
        },
        .package = "entsoeapi.mcp",
        entsoeapi.mcp:::tool_balancing(
          eic_in = "10YBE----------2",
          eic_out = "10YFR-RTE------C",
          period_start = "2026-12-10",
          period_end = "2026-12-11",
          type = "border_volumes"
        )
      )
    )
    testthat::expect_identical(
      object = got, expected = c("10YBE----------2", "10YFR-RTE------C")
    )
  }
)


testthat::test_that(
  desc = "tool_balancing errors with an informative message on an unknown type",
  code = {
    testthat::expect_error(
      object = entsoeapi.mcp:::tool_balancing(
        eic = "10YCZ-CEPS-----N",
        period_start = "2026-12-10",
        period_end = "2026-12-11",
        type = "elastic_demands"
      ),
      regexp = "Unknown type"
    )
  }
)


testthat::test_that(
  desc = paste(
    "tool_balancing passes rr_frr_sharing its own A51 default, the area eic",
    "and eic_in / eic_out as the acquiring / connecting area"
  ),
  code = {
    seen <- NULL
    .with_imp_bindings(
      bindings = list(
        sharing_of_rr_and_frr_capacity = \(
          eic, process_type, eic_acquiring, eic_connecting, ...
        ) {
          seen <<- c(eic, process_type, eic_acquiring, eic_connecting)
          data.frame(x = 1L)
        }
      ),
      expr = testthat::with_mocked_bindings(
        safe_to_cache = \(df, ...) {
          force(df)
          "csv"
        },
        .package = "entsoeapi.mcp",
        entsoeapi.mcp:::tool_balancing(
          eic = "10YAT-APG------L",
          eic_in = "10YCB-GERMANY--8",
          eic_out = "10YAT-APG------L",
          period_start = "2025-01-01",
          period_end = "2025-12-31",
          type = "rr_frr_sharing"
        )
      )
    )
    testthat::expect_identical(
      object = seen,
      expected = c(
        "10YAT-APG------L", "A51", "10YCB-GERMANY--8", "10YAT-APG------L"
      )
    )
  }
)


testthat::test_that(
  desc = paste(
    "tool_balancing defaults bid_availability to business_type C46 and passes",
    "an explicit business_type to activated_prices and bid_availability"
  ),
  code = {
    seen <- list()
    run <- \(type, business_type = NULL) {
      .with_imp_bindings(
        bindings = list(
          changes_to_bid_availability = \(..., business_type) {
            seen <<- c(seen, list(business_type))
            data.frame(x = 1L)
          },
          activated_balancing_prices = \(..., business_type) {
            seen <<- c(seen, list(business_type))
            data.frame(x = 1L)
          }
        ),
        expr = testthat::with_mocked_bindings(
          safe_to_cache = \(df, ...) {
            force(df)
            "csv"
          },
          .package = "entsoeapi.mcp",
          entsoeapi.mcp:::tool_balancing(
            eic = "10YCZ-CEPS-----N",
            period_start = "2026-12-10",
            period_end = "2026-12-11",
            type = type,
            business_type = business_type
          )
        )
      )
    }
    run(type = "bid_availability")
    run(type = "bid_availability", business_type = "C41")
    run(type = "activated_prices")
    run(type = "activated_prices", business_type = "A96")
    testthat::expect_identical(
      object = seen, expected = list("C46", "C41", NULL, "A96")
    )
  }
)


# ── tool_export_table ────────────────────────────────────────────────────────

testthat::test_that(
  desc = "tool_export_table passes its arguments on to db_export()",
  code = {
    captured <- NULL
    testthat::local_mocked_bindings(
      db_export = \(...) {
        captured <<- list(...)
        "# exported: x.csv"
      },
      .package = "entsoeapi.mcp"
    )
    out <- entsoeapi.mcp:::tool_export_table(
      file_name = "x", table = "t1", format = "parquet", overwrite = TRUE
    )
    testthat::expect_identical(object = out, expected = "# exported: x.csv")
    testthat::expect_identical(object = captured$table, expected = "t1")
    testthat::expect_null(object = captured$sql)
    testthat::expect_identical(object = captured$format, expected = "parquet")
    testthat::expect_identical(object = captured$file_name, expected = "x")
    testthat::expect_true(object = captured$overwrite)

    entsoeapi.mcp:::tool_export_table(file_name = "y", sql = "SELECT 1")
    testthat::expect_identical(object = captured$format, expected = "csv")
    testthat::expect_false(object = captured$overwrite)
  }
)


testthat::test_that(
  desc = "every period_end argument says the end date is exclusive",
  code = {
    ns <- asNamespace("entsoeapi.mcp")
    tools <- ns$all_tools()
    with_end <- Filter(
      f = \(x) "period_end" %in% names(x@arguments@properties),
      x = tools
    )
    testthat::expect_gt(object = length(with_end), expected = 10L)
    for (t in with_end) {
      testthat::expect_match(
        object = t@arguments@properties$period_end@description,
        regexp = "exclusive",
        info = t@name
      )
    }
  }
)


# ── EIC download failure, single news item, code descriptions ────────────────

testthat::test_that(
  desc = "the EIC tools report a failed download instead of 'no data'",
  code = {
    for (failed in list(NULL, data.frame())) {
      for (query in list(NULL, "Hungary")) {
        testthat::expect_error(
          object = entsoeapi.mcp:::.eic_filter(df = failed, query = query),
          regexp = "could not be downloaded"
        )
      }
    }
  }
)


testthat::test_that(
  desc = "tool_get_news returns the text of a single news item",
  code = {
    testthat::local_mocked_bindings(
      get_news = \(n) {
        data.frame(title = "Outage", pub_date = "Mon", description = "Text")
      },
      .package = "entsoeapi.mcp"
    )
    out <- entsoeapi.mcp:::tool_get_news(n = 1L)
    testthat::expect_match(object = out, regexp = '"Outage","Mon","Text"')
  }
)


testthat::test_that(
  desc = "the tool descriptions translate the ENTSO-E codes correctly",
  code = {
    # tool, argument, code = meaning pairs as documented by entsoeapi
    specs <- list(
      list(
        entsoeapi.mcp:::tool_net_transfer_capacities, "contract_type",
        c(A02 = "Week ahead", A03 = "Month ahead", A04 = "Year ahead")
      ),
      list(
        entsoeapi.mcp:::tool_forecasted_transfer_capacities,
        "market_agreement_type",
        c(
          A01 = "Day ahead", A02 = "Week ahead", A03 = "Month ahead",
          A04 = "Year ahead"
        )
      ),
      list(
        entsoeapi.mcp:::tool_flow_based_allocations, "process_type",
        c(
          A43 = "Day ahead", A44 = "Intraday", A32 = "Month ahead",
          A33 = "Year ahead"
        )
      ),
      list(
        entsoeapi.mcp:::tool_allocated_transfer_capacities_3rd_countries,
        "auction_category",
        c(A01 = "Base", A02 = "Peak", A03 = "Off peak", A04 = "Hourly")
      ),
      list(
        entsoeapi.mcp:::tool_contracted_reserves, "process_type",
        c(A52 = "FCR", A51 = "aFRR", A47 = "mFRR", A46 = "RR")
      )
    )
    for (spec in specs) {
      tool_def <- spec[[1L]]
      arg_text <- tool_def@arguments@properties[[spec[[2L]]]]@description
      for (text in c(tool_def@description, arg_text)) {
        for (code in names(spec[[3L]])) {
          testthat::expect_match(
            object = text,
            regexp = sprintf("'%s' (= )?%s", code, spec[[3L]][[code]])
          )
        }
      }
    }
  }
)


testthat::test_that(
  desc = "the outage tools say that active outages have no status",
  code = {
    ns <- asNamespace("entsoeapi.mcp")
    for (name in c("gen_units", "prod_units", "transmission_grid")) {
      testthat::expect_match(
        object = ns[[paste0("tool_outages_", name)]]@description,
        regexp = "doc_status IS NULL, not = 'Active'",
        fixed = TRUE, info = name
      )
    }
  }
)


# ── two-letter area queries, article numbers, row cap ────────────────────────

testthat::test_that(
  desc = ".eic_filter() takes a two-letter query as a code, not as a substring",
  code = {
    df <- data.frame(
      eic_code = paste0("X00", 1:7),
      eic_display_name = c(
        "BORDER_AREA", "DETNG-CH-AREA", "DE_LU", "UA", "UK", "GB_IFA", "SIDE"
      ),
      eic_long_name = c(
        "Border", "Border Area DE-Switzerland", "Germany_Luxemburg", "Ukraine",
        "United Kingdom", "IFA", "Side"
      ),
      market_participant_iso_country_code = c(rep(NA, 6L), "DE")
    )
    codes <- \(query) entsoeapi.mcp:::.eic_filter(df = df, query)$eic_code
    # the area itself comes before what only mentions it
    testthat::expect_equal(
      object = codes("DE"), expected = c("X003", "X002", "X007")
    )
    testthat::expect_equal(object = codes(" de "), expected = codes("DE"))
    # ENTSO-E uses both codes for the United Kingdom
    for (query in c("UK", "GB")) {
      testthat::expect_setequal(
        object = codes(query), expected = c("X005", "X006")
      )
    }
    # not a code in this list: search the text as before
    testthat::expect_equal(object = codes("KR"), expected = "X004")
    testthat::expect_equal(
      object = codes("border"), expected = c("X001", "X002")
    )
  }
)


testthat::test_that(
  desc = "the tool descriptions and the README cite the right articles",
  code = {
    articles <- c(
      explicit_offered_transfer_capacities = "11.1",
      flow_based_allocations = "11.1.B",
      congestion_income = "12.1.E",
      allocated_transfer_capacities_3rd_countries = "12.1.H",
      net_positions = "12.1.E",
      outages_transmission_grid = "10.1.A&B",
      imbalance_prices = "17.1.G",
      imbalance_volumes = "17.1.H",
      contracted_reserves = "17.1.B&C",
      gen_capacity = "14.1.B"
    )
    ns <- asNamespace("entsoeapi.mcp")
    for (name in names(articles)) {
      text <- ns[[paste0("tool_", name)]]@description
      testthat::expect_match(
        object = text, regexp = paste0("(", articles[[name]]), fixed = TRUE,
        info = name
      )
    }
    # the README is not part of the installed package
    readme <- testthat::test_path("..", "..", "README.md")
    testthat::skip_if_not(file.exists(readme))
    lines <- readLines(con = readme, encoding = "UTF-8")
    for (name in setdiff(x = names(articles), y = "gen_capacity")) {
      row <- grep(
        pattern = paste0("^\\| `", name, "`"), x = lines, value = TRUE
      )
      testthat::expect_match(
        object = row[[1L]], regexp = paste0("| ", articles[[name]], " "),
        fixed = TRUE, info = name
      )
    }
  }
)


testthat::test_that(
  desc = "only sql_query speaks of a row cap",
  code = {
    for (t in entsoeapi.mcp:::all_tools()) {
      if (t@name == "sql_query") next
      args <- vapply(
        X = t@arguments@properties, FUN = \(a) paste0(a@description, ""),
        FUN.VALUE = character(1L)
      )
      testthat::expect_no_match(
        object = paste(c(t@description, args), collapse = " "),
        regexp = "capped at 100|100-row|1-3 day",
        info = t@name
      )
    }
    testthat::expect_match(
      object = entsoeapi.mcp:::tool_gen_time_series@description,
      regexp = "consumption"
    )
  }
)
