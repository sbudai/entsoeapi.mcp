#' Description of every `period_end` argument.
#'
#' entsoeapi requests up to 00:00 of the end date, so the end date itself is
#' not included; a model passing the last day the user asked for would miss
#' it.
#'
#' @noRd
period_end_desc <- paste(
  "End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day,",
  "so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7",
  "January)."
)


#' Description of the `period_start` arguments.
#'
#' The tools cache their full result, so nothing is gained by asking for a few
#' days at a time.
#'
#' @noRd
period_start_desc <- paste(
  "Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one",
  "year: the full result is cached for sql_query, however many rows it has."
)


#' Note on the status codes in the descriptions of the outage tools.
#'
#' Only cancelled and withdrawn outages carry a status in the result; a model
#' filtering on 'Active' would find nothing.
#'
#' @noRd
outage_status_desc <- paste(
  "doc_status: 'A05' active, 'A09' cancelled, 'A13' withdrawn (omitted =",
  "active + cancelled). In the result active outages have no status: select",
  "them WHERE doc_status IS NULL, not = 'Active'. The column is missing when",
  "all outages are active."
)


# ============================================================
# EIC Lookup Tools (no date params)
# ============================================================

#' Helper: rows of an EIC table belonging to a two-letter country code.
#'
#' Searching for "DE" as text finds every "Border" and "Side". A code stands
#' alone in the names ("DE_LU", "Border Area DE-Switzerland", "NO1"), in
#' capitals, or in the country column. The areas named after the code come
#' first, the shortest name leading, because the result may be cut to its
#' first rows.
#'
#' @param df The EIC table, reduced to its key columns.
#' @param code Two capital letters. ENTSO-E uses both UK and GB for the United
#'   Kingdom, and EL is another code of Greece (GR).
#'
#' @return The matching rows of `df`.
#'
#' @noRd
.eic_by_country <- function(df, code) {
  aliases <- list(UK = c("UK", "GB"), GB = c("GB", "UK"), EL = c("EL", "GR"))
  if (is.null(aliases[[code]])) aliases[[code]] <- code
  codes <- paste(aliases[[code]], collapse = "|")
  in_names <- sprintf("(^|[^A-Za-z])(%s)([^A-Za-z]|$)", codes)
  cols <- intersect(
    x = c(
      "eic_display_name", "eic_long_name", "market_participant_iso_country_code"
    ),
    y = names(df)
  )
  hits <- lapply(
    X = df[cols], FUN = \(col) grepl(pattern = in_names, x = as.character(col))
  ) |>
    Reduce(f = `|`, init = logical(nrow(df)))
  df <- df[hits, , drop = FALSE]
  if (!"eic_display_name" %in% cols) return(df)
  name <- as.character(df$eic_display_name)
  leads <- grepl(pattern = sprintf("^(%s)([^A-Za-z]|$)", codes), x = name)
  rows <- order(!leads, ifelse(test = leads, yes = nchar(name), no = 0L))
  df[rows, , drop = FALSE]
}


#' Helper: keep only identification-relevant columns and filter rows by
#' a query string.
#' Drops rarely-needed metadata (postal_code, vat_code, parent,
#' responsible_party, status) to reduce context window usage.
#'
#' @param df A data frame returned by an EIC lookup function. `NULL` or an
#'   empty table means a failed download and raises an error.
#' @param query Optional filter string; matched case-insensitively against all
#'   columns. Two letters are looked up as a country code first, see
#'   `.eic_by_country()`. Pass `NULL` or `""` to skip filtering.
#'
#' @return a filtered data.frame
#'
#' @noRd
.eic_filter <- function(df, query) {
  # entsoeapi returns NULL (or an empty table) when the download failed; that
  # must not look like a search without a match
  if (is.null(df) || nrow(df) == 0L) {
    stop(
      "the EIC code list could not be downloaded from ENTSO-E; ",
      "try again in a moment",
      call. = FALSE
    )
  }
  key_cols <- c(
    "eic_code", "eic_display_name", "eic_long_name",
    "market_participant_iso_country_code", "eic_type_function_list"
  )
  needed_cols <- intersect(x = key_cols, y = names(df))
  df <- df[, needed_cols, drop = FALSE]
  if (!is.null(query) && grepl(pattern = "^\\s*[A-Za-z]{2}\\s*$", x = query)) {
    by_code <- .eic_by_country(df = df, code = toupper(trimws(query)))
    if (nrow(by_code) > 0L) return(by_code)
  }
  if (!is.null(query) && nchar(trimws(query)) > 0L) {
    # one vectorised grepl() per column instead of apply() over rows, which
    # coerces the frame to a character matrix (1.1 s -> 0.15 s on the
    # 74k-row all_approved_eic table)
    # the query is a regular expression ('DE|AT' works); one that is not
    # valid (e.g. 'C++') is matched literally instead of erroring
    is_regex <- tryCatch(
      expr = suppressWarnings(grepl(pattern = query, x = "")) |> is.logical(),
      error = \(e) FALSE
    )
    needle <- if (is_regex) query else tolower(query)
    mask <- lapply(
      X = df,
      FUN = \(col) {
        col <- as.character(col)
        hit <- if (is_regex) {
          grepl(pattern = needle, x = col, ignore.case = TRUE)
        } else {
          grepl(pattern = needle, x = tolower(col), fixed = TRUE)
        }
        hit & !is.na(col)
      }
    ) |>
      Reduce(f = `|`, init = logical(nrow(df)))
    df <- df[mask, , drop = FALSE]
  }
  df
}


#' @importFrom ellmer tool type_string type_integer type_boolean
#' @importFrom entsoeapi area_eic party_eic all_approved_eic resource_object_eic
#' @importFrom entsoeapi get_news load_actual_total
#' @importFrom entsoeapi load_day_ahead_total_forecast
#' @importFrom entsoeapi load_week_ahead_total_forecast
#' @importFrom entsoeapi load_month_ahead_total_forecast
#' @importFrom entsoeapi load_year_ahead_total_forecast
#' @importFrom entsoeapi load_year_ahead_forecast_margin
#' @importFrom entsoeapi gen_per_prod_type gen_wind_solar_forecasts
#' @importFrom entsoeapi gen_day_ahead_forecast gen_per_gen_unit
#' @importFrom entsoeapi gen_storage_mean_filling_rate
#' @importFrom entsoeapi gen_installed_capacity_per_pt
#' @importFrom entsoeapi gen_installed_capacity_per_pu
#' @importFrom entsoeapi energy_prices intraday_prices
#' @importFrom entsoeapi net_transfer_capacities congestion_income
#' @importFrom entsoeapi day_ahead_commercial_sched
#' @importFrom entsoeapi explicit_offered_transfer_capacities
#' @importFrom entsoeapi flow_based_allocations
#' @importFrom entsoeapi allocated_transfer_capacities_3rd_countries
#' @importFrom entsoeapi implicit_offered_transfer_capacities
#' @importFrom entsoeapi continuous_offered_transfer_capacities
#' @importFrom entsoeapi already_allocated_total_capacity auction_revenue
#' @importFrom entsoeapi total_nominated_capacity
#' @importFrom entsoeapi intraday_cross_border_transfer_limits
#' @importFrom entsoeapi cross_border_physical_flows total_commercial_sched
#' @importFrom entsoeapi net_positions forecasted_transfer_capacities
#' @importFrom entsoeapi outages_gen_units outages_prod_units
#' @importFrom entsoeapi outages_transmission_grid
#' @importFrom entsoeapi imbalance_prices imbalance_volumes contracted_reserves
#' @importFrom entsoeapi redispatching_internal redispatching_cross_border
#' @importFrom entsoeapi countertrading costs_of_congestion_management
#' @importFrom entsoeapi procured_balancing_capacity current_balancing_state
#' @importFrom entsoeapi aggregated_balancing_energy_bids
#' @importFrom entsoeapi financial_expenses_and_income fcr_total_capacity
#' @importFrom entsoeapi shares_of_fcr_capacity rr_and_frr_actual_capacity
#' @importFrom entsoeapi netted_volumes exchanged_volumes
#' @importFrom entsoeapi netted_volumes_per_border balancing_border_cap_limit
#' @importFrom entsoeapi activated_balancing_prices changes_to_bid_availability
#' @importFrom entsoeapi sharing_of_rr_and_frr_capacity
tool_area_eic <- tool(
  name = "area_eic",
  fun = \(query = NULL) {
    area_eic() |>
      .eic_filter(query) |>
      safe_to_csv(max_rows = 200L)
  },
  description = paste(
    "Return Area Y EIC codes (bidding zones, control areas, member states,",
    "etc.). Pass a query string to filter by country name, ISO code, or zone",
    "name (case-insensitive). IMPORTANT: Always display the full table of",
    "matches to the user and ask them to confirm which EIC code to use before",
    "querying data - many countries have multiple bidding zones.",
    "When the query resolves to MULTIPLE EICs (e.g. Germany has at least",
    "three: DE-LU bidding zone '10Y1001A1001A82H', DE control area, and the",
    "historical DE-AT-LU zone), you MUST present every match with its",
    "eic_type_function_list and ask the user which to use before calling any",
    "downstream tool. Day-ahead and intraday PRICES are published per",
    "BIDDING ZONE (BZN); LOAD is published per CONTROL AREA (CTA);",
    "CROSS-BORDER flows and transfer capacities are published per BORDER.",
    "Pick the EIC whose eic_type_function_list matches the domain you need.",
    "Trigger phrases: 'EIC code for Germany', 'what zone is Austria',",
    "'find the bidding zone for France', 'look up EIC for HU'."
  ),
  arguments = list(
    query = type_string(
      description = paste(
        "Optional filter string, e.g. 'Germany', 'DE', 'France',",
        "'Bidding Zone'. Case-insensitive match against display name, long",
        "name, and country code. Two letters are taken as a country code:",
        "'DE' finds DE_LU, but not 'Border'."
      ),
      required = FALSE
    )
  )
)


tool_party_eic <- tool(
  name = "party_eic",
  fun = \(query = NULL) {
    party_eic() |>
      .eic_filter(query) |>
      safe_to_csv(max_rows = 200L)
  },
  description = paste(
    "Return Party X EIC codes for market participants (TSOs, traders, etc.).",
    "Pass a query string to filter by name or country code."
  ),
  arguments = list(
    query = type_string(
      description = paste(
        "Optional filter string, e.g. 'Germany', 'TSO', 'DE'.",
        "Case-insensitive."
      ),
      required = FALSE
    )
  )
)


tool_all_approved_eic <- tool(
  name = "all_approved_eic",
  fun = \(query = NULL) {
    all_approved_eic() |>
      .eic_filter(query) |>
      safe_to_csv(max_rows = 200L)
  },
  description = paste(
    "Return all approved EIC codes across all types (Area, Party, Tie-line,",
    "Resource Object, Substation, etc.) in one table. Slower than area_eic()",
    "alone. Pass a query string to filter results."
  ),
  arguments = list(
    query = type_string(
      description = paste(
        "Optional filter string, e.g. 'Germany', 'DE', 'Tie-line'.",
        "Case-insensitive."
      ),
      required = FALSE
    )
  )
)


tool_resource_object_eic <- tool(
  name = "resource_object_eic",
  fun = \(query = NULL) {
    resource_object_eic() |>
      .eic_filter(query) |>
      safe_to_csv(max_rows = 200L)
  },
  description = paste(
    "Return Resource Object W EIC codes - generation units and other",
    "resources. Pass a query string to filter by plant name, country code,",
    "or fuel type."
  ),
  arguments = list(
    query = type_string(
      description = paste(
        "Optional filter string, e.g. 'wind', 'DE', 'nuclear'.",
        "Case-insensitive."
      ),
      required = FALSE
    )
  )
)


tool_get_news <- tool(
  name = "get_news",
  fun = \(n = 10L) {
    # not slimmed: a single item has only constant columns
    get_news(n = as.integer(n)) |>
      safe_to_csv(slim = FALSE)
  },
  description = paste(
    "Fetch the latest news items from the ENTSO-E Transparency Platform RSS",
    "feed. Useful for checking maintenance windows or data availability",
    "issues."
  ),
  arguments = list(
    n = type_integer(
      description = "Number of news items to return. Defaults to 10.",
      required = FALSE
    )
  )
)


# ============================================================
# Load Tools
# ============================================================

tool_load <- tool(
  name = "load",
  fun = \(eic, period_start, period_end, type = "actual") {
    ps <- parse_date(period_start)
    pe <- parse_date(period_end)
    switch(type,
      actual = load_actual_total(eic, ps, pe, tidy_output = TRUE),
      day_ahead = load_day_ahead_total_forecast(
        eic, ps, pe, tidy_output = TRUE
      ),
      week_ahead = load_week_ahead_total_forecast(
        eic, ps, pe, tidy_output = TRUE
      ),
      month_ahead = load_month_ahead_total_forecast(
        eic, ps, pe, tidy_output = TRUE
      ),
      year_ahead = load_year_ahead_total_forecast(
        eic, ps, pe, tidy_output = TRUE
      ),
      margin = load_year_ahead_forecast_margin(
        eic, ps, pe, tidy_output = TRUE
      ),
      stop(
        "Unknown type '", type, "'. Use: actual, day_ahead, week_ahead,",
        " month_ahead, year_ahead, margin"
      )
    ) |>
      safe_to_cache(
        prefix = paste0("load_", type),
        args_list = list(
          eic = eic, period_start = period_start,
          period_end = period_end, type = type
        )
      )
  },
  description = paste(
    "Get real electricity consumption / demand data for a European country or",
    "bidding zone (e.g. Germany, Austria, Hungary, France). Use for any",
    "request about total load, power demand, electricity consumption, MW load",
    "profile, or actual/forecast demand.",
    "Returns actual ENTSO-E data - do NOT generate synthetic load values.",
    "Max 1-year API limit. type: 'actual' (6.1.A, default), 'day_ahead'",
    "(6.1.B), 'week_ahead' (6.1.C), 'month_ahead' (6.1.D), 'year_ahead'",
    "(6.1.E), 'margin' (8.1 year-ahead margin). Use area_eic() to find the",
    "EIC code."
  ),
  arguments = list(
    eic  = type_string(
      description = paste(
        "EIC code of the bidding zone, e.g. '10Y1001A1001A83F' for Germany."
      )
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(description = period_end_desc),
    type = type_string(
      description = paste(
        "Load series: 'actual' (default), 'day_ahead', 'week_ahead',",
        "'month_ahead', 'year_ahead', 'margin'."
      ),
      required = FALSE
    )
  )
)


# ============================================================
# Generation Tools
# ============================================================

tool_gen_time_series <- tool(
  name = "gen_time_series",
  fun = \(
    eic, period_start, period_end, type = "actual", gen_type = NULL,
    process_type = "A01"
  ) {
    ps <- parse_date(period_start)
    pe <- parse_date(period_end)
    switch(
      type,
      actual = gen_per_prod_type(
        eic, ps, pe, gen_type = gen_type, tidy_output = TRUE
      ),
      wind_solar = gen_wind_solar_forecasts(
        eic, ps, pe, process_type = process_type, tidy_output = TRUE
      ),
      day_ahead = gen_day_ahead_forecast(eic, ps, pe, tidy_output = TRUE),
      per_unit = gen_per_gen_unit(
        eic, ps, pe, gen_type = gen_type, tidy_output = TRUE
      ),
      storage = gen_storage_mean_filling_rate(eic, ps, pe, tidy_output = TRUE),
      stop(
        "Unknown type '", type,
        "'. Use: actual, wind_solar, day_ahead, per_unit, storage"
      )
    ) |>
      safe_to_cache(
        prefix = paste0("gen_", type),
        args_list = list(
          eic = eic, period_start = period_start,
          period_end = period_end, type = type, gen_type = gen_type,
          process_type = if (type == "wind_solar") process_type
        )
      )
  },
  description = paste(
    "Get real electricity generation data by fuel type or technology for a",
    "European bidding zone. Use for any request about actual generation,",
    "power output by fuel type, fuel mix, renewable generation, solar output,",
    "wind power output, generation breakdown, or electricity production by",
    "technology (solar, wind, nuclear, hydro, gas, coal, biomass, etc.).",
    "Returns actual ENTSO-E data - do NOT generate synthetic generation",
    "values. Max 1-year API limit. type: 'actual' (16.1.B&C per production",
    "type, default), 'wind_solar' (14.1.D wind and solar forecast; see",
    "process_type), 'day_ahead' (14.1.C aggregate",
    "forecast), 'per_unit' (16.1.A per unit; one API request per day, sent",
    "in parallel, so keep ranges short), 'storage' (16.1.D hydro",
    "reservoir filling rate). gen_type: optional ENTSO-E production type code",
    "used with 'actual'/'per_unit', e.g. 'B01' Biomass, 'B16' Solar.",
    "NOTE: 'actual' can hold consumption, too, e.g. of pumped storage, as a",
    "separate series of the same production type: in those rows",
    "ts_in_bidding_zone_domain_name is NULL and",
    "ts_out_bidding_zone_domain_name is set. For generation, filter WHERE",
    "ts_in_bidding_zone_domain_name IS NOT NULL."
  ),
  arguments = list(
    eic  = type_string("EIC code of the bidding zone or control area."),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(description = period_end_desc),
    type = type_string(
      description = paste(
        "Generation series: 'actual' (default), 'wind_solar', 'day_ahead',",
        "'per_unit', 'storage'."
      ),
      required = FALSE
    ),
    gen_type = type_string(
      description = paste(
        "Optional ENTSO-E production type code, e.g. 'B01' Biomass, 'B16'",
        "Solar. Used with 'actual' and 'per_unit'."
      ),
      required = FALSE
    ),
    process_type = type_string(
      description = paste(
        "Only with 'wind_solar': 'A01' day-ahead forecast (default), 'A40'",
        "intraday forecast, 'A18' current (latest intraday) forecast."
      ),
      required = FALSE
    )
  )
)


tool_gen_capacity <- tool(
  name = "gen_capacity",
  fun = \(eic, year, per_unit = FALSE, psr_type = NULL) {
    fn <- if (isTRUE(per_unit)) {
      gen_installed_capacity_per_pu
    } else {
      gen_installed_capacity_per_pt
    }
    fn(
      eic = eic,
      year = as.integer(year),
      psr_type = psr_type,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = if (isTRUE(per_unit)) "gen_capacity_pu" else "gen_capacity_pt",
        args_list = list(
          eic = eic, year = year, per_unit = per_unit, psr_type = psr_type
        )
      )
  },
  description = paste(
    "Get real installed generation capacity (MW) for a European bidding zone.",
    "Use for any request about installed capacity, nameplate capacity,",
    "generation fleet, renewable capacity, nuclear capacity, or power plant",
    "capacity by technology type.",
    "Returns actual ENTSO-E data - do NOT generate synthetic capacity values.",
    "per_unit=FALSE (default): aggregate by production type (14.1.A).",
    "per_unit=TRUE: individual production unit level (14.1.B, more granular)."
  ),
  arguments = list(
    eic = type_string("EIC code of the bidding zone."),
    year = type_integer("Year as integer, e.g. 2024."),
    per_unit = type_boolean(
      description = paste(
        "FALSE (default) = per production type (14.1.A). TRUE = per",
        "production unit (14.1.B)."
      ),
      required = FALSE
    ),
    psr_type = type_string(
      description = "Optional PSR type code, e.g. 'B16' for Solar PV.",
      required = FALSE
    )
  )
)


# ============================================================
# Market Tools
# ============================================================

tool_energy_prices <- tool(
  name = "energy_prices",
  fun = \(eic, period_start, period_end, contract_type = "A01") {
    energy_prices(
      eic = eic,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      contract_type = contract_type,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "energy_prices",
        args_list = list(
          eic = eic, period_start = period_start,
          period_end = period_end, contract_type = contract_type
        )
      )
  },
  description = paste(
    "Get real electricity market prices for European bidding zones such as",
    "Germany (DE-LU), Austria (AT), Hungary (HU), France (FR), Italy (IT),",
    "Czech Republic (CZ), Romania (RO), etc. Use for any request about power",
    "prices, spot prices, day-ahead prices, SDAC prices, EPEX prices,",
    "EUR/MWh electricity prices, or ENTSO-E market price data.",
    "Returns actual ENTSO-E data - do NOT generate synthetic prices when this",
    "tool is available.",
    "Technical: day-ahead or intraday market clearing prices (12.1.D). Max",
    "1-year API limit.",
    "contract_type: 'A01' = Day ahead (default), 'A07' = Intraday.",
    "Use area_eic() to find the EIC code.",
    "NOTE: ENTSO-E often publishes several TimeSeries per price document,",
    "stacked in the cached table. Column",
    "ts_classification_sequence_position tells them apart: 1 = the SDAC",
    "day-ahead price, 2 = a second price series. Filter on it before",
    "computing statistics (e.g. WHERE ts_classification_sequence_position =",
    "1), or ask the user which series they meant. Filter on ts_mrid only",
    "when the envelope WARNING lists it: ENTSO-E numbers it per document,",
    "so it usually changes from day to day."
  ),
  arguments = list(
    eic = type_string(description = "EIC code of the bidding zone."),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    contract_type = type_string(
      description = paste(
        "Contract type: 'A01' for Day ahead (default), 'A07' for Intraday."
      ),
      required = FALSE
    )
  )
)


tool_intraday_prices <- tool(
  name = "intraday_prices",
  fun = \(eic, period_start, period_end) {
    intraday_prices(
      eic = eic,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "intraday_prices",
        args_list = list(
          eic = eic, period_start = period_start, period_end = period_end
        )
      )
  },
  description = paste(
    "Get real continuous intraday electricity prices (XBID, ID prices) for a",
    "European bidding zone. Use for any request about intraday market prices,",
    "continuous trading prices, or ID auction results.",
    "Returns actual ENTSO-E data - do NOT generate synthetic prices.",
    "Specialised wrapper around the intraday contract type. Max 1-year API",
    "limit.",
    "NOTE: ENTSO-E can publish several TimeSeries per price document,",
    "stacked in the cached table. When the envelope WARNING lists columns",
    "such as ts_classification_sequence_position, filter on them before",
    "computing statistics (e.g. WHERE",
    "ts_classification_sequence_position = 1), or ask the user which series",
    "they meant."
  ),
  arguments = list(
    eic = type_string(description = "EIC code of the bidding zone."),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    )
  )
)


tool_net_transfer_capacities <- tool(
  name = "net_transfer_capacities",
  fun = \(eic_in, eic_out, period_start, period_end, contract_type = "A02") {
    net_transfer_capacities(
      eic_in = eic_in,
      eic_out = eic_out,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      contract_type = contract_type,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "ntc",
        args_list = list(
          eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end,
          contract_type = contract_type
        )
      )
  },
  description = paste(
    "Get real Net Transfer Capacities (NTC) between two European bidding",
    "zones. Use for any request about interconnection capacity, cross-border",
    "transfer capacity, or import/export capacity between countries.",
    "Returns actual ENTSO-E data - do NOT generate synthetic capacity values.",
    "Technical: NTC between two bidding zones (11.1).",
    "contract_type: 'A02' = Week ahead (default), 'A03' = Month ahead,",
    "'A04' = Year ahead.",
    "For the day-ahead NTC use forecasted_transfer_capacities.",
    "Use area_eic() to find EIC codes for both zones."
  ),
  arguments = list(
    eic_in = type_string(
      description = "EIC code of the importing bidding zone."
    ),
    eic_out = type_string(
      description = "EIC code of the exporting bidding zone."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    contract_type = type_string(
      description = paste(
        "Contract type: 'A02' Week ahead (default), 'A03' Month ahead,",
        "'A04' Year ahead."
      ),
      required = FALSE
    )
  )
)


tool_day_ahead_commercial_sched <- tool(  # nolint: object_length_linter
  name = "day_ahead_commercial_sched",
  fun = \(eic_in, eic_out, period_start, period_end) {
    day_ahead_commercial_sched(
      eic_in = eic_in,
      eic_out = eic_out,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "da_commercial_sched",
        args_list = list(
          eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end
        )
      )
  },
  description = paste(
    "Get real day-ahead commercial schedules (nominations) between two",
    "European bidding zones. Use for requests about DACF schedules,",
    "commercial nominations, or scheduled cross-border exchanges.",
    "Returns actual ENTSO-E data - do NOT generate synthetic schedule values.",
    "Technical: day-ahead commercial schedules (12.1.F).",
    "Max 1-year API limit. Use area_eic() to find EIC codes."
  ),
  arguments = list(
    eic_in = type_string(
      description = "EIC code of the importing bidding zone."
    ),
    eic_out = type_string(
      description = "EIC code of the exporting bidding zone."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    )
  )
)


tool_explicit_offered_transfer_capacities <- tool( # nolint: object_length_linter
  name = "explicit_offered_transfer_capacities",
  fun = \(eic_in, eic_out, period_start, period_end, contract_type = "A01") {
    explicit_offered_transfer_capacities(
      eic_in = eic_in,
      eic_out = eic_out,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      contract_type = contract_type,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "explicit_offered_tc",
        args_list = list(
          eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end,
          contract_type = contract_type
        )
      )
  },
  description = paste(
    "Get real explicit offered transfer capacities from long-term capacity",
    "auctions (annual, monthly) between two European bidding zones. Use for",
    "requests about explicit capacity auctions, long-term transmission rights,",
    "or offered ATC from auctions.",
    "Returns actual ENTSO-E data - do NOT generate synthetic capacity values.",
    "Technical: explicit offered transfer capacities (11.1).",
    "contract_type: 'A01' = Day ahead (default)."
  ),
  arguments = list(
    eic_in = type_string(
      description = "EIC code of the importing bidding zone."
    ),
    eic_out = type_string(
      description = "EIC code of the exporting bidding zone."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    contract_type = type_string(
      description = "Contract type, default 'A01' (Day ahead).",
      required = FALSE
    )
  )
)


tool_flow_based_allocations <- tool(
  name = "flow_based_allocations",
  fun = \(eic, period_start, period_end, process_type = "A43") {
    flow_based_allocations(
      eic = eic,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      process_type = process_type,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "flow_based",
        args_list = list(
          eic = eic, period_start = period_start,
          period_end = period_end, process_type = process_type
        )
      )
  },
  description = paste(
    "Get real flow-based market coupling (FBMC) allocation results for the",
    "CWE or Core region. Use for requests about flow-based allocations, FB MC",
    "results, Core region capacity, or CWE flow-based data.",
    "Returns actual ENTSO-E data - do NOT generate synthetic allocation",
    "values. Technical: flow-based allocations (11.1.B) for the CWE/Core",
    "region.",
    "process_type: 'A43' = Day ahead (default), 'A44' = Intraday,",
    "'A32' = Month ahead, 'A33' = Year ahead."
  ),
  arguments = list(
    eic = type_string(
      description = "EIC code of the bidding zone (CWE/Core region)."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    process_type = type_string(
      description = paste(
        "Process type: 'A43' Day ahead (default), 'A44' Intraday,",
        "'A32' Month ahead, 'A33' Year ahead."
      ),
      required = FALSE
    )
  )
)


tool_congestion_income <- tool(
  name = "congestion_income",
  fun = \(eic, period_start, period_end, contract_type = "A01") {
    congestion_income(
      eic = eic,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      contract_type = contract_type,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "congestion_income",
        args_list = list(
          eic = eic, period_start = period_start,
          period_end = period_end, contract_type = contract_type
        )
      )
  },
  description = paste(
    "Get real congestion income (congestion rent) for a bidding zone border.",
    "Use for requests about congestion revenue, auctioning income, or",
    "transmission congestion rent.",
    "Returns actual ENTSO-E data - do NOT generate synthetic values.",
    "Technical: congestion income (12.1.E).",
    "contract_type: 'A01' = Day ahead (default)."
  ),
  arguments = list(
    eic = type_string(description = "EIC code of the bidding zone."),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    contract_type = type_string(
      description = "Contract type, default 'A01' (Day ahead).",
      required = FALSE
    )
  )
)


# ============================================================
# Congestion Management Tools
# ============================================================

tool_congestion_management <- tool(
  name = "congestion_management",
  fun = \(
    eic = NULL, period_start, period_end, type = "redispatching_internal",
    eic_in = NULL, eic_out = NULL, event_nature = NULL
  ) {
    ps <- parse_date(period_start)
    pe <- parse_date(period_end)
    switch(
      type,
      redispatching_internal = redispatching_internal(
        eic, ps, pe, tidy_output = TRUE
      ),
      redispatching_cross_border = redispatching_cross_border(
        eic_in, eic_out, ps, pe, tidy_output = TRUE
      ),
      countertrading = countertrading(
        eic_in, eic_out, ps, pe, tidy_output = TRUE
      ),
      costs = costs_of_congestion_management(
        eic, ps, pe, event_nature = event_nature, tidy_output = TRUE
      ),
      stop(
        "Unknown type '", type, "'. Use: redispatching_internal,",
        " redispatching_cross_border, countertrading, costs"
      )
    ) |>
      safe_to_cache(
        prefix = paste0("congestion_", type),
        args_list = list(
          eic = eic, eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end,
          type = type, event_nature = event_nature
        )
      )
  },
  description = paste(
    "Get real congestion management data: remedial actions a TSO took to",
    "relieve congested grid lines. Use for requests about redispatching",
    "(redispatch volumes, up/down regulation of generation or load),",
    "countertrading, or the costs of congestion management / redispatch.",
    "Returns actual ENTSO-E data - do NOT generate synthetic values.",
    "type: 'redispatching_internal' (13.1.A internal, default; needs eic of a",
    "control area, MWh per 15-min point with ts_flow_direction_def UP/DOWN,",
    "ts_mkt_psr_type_def Generation/Load and ts_reason_text),",
    "'redispatching_cross_border' (13.1.A cross-border; needs eic_in and",
    "eic_out, the direction matters - try both), 'countertrading' (13.1.B;",
    "needs eic_in and eic_out, MW in ts_point_quantity), 'costs' (13.1.C",
    "monthly amounts in ts_point_congestion_cost_price_amount, currency in",
    "ts_currency_unit_name (EUR, HUF, ...), one series per",
    "ts_business_type_def: 'System Operator redispatching', 'Counter trade',",
    "'Congestion costs' (the total of the other two, do not add it to",
    "them); needs eic; ranges up to 1 year are fine).",
    "ENTSO-E refuses a redispatching request with more than 100 series: ask",
    "for a shorter range then. A result with reason_code 999 means ENTSO-E",
    "has no data for that area/border and period."
  ),
  arguments = list(
    eic = type_string(
      description = paste(
        "EIC code of the control area, e.g. '10YDE-EON------1' for TenneT DE",
        "or '10YNL----------L' for the Netherlands. Used with",
        "'redispatching_internal' and 'costs'."
      ),
      required = FALSE
    ),
    period_start = type_string(
      description = paste(
        "Start date YYYY-MM-DD (CET). A few days for redispatching (at most",
        "100 series per request), months to a year for 'costs'."
      )
    ),
    period_end = type_string(description = period_end_desc),
    type = type_string(
      description = paste(
        "Series: 'redispatching_internal' (default),",
        "'redispatching_cross_border', 'countertrading', 'costs'."
      ),
      required = FALSE
    ),
    eic_in = type_string(
      description = paste(
        "EIC code of the in area. Used with 'redispatching_cross_border' and",
        "'countertrading'."
      ),
      required = FALSE
    ),
    eic_out = type_string(
      description = paste(
        "EIC code of the out area. Used with 'redispatching_cross_border' and",
        "'countertrading'."
      ),
      required = FALSE
    ),
    event_nature = type_string(
      description = paste(
        "Only with 'costs': 'A46' System Operator redispatching, 'B03'",
        "Counter trade, 'B04' Congestion costs. Omit for all of them."
      ),
      required = FALSE
    )
  )
)


tool_allocated_transfer_capacities_3rd_countries <- tool(  # nolint: object_length_linter
  name = "allocated_transfer_capacities_3rd_countries",
  fun = \(eic_in, eic_out, period_start, period_end, contract_type = "A01",
          auction_category = "A04") {
    allocated_transfer_capacities_3rd_countries(
      eic_in = eic_in,
      eic_out = eic_out,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      contract_type = contract_type,
      auction_category = auction_category,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "allocated_tc_3rd",
        args_list = list(
          eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end,
          contract_type = contract_type, auction_category = auction_category
        )
      )
  },
  description = paste(
    "Get real allocated transfer capacities on borders with third countries",
    "(non-EU: Ukraine, Serbia, Norway, Switzerland, etc.). Use for requests",
    "about third-country capacity auctions or non-EU interconnection capacity.",
    "Returns actual ENTSO-E data - do NOT generate synthetic capacity values.",
    "Technical: allocated transfer capacities for third-country borders",
    "(12.1.H).",
    "auction_category: 'A01' Base, 'A02' Peak, 'A03' Off peak, 'A04' Hourly",
    "(default)."
  ),
  arguments = list(
    eic_in = type_string(
      description = "EIC code of the importing bidding zone."
    ),
    eic_out = type_string(
      description = "EIC code of the exporting bidding zone."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    contract_type = type_string(
      description = "Contract type, default 'A01' (Day ahead).",
      required = FALSE
    ),
    auction_category = type_string(
      description = paste(
        "Auction category: 'A01' Base, 'A02' Peak, 'A03' Off peak,",
        "'A04' Hourly (default)."
      ),
      required = FALSE
    )
  )
)


# Nominated capacity: the intraday series equals the total commercial schedule
# and the daily one the day-ahead schedule at every point of three borders
# (November 2026), hence the "never add them up" in the description. A later
# series can be lower than an earlier one: schedules are also reduced.
tool_border_capacity <- tool(
  name = "border_capacity",
  fun = \(
    eic_in, eic_out, period_start, period_end, type = "implicit_offered",
    contract_type = "A01"
  ) {
    ps <- parse_date(period_start)
    pe <- parse_date(period_end)
    switch(
      type,
      implicit_offered = implicit_offered_transfer_capacities(
        eic_in = eic_in, eic_out = eic_out, period_start = ps, period_end = pe,
        contract_type = contract_type, tidy_output = TRUE
      ),
      continuous_offered = continuous_offered_transfer_capacities(
        eic_in = eic_in, eic_out = eic_out, period_start = ps, period_end = pe,
        tidy_output = TRUE
      ),
      allocated = already_allocated_total_capacity(
        eic_in = eic_in, eic_out = eic_out, period_start = ps, period_end = pe,
        contract_type = contract_type, tidy_output = TRUE
      ),
      nominated = total_nominated_capacity(
        eic_in = eic_in, eic_out = eic_out, period_start = ps, period_end = pe,
        tidy_output = TRUE
      ),
      auction_revenue = auction_revenue(
        eic_in = eic_in, eic_out = eic_out, period_start = ps, period_end = pe,
        contract_type = contract_type, tidy_output = TRUE
      ),
      dc_link_limits = intraday_cross_border_transfer_limits(
        eic_in = eic_in, eic_out = eic_out, period_start = ps, period_end = pe,
        tidy_output = TRUE
      ),
      stop(
        "Unknown type '", type, "'. Use: implicit_offered,",
        " continuous_offered, allocated, nominated, auction_revenue,",
        " dc_link_limits"
      )
    ) |>
      safe_to_cache(
        prefix = paste0("border_capacity_", type),
        args_list = list(
          eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end,
          type = type, contract_type = contract_type
        )
      )
  },
  description = paste(
    "Get real capacity data of one border and direction: what was offered,",
    "allocated and nominated, the revenue of explicit auctions, and the limits",
    "of DC links. Use for requests about capacity offered to market coupling",
    "(implicit auctions) or to continuous intraday trading, already allocated",
    "capacity (AAC), nominated capacity, auction revenue, or DC",
    "interconnector limits. For the NTC use forecasted_transfer_capacities or",
    "net_transfer_capacities; for the capacity offered in explicit auctions",
    "use explicit_offered_transfer_capacities.",
    "Returns actual ENTSO-E data - do NOT generate synthetic values.",
    "type: 'implicit_offered' (11.1, default; contract_type 'A01' day ahead or",
    "'A07' intraday, which holds up to three auctions, told apart by",
    "ts_classification_sequence_position), 'continuous_offered' (11.1,",
    "intraday), 'allocated' (12.1.C; one contract_type per call), 'nominated'",
    "(12.1.B; one series per market_agreement_type_def, each the state after",
    "that stage: the intraday series equals the total commercial schedule, the",
    "daily one the day-ahead schedule, so never add them up),",
    "'auction_revenue' (12.1.A; one contract_type per call; the",
    "amount in ts_point_price_amount is per point, also for monthly and yearly",
    "contracts, so SUM it for the total), 'dc_link_limits' (11.3, intraday;",
    "only some DC links have data; for France - Great Britain the British side",
    "is '11Y0-0000-0265-K', not the bidding zone of GB). Values are MW, except",
    "the revenue.",
    "The direction matters: swap eic_in and eic_out for the other one."
  ),
  arguments = list(
    eic_in = type_string(
      description = "EIC code of the importing bidding zone or control area."
    ),
    eic_out = type_string(
      description = "EIC code of the exporting bidding zone or control area."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(description = period_end_desc),
    type = type_string(
      description = paste(
        "Series: 'implicit_offered' (default), 'continuous_offered',",
        "'allocated', 'nominated', 'auction_revenue', 'dc_link_limits'."
      ),
      required = FALSE
    ),
    contract_type = type_string(
      description = paste(
        "Used with 'implicit_offered' ('A01' day ahead or 'A07' intraday),",
        "'allocated' and 'auction_revenue' ('A01' Daily, 'A02' Weekly, 'A03'",
        "Monthly, 'A04' Yearly, 'A06' Long term, 'A07' Intraday, 'A08'",
        "Quarterly). Default 'A01'."
      ),
      required = FALSE
    )
  )
)


# ============================================================
# Transmission Tools
# ============================================================

tool_cross_border_physical_flows <- tool( # nolint: object_length_linter
  name = "cross_border_physical_flows",
  fun = \(eic_in, eic_out, period_start, period_end) {
    cross_border_physical_flows(
      eic_in = eic_in,
      eic_out = eic_out,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "cross_border_flows",
        args_list = list(
          eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end
        )
      )
  },
  description = paste(
    "Get real physical electricity flows between two European bidding zones.",
    "Use for any request about actual cross-border flows, measured",
    "imports/exports, physical interconnection flows, or electricity transfer",
    "between countries.",
    "Returns actual ENTSO-E data - do NOT generate synthetic flow values.",
    "Technical: physical cross-border flows (12.1.G).",
    "Max 1-year API limit. Use area_eic() to find EIC codes."
  ),
  arguments = list(
    eic_in = type_string(
      description = "EIC code of the importing bidding zone."
    ),
    eic_out = type_string(
      description = "EIC code of the exporting bidding zone."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    )
  )
)


tool_total_commercial_sched <- tool(
  name = "total_commercial_sched",
  fun = \(eic_in, eic_out, period_start, period_end) {
    total_commercial_sched(
      eic_in = eic_in,
      eic_out = eic_out,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "total_commercial_sched",
        args_list = list(
          eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end
        )
      )
  },
  description = paste(
    "Get real total commercial schedules between two European bidding zones.",
    "Use for requests about total scheduled exchanges, net commercial",
    "nominations, or aggregated cross-border schedules.",
    "Returns actual ENTSO-E data - do NOT generate synthetic schedule values.",
    "Technical: total commercial schedules (12.1.F).",
    "Max 1-year API limit."
  ),
  arguments = list(
    eic_in = type_string(
      description = "EIC code of the importing bidding zone."
    ),
    eic_out = type_string(
      description = "EIC code of the exporting bidding zone."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    )
  )
)


tool_net_positions <- tool(
  name = "net_positions",
  fun = \(eic, period_start, period_end, contract_type = "A01") {
    net_positions(
      eic = eic,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      contract_type = contract_type,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "net_positions",
        args_list = list(
          eic = eic, period_start = period_start,
          period_end = period_end, contract_type = contract_type
        )
      )
  },
  description = paste(
    "Get real net positions (net export/import balance) for a European bidding",
    "zone. Use for requests about net export position, net import position,",
    "bidding zone balance, or export surplus/import deficit.",
    "Returns actual ENTSO-E data - do NOT generate synthetic position values.",
    "Technical: net positions (12.1.E). Max 1-year API limit. contract_type:",
    "'A01' = Day ahead (default), 'A07' = Intraday."
  ),
  arguments = list(
    eic = type_string(description = "EIC code of the bidding zone."),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    contract_type = type_string(
      description = "Contract type: 'A01' Day ahead (default), 'A07' Intraday.",
      required = FALSE
    )
  )
)


tool_forecasted_transfer_capacities <- tool( # nolint: object_length_linter
  name = "forecasted_transfer_capacities",
  fun = \(eic_in, eic_out, period_start, period_end,
          market_agreement_type = "A01") {
    forecasted_transfer_capacities(
      eic_in = eic_in,
      eic_out = eic_out,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      market_agreement_type = market_agreement_type,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "forecasted_tc",
        args_list = list(
          eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end,
          market_agreement_type = market_agreement_type
        )
      )
  },
  description = paste(
    "Get real forecasted transfer capacities (ATC - Available Transfer",
    "Capacity) between two European bidding zones. Use for requests about",
    "ATC, forecasted interconnection capacity, or available cross-border",
    "transmission capacity.",
    "Returns actual ENTSO-E data - do NOT generate synthetic capacity values.",
    "Technical: forecasted transfer capacities (11.1).",
    "market_agreement_type: 'A01' = Day ahead (default), 'A02' = Week ahead,",
    "'A03' = Month ahead, 'A04' = Year ahead."
  ),
  arguments = list(
    eic_in = type_string(
      description = "EIC code of the importing bidding zone."
    ),
    eic_out = type_string(
      description = "EIC code of the exporting bidding zone."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    market_agreement_type = type_string(
      description = paste(
        "Market agreement type: 'A01' Day ahead (default), 'A02' Week ahead,",
        "'A03' Month ahead, 'A04' Year ahead."
      ),
      required = FALSE
    )
  )
)


# ============================================================
# Outages Tools
# ============================================================

tool_outages_gen_units <- tool(
  name = "outages_gen_units",
  fun = \(eic, period_start, period_end, doc_status = NULL,
          event_nature = NULL) {
    outages_gen_units(
      eic = eic,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      doc_status = doc_status,
      event_nature = event_nature,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "outages_gen",
        args_list = list(
          eic = eic, period_start = period_start,
          period_end = period_end,
          doc_status = doc_status, event_nature = event_nature
        )
      )
  },
  description = paste(
    "Get real generation unit unavailability reports from the ENTSO-E",
    "Transparency Platform. Use for requests about forced outages, planned",
    "maintenance of generation units, nuclear outages, REMIT reports,",
    "unavailability of power plants, or generation unit outage data.",
    "Returns actual ENTSO-E data - do NOT generate synthetic outage records.",
    "Technical: unavailability of generation units (15.1.A&B).",
    "Max 1-year API limit.",
    outage_status_desc,
    "event_nature: 'A53' planned, 'A54' unplanned (omitted = both)."
  ),
  arguments = list(
    eic = type_string(
      description = "EIC code of the bidding zone or control area."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    doc_status = type_string(
      description = paste(
        "Document status filter: 'A05' active, 'A09' cancelled, 'A13'",
        "withdrawn."
      ),
      required = FALSE
    ),
    event_nature = type_string(
      description = paste(
        "Event nature: 'A53' planned maintenance, 'A54' unplanned outage."
      ),
      required = FALSE
    )
  )
)


tool_outages_prod_units <- tool(
  name = "outages_prod_units",
  fun = \(eic, period_start, period_end, doc_status = NULL,
          event_nature = NULL) {
    outages_prod_units(
      eic = eic,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      doc_status = doc_status,
      event_nature = event_nature,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "outages_prod",
        args_list = list(
          eic = eic, period_start = period_start,
          period_end = period_end,
          doc_status = doc_status, event_nature = event_nature
        )
      )
  },
  description = paste(
    "Get real production unit unavailability reports (REMIT notifications)",
    "from the ENTSO-E Transparency Platform. Use for requests about forced",
    "outages or planned maintenance of individual production units.",
    "Returns actual ENTSO-E data - do NOT generate synthetic outage records.",
    "Technical: unavailability of production units (15.1.C&D).",
    "Max 1-year API limit.",
    outage_status_desc,
    "event_nature: 'A53' planned, 'A54' unplanned (omitted = both)."
  ),
  arguments = list(
    eic = type_string(
      description = "EIC code of the bidding zone or control area."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    doc_status = type_string(
      description = paste(
        "Document status filter: 'A05' active, 'A09' cancelled, 'A13'",
        "withdrawn."
      ),
      required = FALSE
    ),
    event_nature = type_string(
      description = paste(
        "Event nature: 'A53' planned maintenance, 'A54' unplanned outage."
      ),
      required = FALSE
    )
  )
)


tool_outages_transmission_grid <- tool(
  name = "outages_transmission_grid",
  fun = \(eic_in, eic_out, period_start, period_end, doc_status = NULL,
          event_nature = NULL) {
    outages_transmission_grid(
      eic_in = eic_in,
      eic_out = eic_out,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      doc_status = doc_status,
      event_nature = event_nature,
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "outages_grid",
        args_list = list(
          eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end,
          doc_status = doc_status, event_nature = event_nature
        )
      )
  },
  description = paste(
    "Get real transmission grid unavailability reports on a specific border.",
    "Use for requests about grid outages, line outages, transmission",
    "maintenance, interconnection outages, or REMIT grid reports.",
    "Returns actual ENTSO-E data - do NOT generate synthetic outage records.",
    "Technical: unavailability in the transmission grid (10.1.A&B) on a",
    "border. Max 1-year API limit. Requires both eic_in and eic_out for the",
    "affected border.",
    outage_status_desc,
    "event_nature: 'A53' planned, 'A54' unplanned (omitted = both)."
  ),
  arguments = list(
    eic_in = type_string(
      description = "EIC code of the importing side of the affected border."
    ),
    eic_out = type_string(
      description = "EIC code of the exporting side of the affected border."
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(
      description = period_end_desc
    ),
    doc_status = type_string(
      description = paste(
        "Document status filter: 'A05' active, 'A09' cancelled, 'A13'",
        "withdrawn."
      ),
      required = FALSE
    ),
    event_nature = type_string(
      description = paste(
        "Event nature: 'A53' planned maintenance, 'A54' unplanned outage."
      ),
      required = FALSE
    )
  )
)


# ============================================================
# Balancing Tools
# ============================================================

tool_imbalance_prices <- tool(
  name = "imbalance_prices",
  fun = \(eic, period_start, period_end) {
    imbalance_prices(
      eic = eic,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "imbalance_prices",
        args_list = list(
          eic = eic, period_start = period_start, period_end = period_end
        )
      )
  },
  description = paste(
    "Get real imbalance settlement prices for a European scheduling area.",
    "Use for requests about balancing prices, system price, imbalance",
    "settlement price, BRP settlement price, or balancing energy cost.",
    "Returns actual ENTSO-E data - do NOT generate synthetic price values.",
    "Technical: imbalance prices (17.1.G). Max 1-year API limit. Use",
    "area_eic() to find the EIC code."
  ),
  arguments = list(
    eic = type_string(description = "EIC code of the scheduling/control area."),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(description = period_end_desc)
  )
)


tool_imbalance_volumes <- tool(
  name = "imbalance_volumes",
  fun = \(eic, period_start, period_end) {
    imbalance_volumes(
      eic = eic,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "imbalance_volumes",
        args_list = list(
          eic = eic, period_start = period_start, period_end = period_end
        )
      )
  },
  description = paste(
    "Get real imbalance volumes for a European scheduling area. Use for",
    "requests about system imbalance, total balancing volumes, TSO activation",
    "volumes, or balancing energy volumes.",
    "Returns actual ENTSO-E data - do NOT generate synthetic volume values.",
    "Technical: imbalance volumes (17.1.H). Max 1-year API limit."
  ),
  arguments = list(
    eic = type_string(description = "EIC code of the scheduling/control area."),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(description = period_end_desc)
  )
)


tool_contracted_reserves <- tool(
  name = "contracted_reserves",
  fun = \(
    eic, market_agreement_type, period_start, period_end, process_type = NULL
  ) {
    contracted_reserves(
      eic = eic,
      market_agreement_type = market_agreement_type,
      process_type = process_type,
      period_start = parse_date(ts = period_start),
      period_end = parse_date(ts = period_end),
      tidy_output = TRUE
    ) |>
      safe_to_cache(
        prefix = "contracted_reserves",
        args_list = list(
          eic = eic,
          market_agreement_type = market_agreement_type,
          process_type = process_type,
          period_start = period_start, period_end = period_end
        )
      )
  },
  description = paste(
    "Get real contracted balancing reserve volumes for a European scheduling",
    "area. Use for requests about FCR (Frequency Containment Reserves),",
    "aFRR (automatic Frequency Restoration Reserves), mFRR (manual FRR),",
    "RR (Replacement Reserves), procured balancing capacity, or balancing",
    "reserve procurement results.",
    "Returns actual ENTSO-E data - do NOT generate synthetic reserve values.",
    "Technical: contracted balancing reserves (17.1.B&C). A contract that",
    "touches the period is returned as a whole, so rows can lie outside the",
    "requested days: filter on ts_point_dt_start_cet. market_agreement_type",
    "(required): 'A01' Daily, 'A02' Weekly, 'A03' Monthly, 'A04' Yearly, 'A06'",
    "Long-term, 'A13' Hourly. process_type (optional): 'A52' FCR, 'A51'",
    "aFRR, 'A47' mFRR, 'A46' RR."
  ),
  arguments = list(
    eic = type_string(
      description = "EIC code of the scheduling/control area."
    ),
    market_agreement_type = type_string(
      description = paste(
        "Required. Agreement type: 'A01' Daily, 'A02' Weekly, 'A03' Monthly,",
        "'A04' Yearly, 'A06' Long-term, 'A13' Hourly."
      )
    ),
    period_start = type_string(description = period_start_desc),
    period_end = type_string(description = period_end_desc),
    process_type = type_string(
      description = paste(
        "Optional reserve type: 'A52' FCR, 'A51' aFRR, 'A47' mFRR, 'A46' RR."
      ),
      required = FALSE
    )
  )
)


#' Default process type of the `balancing` tool's series that need one.
#'
#' The entsoeapi functions behind these series reject a `NULL` process type,
#' so the tool falls back to the most commonly published one.
#'
#' @noRd
.balancing_default_process <- c(
  procured_capacity = "A51",
  aggregated_bids = "A51",
  rr_frr_capacity = "A56",
  rr_frr_sharing = "A51",
  exchanged_volumes = "A51",
  border_volumes = "A63",
  border_capacity_limit = "A51"
)


tool_balancing <- tool(
  name = "balancing",
  fun = \(
    period_start, period_end, type = "procured_capacity", eic = NULL,
    eic_in = NULL, eic_out = NULL, process_type = NULL,
    market_agreement_type = NULL, business_type = NULL
  ) {
    ps <- parse_date(period_start)
    pe <- parse_date(period_end)
    if (is.null(process_type) && type %in% names(.balancing_default_process)) {
      process_type <- .balancing_default_process[[type]]
    }
    switch(
      type,
      activated_prices = activated_balancing_prices(
        eic = eic, business_type = business_type,
        period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      procured_capacity = procured_balancing_capacity(
        eic = eic, process_type = process_type,
        market_agreement_type = market_agreement_type,
        period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      current_state = current_balancing_state(
        eic = eic, period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      aggregated_bids = aggregated_balancing_energy_bids(
        eic = eic, process_type = process_type,
        period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      financial = financial_expenses_and_income(
        eic = eic, period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      fcr_total = fcr_total_capacity(
        eic = eic, period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      fcr_shares = shares_of_fcr_capacity(
        eic = eic, period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      rr_frr_capacity = rr_and_frr_actual_capacity(
        eic = eic, process_type = process_type,
        period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      rr_frr_sharing = sharing_of_rr_and_frr_capacity(
        eic = eic, process_type = process_type,
        eic_acquiring = eic_in, eic_connecting = eic_out,
        period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      bid_availability = changes_to_bid_availability(
        eic = eic,
        business_type = if (is.null(business_type)) "C46" else business_type,
        period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      netted_volumes = netted_volumes(
        eic = eic, period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      exchanged_volumes = exchanged_volumes(
        eic = eic, process_type = process_type,
        period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      border_volumes = netted_volumes_per_border(
        acquiring_eic = eic_in, connecting_eic = eic_out,
        process_type = process_type,
        period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      border_capacity_limit = balancing_border_cap_limit(
        eic_in = eic_in, eic_out = eic_out, process_type = process_type,
        period_start = ps, period_end = pe, tidy_output = TRUE
      ),
      stop(
        "Unknown type '", type, "'. Use: procured_capacity,",
        " activated_prices, current_state, aggregated_bids, financial,",
        " fcr_total, fcr_shares, rr_frr_capacity, rr_frr_sharing,",
        " bid_availability, netted_volumes, exchanged_volumes,",
        " border_volumes, border_capacity_limit"
      )
    ) |>
      safe_to_cache(
        prefix = paste0("balancing_", type),
        args_list = list(
          eic = eic, eic_in = eic_in, eic_out = eic_out,
          period_start = period_start, period_end = period_end,
          type = type, process_type = process_type,
          market_agreement_type = market_agreement_type,
          business_type = business_type
        )
      )
  },
  description = paste(
    "Get real balancing market data beyond imbalance prices/volumes and",
    "contracted reserves: activated balancing energy prices, procured",
    "balancing capacity and its price, area",
    "control error, aggregated balancing energy bids, TSO balancing expenses",
    "and income, FCR dimensioning, FRR/RR capacity, and imbalance netting /",
    "aFRR / mFRR cross-border exchange (PICASSO, MARI, IGCC) volumes.",
    "Returns actual ENTSO-E data - do NOT generate synthetic values.",
    "type (per area, needs eic): 'procured_capacity' (default; GL EB 12.3.F,",
    "MW in ts_point_quantity, price in procurement_price_amount;",
    "process_type 'A51' aFRR (default), 'A47' mFRR, 'A52' FCR; optional",
    "market_agreement_type), 'activated_prices' (17.1.F prices of activated",
    "balancing energy and aFRR cross-border marginal prices, in",
    "ts_point_activation_price_amount, UP/DOWN in ts_flow_direction_def;",
    "series differing only in ts_standard_market_product_type are separate",
    "products, filter on it; optional business_type, e.g. 'A96' aFRR, 'A97'",
    "mFRR), 'current_state' (12.3.A area control error",
    "per minute, at most 100 days), 'aggregated_bids' (12.3.E; MW in",
    "ts_point_quantity and ts_point_secondary_quantity; process_type",
    "'A51' aFRR (default), 'A47' mFRR, 'A46' RR, 'A60'/'A61' mFRR",
    "scheduled/direct, 'A67'/'A68' aFRR central/local), 'financial' (17.1.I",
    "monthly expenses and income in financial_price_amount, UP/DOWN in",
    "financial_price_direction_def; months to a year are fine), 'fcr_total'",
    "(SO GL 187.2; eic of a synchronous area, e.g. '10YEU-CONT-SYNC0'",
    "Continental Europe; yearly), 'fcr_shares' (187.2 share per LFC block,",
    "e.g. '10YCB-GERMANY--8'; yearly), 'rr_frr_capacity' (SO GL 188.4/189.3;",
    "process_type 'A56' FRR (default) or 'A46' RR), 'rr_frr_sharing' (SO GL",
    "190.1 RR/FRR capacity shared within a synchronous area; eic of the",
    "area, optional eic_in acquiring and eic_out connecting area;",
    "process_type 'A51' aFRR (default), 'A47' mFRR, 'A46' RR; rarely",
    "published), 'bid_availability' (IF mFRR 9.9, aFRR 9.6/9.8 changes to",
    "bid availability; business_type 'C46' dynamic stability limit",
    "(default), 'C40' conditional bid, 'C41' thermal, 'C42' frequency,",
    "'C43' voltage, 'C44' current, 'C45' short-circuit current limit;",
    "rarely published), 'netted_volumes' (IF",
    "3.10 imbalance netting, at most 1 day), 'exchanged_volumes' (IF",
    "3.16/3.17; process_type 'A51' aFRR (default), 'A60'/'A61' mFRR; at most",
    "1 day, very fine-grained: tens of thousands of rows per day). In both",
    "volume types, rows where the queried eic is in ts_connecting_domain_mrid",
    "are exports, in ts_acquiring_domain_mrid imports.",
    "type (per border, needs eic_in and eic_out): 'border_volumes' (IF",
    "3.10/3.16/3.17 volumes from eic_out (connecting) to eic_in (acquiring);",
    "process_type 'A63' imbalance netting (default), 'A51' aFRR, 'A60'/'A61'",
    "mFRR; at most 1 day), 'border_capacity_limit' (IF 4.3/4.4 limits on a",
    "border between LFC or scheduling areas; process_type 'A51' aFRR",
    "(default), 'A47' mFRR, 'A63' imbalance netting).",
    "'procured_capacity' returns a contract that touches the period as a",
    "whole, so rows can lie outside the requested days: filter on",
    "ts_point_dt_start_cet.",
    "Not every TSO publishes every series: a result with reason_code 999",
    "means ENTSO-E has no data for that area and period, so try a",
    "neighbouring area or another process_type."
  ),
  arguments = list(
    period_start = type_string(
      description = paste(
        "Start date YYYY-MM-DD (CET). Keep to 1 day for the volume types and",
        "1-7 days for 'procured_capacity', 'activated_prices',",
        "'current_state', 'aggregated_bids' and 'bid_availability'; use",
        "months to a year for 'financial', 'fcr_total', 'fcr_shares',",
        "'rr_frr_capacity' and 'rr_frr_sharing'."
      )
    ),
    period_end = type_string(description = period_end_desc),
    type = type_string(
      description = paste(
        "Series: 'procured_capacity' (default), 'activated_prices',",
        "'current_state', 'aggregated_bids', 'financial', 'fcr_total',",
        "'fcr_shares', 'rr_frr_capacity', 'rr_frr_sharing',",
        "'bid_availability', 'netted_volumes', 'exchanged_volumes',",
        "'border_volumes', 'border_capacity_limit'."
      ),
      required = FALSE
    ),
    eic = type_string(
      description = paste(
        "EIC code of the control area, LFC block or synchronous area, e.g.",
        "'10YCZ-CEPS-----N', '10YAT-APG------L'. Used with every type except",
        "'border_volumes' and 'border_capacity_limit'."
      ),
      required = FALSE
    ),
    eic_in = type_string(
      description = paste(
        "EIC code of the in / acquiring area. Used with 'border_volumes',",
        "'border_capacity_limit' and (optional) 'rr_frr_sharing'."
      ),
      required = FALSE
    ),
    eic_out = type_string(
      description = paste(
        "EIC code of the out / connecting area. Used with 'border_volumes',",
        "'border_capacity_limit' and (optional) 'rr_frr_sharing'."
      ),
      required = FALSE
    ),
    process_type = type_string(
      description = paste(
        "Reserve or process code; each type's default and allowed codes are",
        "listed in the tool description. Omit for the default."
      ),
      required = FALSE
    ),
    market_agreement_type = type_string(
      description = paste(
        "Only with 'procured_capacity': 'A01' Daily, 'A02' Weekly, 'A03'",
        "Monthly, 'A04' Yearly, 'A06' Long term, 'A07' Intraday, 'A13'",
        "Hourly. Omit for all of them."
      ),
      required = FALSE
    ),
    business_type = type_string(
      description = paste(
        "Only with 'activated_prices' (optional filter, e.g. 'A96' aFRR,",
        "'A97' mFRR) and 'bid_availability' (default 'C46'; codes in the",
        "tool description)."
      ),
      required = FALSE
    )
  )
)


# ============================================================
# Session DuckDB Tools
# ============================================================

tool_sql_query <- tool(
  name = "sql_query",
  fun = \(sql, max_rows = 100L) {
    db_query(sql = sql, max_rows = as.integer(max_rows))
  },
  description = paste(
    "Run a SQL query (DuckDB dialect) against tables cached in this session.",
    "Every time-series tool inserts its full result into the session DuckDB",
    "and returns a table name; use sql_query to aggregate, filter, or join",
    "those tables instead of re-fetching from the ENTSO-E API. Full SELECT",
    "/ WITH / CREATE TEMP / INSERT etc. are supported. Results are returned as",
    "CSV and capped at max_rows (default 100) - aggregate with GROUP BY to",
    "stay under the cap. For plotting raw points, pass max_rows explicitly",
    "(e.g. 800 for one month of hourly data, 3000 for 15-min data); avoid",
    "values above 5000 and prefer GROUP BY aggregation. Use list_tables() or",
    "describe_table() to discover available tables. The database is",
    "sandboxed: file and network access (read_csv, COPY TO, ATTACH,",
    "INSTALL) and SET are disabled, and memory is capped. DuckDB errors are",
    "returned as '# error: <message>' so you can read them and retry."
  ),
  arguments = list(
    sql = type_string(
      description = paste(
        "DuckDB SQL. Example: \"SELECT date_trunc('week',",
        "ts_point_dt_start_cet) AS wk, AVG(ts_point_quantity) FROM",
        "load_actual_a3f7d2 GROUP BY 1 ORDER BY 1\". ts_point_dt_start is",
        "UTC; ts_point_dt_start_cet is Central European local time."
      )
    ),
    max_rows = type_integer(
      description = paste(
        "Row cap on the returned CSV. Default 100 to encourage GROUP BY",
        "aggregation. Raise (up to ~5000) only when the LLM needs raw rows",
        "for plotting."
      ),
      required = FALSE
    )
  )
)


tool_list_tables <- tool(
  name = "list_tables",
  fun = \() db_list(),
  description = paste(
    "List every table cached in this session's DuckDB with row counts and",
    "column schemas. Returns CSV with columns: table_name, rows, columns",
    "(semicolon-separated). Use this before sql_query() to discover what's",
    "available without re-calling the ENTSO-E API."
  ),
  arguments = list()
)


tool_describe_table <- tool(
  name = "describe_table",
  fun = \(name, n_preview = 5L) {
    db_describe(name = name, n_preview = as.integer(n_preview))
  },
  description = paste(
    "Return schema + row count + N sample rows for one cached table. Same",
    "envelope shape as the data-fetching tools, so it's a quick way to refresh",
    "your memory of a table's columns and types before writing a sql_query()."
  ),
  arguments = list(
    name = type_string(
      description = paste(
        "Table name as returned by a data-fetching tool or list_tables()."
      )
    ),
    n_preview = type_integer(
      description = "Number of sample rows to include (default 5).",
      required = FALSE
    )
  )
)


tool_export_table <- tool(
  name = "export_table",
  fun = \(file_name, table = NULL, sql = NULL, format = "csv",
          overwrite = FALSE) {
    db_export(
      table = table,
      sql = sql,
      format = format,
      file_name = file_name,
      overwrite = isTRUE(overwrite)
    )
  },
  description = paste(
    "Save a cached table, or the result of a query on the cached tables, as",
    "a CSV or Parquet file in the user's export folder. Use it when the user",
    "wants the data itself (a file, a download, all rows, to open in Excel,",
    "Python or R) rather than an answer: the rows go to the file, and this",
    "tool returns only the file name, row and column counts and size, so",
    "large tables do not fill the context. Give either table (a name from a",
    "data tool or list_tables()) or sql (a DuckDB query, e.g. to filter",
    "columns or days first). Errors come back as '# error: <message>'; if",
    "export is not set up, pass the message on to the user."
  ),
  arguments = list(
    file_name = type_string(
      description = paste(
        "Plain file name, no folders: letters, digits, '.', '_', '-'.",
        "The extension of format is added when missing. Example:",
        "\"de_lu_day_ahead_2025\"."
      )
    ),
    table = type_string(
      description = "Cached table to export as a whole.",
      required = FALSE
    ),
    sql = type_string(
      description = paste(
        "DuckDB query whose result is exported, instead of table. Example:",
        "\"SELECT ts_point_dt_start_cet, ts_point_price_amount FROM",
        "energy_prices_<hash> WHERE ts_classification_sequence_position",
        "= 1 ORDER BY 1\"."
      ),
      required = FALSE
    ),
    format = type_string(
      description = paste(
        "\"csv\" (default; opens in any spreadsheet) or \"parquet\"",
        "(smaller and typed; for Python, R, DuckDB or Power BI)."
      ),
      required = FALSE
    ),
    overwrite = type_boolean(
      description = "Replace an existing file of that name (default false).",
      required = FALSE
    )
  )
)
