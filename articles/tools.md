# MCP tools

The server exposes **33 tools**. The time-series tools store their full
result in a session DuckDB table and return a short summary that points
at it. The LLM then uses `sql_query` to aggregate, filter or join. The
EIC lookup tools and `get_news` return CSV directly. All dates are
`YYYY-MM-DD`, interpreted in CET.

The descriptions below are exactly what the LLM reads when it decides
which tool to call and how.

## EIC lookup and news

### `area_eic`

Return Area Y EIC codes (bidding zones, control areas, member states,
etc.). Pass a query string to filter by country name, ISO code, or zone
name (case-insensitive). IMPORTANT: Always display the full table of
matches to the user and ask them to confirm which EIC code to use before
querying data - many countries have multiple bidding zones. When the
query resolves to MULTIPLE EICs (e.g. Germany has at least three: DE-LU
bidding zone ‘10Y1001A1001A82H’, DE control area, and the historical
DE-AT-LU zone), you MUST present every match with its
eic_type_function_list and ask the user which to use before calling any
downstream tool. Day-ahead and intraday PRICES are published per BIDDING
ZONE (BZN); LOAD is published per CONTROL AREA (CTA); CROSS-BORDER flows
and transfer capacities are published per BORDER. Pick the EIC whose
eic_type_function_list matches the domain you need. Trigger phrases:
‘EIC code for Germany’, ‘what zone is Austria’, ‘find the bidding zone
for France’, ‘look up EIC for HU’.

| Argument | Required | Description |
|----|----|----|
| `query` | no | Optional filter string, e.g. ‘Germany’, ‘DE’, ‘France’, ‘Bidding Zone’. Case-insensitive match against display name, long name, and country code. Two letters are taken as a country code: ‘DE’ finds DE_LU, but not ‘Border’. |

### `party_eic`

Return Party X EIC codes for market participants (TSOs, traders, etc.).
Pass a query string to filter by name or country code.

| Argument | Required | Description |
|----|----|----|
| `query` | no | Optional filter string, e.g. ‘Germany’, ‘TSO’, ‘DE’. Case-insensitive. |

### `all_approved_eic`

Return all approved EIC codes across all types (Area, Party, Tie-line,
Resource Object, Substation, etc.) in one table. Slower than area_eic()
alone. Pass a query string to filter results.

| Argument | Required | Description |
|----|----|----|
| `query` | no | Optional filter string, e.g. ‘Germany’, ‘DE’, ‘Tie-line’. Case-insensitive. |

### `resource_object_eic`

Return Resource Object W EIC codes - generation units and other
resources. Pass a query string to filter by plant name, country code, or
fuel type.

| Argument | Required | Description |
|----|----|----|
| `query` | no | Optional filter string, e.g. ‘wind’, ‘DE’, ‘nuclear’. Case-insensitive. |

### `get_news`

Fetch the latest news items from the ENTSO-E Transparency Platform RSS
feed. Useful for checking maintenance windows or data availability
issues.

| Argument | Required | Description                                     |
|----------|----------|-------------------------------------------------|
| `n`      | no       | Number of news items to return. Defaults to 10. |

## Load

### `load`

Get real electricity consumption / demand data for a European country or
bidding zone (e.g. Germany, Austria, Hungary, France). Use for any
request about total load, power demand, electricity consumption, MW load
profile, or actual/forecast demand. Returns actual ENTSO-E data - do NOT
generate synthetic load values. Max 1-year API limit. type: ‘actual’
(6.1.A, default), ‘day_ahead’ (6.1.B), ‘week_ahead’ (6.1.C),
‘month_ahead’ (6.1.D), ‘year_ahead’ (6.1.E), ‘margin’ (8.1 year-ahead
margin). Use area_eic() to find the EIC code.

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the bidding zone, e.g. ‘10Y1001A1001A83F’ for Germany. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `type` | no | Load series: ‘actual’ (default), ‘day_ahead’, ‘week_ahead’, ‘month_ahead’, ‘year_ahead’, ‘margin’. |

## Generation

### `gen_time_series`

Get real electricity generation data by fuel type or technology for a
European bidding zone. Use for any request about actual generation,
power output by fuel type, fuel mix, renewable generation, solar output,
wind power output, generation breakdown, or electricity production by
technology (solar, wind, nuclear, hydro, gas, coal, biomass, etc.).
Returns actual ENTSO-E data - do NOT generate synthetic generation
values. Max 1-year API limit. type: ‘actual’ (16.1.B&C per production
type, default), ‘wind_solar’ (14.1.D wind and solar forecast; see
process_type), ‘day_ahead’ (14.1.C aggregate forecast), ‘per_unit’
(16.1.A per unit; one API request per day, sent in parallel, so keep
ranges short), ‘storage’ (16.1.D hydro reservoir filling rate).
gen_type: optional ENTSO-E production type code used with
‘actual’/‘per_unit’, e.g. ‘B01’ Biomass, ‘B16’ Solar. NOTE: ‘actual’ can
hold consumption, too, e.g. of pumped storage, as a separate series of
the same production type: in those rows ts_in_bidding_zone_domain_name
is NULL and ts_out_bidding_zone_domain_name is set. For generation,
filter WHERE ts_in_bidding_zone_domain_name IS NOT NULL.

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the bidding zone or control area. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `type` | no | Generation series: ‘actual’ (default), ‘wind_solar’, ‘day_ahead’, ‘per_unit’, ‘storage’. |
| `gen_type` | no | Optional ENTSO-E production type code, e.g. ‘B01’ Biomass, ‘B16’ Solar. Used with ‘actual’ and ‘per_unit’. |
| `process_type` | no | Only with ‘wind_solar’: ‘A01’ day-ahead forecast (default), ‘A40’ intraday forecast, ‘A18’ current (latest intraday) forecast. |

### `gen_capacity`

Get real installed generation capacity (MW) for a European bidding zone.
Use for any request about installed capacity, nameplate capacity,
generation fleet, renewable capacity, nuclear capacity, or power plant
capacity by technology type. Returns actual ENTSO-E data - do NOT
generate synthetic capacity values. per_unit=FALSE (default): aggregate
by production type (14.1.A). per_unit=TRUE: individual production unit
level (14.1.B, more granular).

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the bidding zone. |
| `year` | yes | Year as integer, e.g. 2024. |
| `per_unit` | no | FALSE (default) = per production type (14.1.A). TRUE = per production unit (14.1.B). |
| `psr_type` | no | Optional PSR type code, e.g. ‘B16’ for Solar PV. |

## Market

### `energy_prices`

Get real electricity market prices for European bidding zones such as
Germany (DE-LU), Austria (AT), Hungary (HU), France (FR), Italy (IT),
Czech Republic (CZ), Romania (RO), etc. Use for any request about power
prices, spot prices, day-ahead prices, SDAC prices, EPEX prices, EUR/MWh
electricity prices, or ENTSO-E market price data. Returns actual ENTSO-E
data - do NOT generate synthetic prices when this tool is available.
Technical: day-ahead or intraday market clearing prices (12.1.D). Max
1-year API limit. contract_type: ‘A01’ = Day ahead (default), ‘A07’ =
Intraday. Use area_eic() to find the EIC code. NOTE: ENTSO-E often
publishes several TimeSeries per price document, stacked in the cached
table. Column ts_classification_sequence_position tells them apart: 1 =
the SDAC day-ahead price, 2 = a second price series. Filter on it before
computing statistics (e.g. WHERE ts_classification_sequence_position =
1), or ask the user which series they meant. Filter on ts_mrid only when
the envelope WARNING lists it: ENTSO-E numbers it per document, so it
usually changes from day to day.

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `contract_type` | no | Contract type: ‘A01’ for Day ahead (default), ‘A07’ for Intraday. |

### `intraday_prices`

Get real continuous intraday electricity prices (XBID, ID prices) for a
European bidding zone. Use for any request about intraday market prices,
continuous trading prices, or ID auction results. Returns actual ENTSO-E
data - do NOT generate synthetic prices. Specialised wrapper around the
intraday contract type. Max 1-year API limit. NOTE: ENTSO-E can publish
several TimeSeries per price document, stacked in the cached table. When
the envelope WARNING lists columns such as
ts_classification_sequence_position, filter on them before computing
statistics (e.g. WHERE ts_classification_sequence_position = 1), or ask
the user which series they meant.

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |

### `net_transfer_capacities`

Get real Net Transfer Capacities (NTC) between two European bidding
zones. Use for any request about interconnection capacity, cross-border
transfer capacity, or import/export capacity between countries. Returns
actual ENTSO-E data - do NOT generate synthetic capacity values.
Technical: NTC between two bidding zones (11.1). contract_type: ‘A02’ =
Week ahead (default), ‘A03’ = Month ahead, ‘A04’ = Year ahead. For the
day-ahead NTC use forecasted_transfer_capacities. Use area_eic() to find
EIC codes for both zones.

| Argument | Required | Description |
|----|----|----|
| `eic_in` | yes | EIC code of the importing bidding zone. |
| `eic_out` | yes | EIC code of the exporting bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `contract_type` | no | Contract type: ‘A02’ Week ahead (default), ‘A03’ Month ahead, ‘A04’ Year ahead. |

### `day_ahead_commercial_sched`

Get real day-ahead commercial schedules (nominations) between two
European bidding zones. Use for requests about DACF schedules,
commercial nominations, or scheduled cross-border exchanges. Returns
actual ENTSO-E data - do NOT generate synthetic schedule values.
Technical: day-ahead commercial schedules (12.1.F). Max 1-year API
limit. Use area_eic() to find EIC codes.

| Argument | Required | Description |
|----|----|----|
| `eic_in` | yes | EIC code of the importing bidding zone. |
| `eic_out` | yes | EIC code of the exporting bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |

### `explicit_offered_transfer_capacities`

Get real explicit offered transfer capacities from long-term capacity
auctions (annual, monthly) between two European bidding zones. Use for
requests about explicit capacity auctions, long-term transmission
rights, or offered ATC from auctions. Returns actual ENTSO-E data - do
NOT generate synthetic capacity values. Technical: explicit offered
transfer capacities (11.1). contract_type: ‘A01’ = Day ahead (default).

| Argument | Required | Description |
|----|----|----|
| `eic_in` | yes | EIC code of the importing bidding zone. |
| `eic_out` | yes | EIC code of the exporting bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `contract_type` | no | Contract type, default ‘A01’ (Day ahead). |

### `flow_based_allocations`

Get real flow-based market coupling (FBMC) allocation results for the
CWE or Core region. Use for requests about flow-based allocations, FB MC
results, Core region capacity, or CWE flow-based data. Returns actual
ENTSO-E data - do NOT generate synthetic allocation values. Technical:
flow-based allocations (11.1.B) for the CWE/Core region. process_type:
‘A43’ = Day ahead (default), ‘A44’ = Intraday, ‘A32’ = Month ahead,
‘A33’ = Year ahead.

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the bidding zone (CWE/Core region). |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `process_type` | no | Process type: ‘A43’ Day ahead (default), ‘A44’ Intraday, ‘A32’ Month ahead, ‘A33’ Year ahead. |

### `congestion_income`

Get real congestion income (congestion rent) for a bidding zone border.
Use for requests about congestion revenue, auctioning income, or
transmission congestion rent. Returns actual ENTSO-E data - do NOT
generate synthetic values. Technical: congestion income (12.1.E).
contract_type: ‘A01’ = Day ahead (default).

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `contract_type` | no | Contract type, default ‘A01’ (Day ahead). |

### `allocated_transfer_capacities_3rd_countries`

Get real allocated transfer capacities on borders with third countries
(non-EU: Ukraine, Serbia, Norway, Switzerland, etc.). Use for requests
about third-country capacity auctions or non-EU interconnection
capacity. Returns actual ENTSO-E data - do NOT generate synthetic
capacity values. Technical: allocated transfer capacities for
third-country borders (12.1.H). auction_category: ‘A01’ Base, ‘A02’
Peak, ‘A03’ Off peak, ‘A04’ Hourly (default).

| Argument | Required | Description |
|----|----|----|
| `eic_in` | yes | EIC code of the importing bidding zone. |
| `eic_out` | yes | EIC code of the exporting bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `contract_type` | no | Contract type, default ‘A01’ (Day ahead). |
| `auction_category` | no | Auction category: ‘A01’ Base, ‘A02’ Peak, ‘A03’ Off peak, ‘A04’ Hourly (default). |

## Transmission

### `cross_border_physical_flows`

Get real physical electricity flows between two European bidding zones.
Use for any request about actual cross-border flows, measured
imports/exports, physical interconnection flows, or electricity transfer
between countries. Returns actual ENTSO-E data - do NOT generate
synthetic flow values. Technical: physical cross-border flows (12.1.G).
Max 1-year API limit. Use area_eic() to find EIC codes.

| Argument | Required | Description |
|----|----|----|
| `eic_in` | yes | EIC code of the importing bidding zone. |
| `eic_out` | yes | EIC code of the exporting bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |

### `total_commercial_sched`

Get real total commercial schedules between two European bidding zones.
Use for requests about total scheduled exchanges, net commercial
nominations, or aggregated cross-border schedules. Returns actual
ENTSO-E data - do NOT generate synthetic schedule values. Technical:
total commercial schedules (12.1.F). Max 1-year API limit.

| Argument | Required | Description |
|----|----|----|
| `eic_in` | yes | EIC code of the importing bidding zone. |
| `eic_out` | yes | EIC code of the exporting bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |

### `net_positions`

Get real net positions (net export/import balance) for a European
bidding zone. Use for requests about net export position, net import
position, bidding zone balance, or export surplus/import deficit.
Returns actual ENTSO-E data - do NOT generate synthetic position values.
Technical: net positions (12.1.E). Max 1-year API limit. contract_type:
‘A01’ = Day ahead (default), ‘A07’ = Intraday.

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `contract_type` | no | Contract type: ‘A01’ Day ahead (default), ‘A07’ Intraday. |

### `forecasted_transfer_capacities`

Get real forecasted transfer capacities (ATC - Available Transfer
Capacity) between two European bidding zones. Use for requests about
ATC, forecasted interconnection capacity, or available cross-border
transmission capacity. Returns actual ENTSO-E data - do NOT generate
synthetic capacity values. Technical: forecasted transfer capacities
(11.1). market_agreement_type: ‘A01’ = Day ahead (default), ‘A02’ = Week
ahead, ‘A03’ = Month ahead, ‘A04’ = Year ahead.

| Argument | Required | Description |
|----|----|----|
| `eic_in` | yes | EIC code of the importing bidding zone. |
| `eic_out` | yes | EIC code of the exporting bidding zone. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `market_agreement_type` | no | Market agreement type: ‘A01’ Day ahead (default), ‘A02’ Week ahead, ‘A03’ Month ahead, ‘A04’ Year ahead. |

## Border capacity

### `border_capacity`

Get real capacity data of one border and direction: what was offered,
allocated and nominated, the revenue of explicit auctions, and the
limits of DC links. Use for requests about capacity offered to market
coupling (implicit auctions) or to continuous intraday trading, already
allocated capacity (AAC), nominated capacity, auction revenue, or DC
interconnector limits. For the NTC use forecasted_transfer_capacities or
net_transfer_capacities; for the capacity offered in explicit auctions
use explicit_offered_transfer_capacities. Returns actual ENTSO-E data -
do NOT generate synthetic values. type: ‘implicit_offered’ (11.1,
default; contract_type ‘A01’ day ahead or ‘A07’ intraday, which holds up
to three auctions, told apart by ts_classification_sequence_position),
‘continuous_offered’ (11.1, intraday), ‘allocated’ (12.1.C; one
contract_type per call), ‘nominated’ (12.1.B; one series per
market_agreement_type_def, each the state after that stage: the intraday
series equals the total commercial schedule, the daily one the day-ahead
schedule, so never add them up), ‘auction_revenue’ (12.1.A; one
contract_type per call; the amount in ts_point_price_amount is per
point, also for monthly and yearly contracts, so SUM it for the total),
‘dc_link_limits’ (11.3, intraday; only some DC links have data; for
France - Great Britain the British side is ‘11Y0-0000-0265-K’, not the
bidding zone of GB). Values are MW, except the revenue. The direction
matters: swap eic_in and eic_out for the other one.

| Argument | Required | Description |
|----|----|----|
| `eic_in` | yes | EIC code of the importing bidding zone or control area. |
| `eic_out` | yes | EIC code of the exporting bidding zone or control area. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `type` | no | Series: ‘implicit_offered’ (default), ‘continuous_offered’, ‘allocated’, ‘nominated’, ‘auction_revenue’, ‘dc_link_limits’. |
| `contract_type` | no | Used with ‘implicit_offered’ (‘A01’ day ahead or ‘A07’ intraday), ‘allocated’ and ‘auction_revenue’ (‘A01’ Daily, ‘A02’ Weekly, ‘A03’ Monthly, ‘A04’ Yearly, ‘A06’ Long term, ‘A07’ Intraday, ‘A08’ Quarterly). Default ‘A01’. |

## Congestion management

### `congestion_management`

Get real congestion management data: remedial actions a TSO took to
relieve congested grid lines. Use for requests about redispatching
(redispatch volumes, up/down regulation of generation or load),
countertrading, or the costs of congestion management / redispatch.
Returns actual ENTSO-E data - do NOT generate synthetic values. type:
‘redispatching_internal’ (13.1.A internal, default; needs eic of a
control area, MWh per 15-min point with ts_flow_direction_def UP/DOWN,
ts_mkt_psr_type_def Generation/Load and ts_reason_text),
‘redispatching_cross_border’ (13.1.A cross-border; needs eic_in and
eic_out, the direction matters - try both), ‘countertrading’ (13.1.B;
needs eic_in and eic_out, MW in ts_point_quantity), ‘costs’ (13.1.C
monthly amounts in ts_point_congestion_cost_price_amount, currency in
ts_currency_unit_name (EUR, HUF, …), one series per
ts_business_type_def: ‘System Operator redispatching’, ‘Counter trade’,
‘Congestion costs’ (the total of the other two, do not add it to them);
needs eic; ranges up to 1 year are fine). ENTSO-E refuses a
redispatching request with more than 100 series: ask for a shorter range
then. A result with reason_code 999 means ENTSO-E has no data for that
area/border and period.

| Argument | Required | Description |
|----|----|----|
| `eic` | no | EIC code of the control area, e.g. ‘10YDE-EON——1’ for TenneT DE or ‘10YNL———-L’ for the Netherlands. Used with ‘redispatching_internal’ and ‘costs’. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). A few days for redispatching (at most 100 series per request), months to a year for ‘costs’. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `type` | no | Series: ‘redispatching_internal’ (default), ‘redispatching_cross_border’, ‘countertrading’, ‘costs’. |
| `eic_in` | no | EIC code of the in area. Used with ‘redispatching_cross_border’ and ‘countertrading’. |
| `eic_out` | no | EIC code of the out area. Used with ‘redispatching_cross_border’ and ‘countertrading’. |
| `event_nature` | no | Only with ‘costs’: ‘A46’ System Operator redispatching, ‘B03’ Counter trade, ‘B04’ Congestion costs. Omit for all of them. |

## Outages

### `outages_gen_units`

Get real generation unit unavailability reports from the ENTSO-E
Transparency Platform. Use for requests about forced outages, planned
maintenance of generation units, nuclear outages, REMIT reports,
unavailability of power plants, or generation unit outage data. Returns
actual ENTSO-E data - do NOT generate synthetic outage records.
Technical: unavailability of generation units (15.1.A&B). Max 1-year API
limit. doc_status: ‘A05’ active, ‘A09’ cancelled, ‘A13’ withdrawn
(omitted = active + cancelled). In the result active outages have no
status: select them WHERE doc_status IS NULL, not = ‘Active’. The column
is missing when all outages are active. event_nature: ‘A53’ planned,
‘A54’ unplanned (omitted = both).

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the bidding zone or control area. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `doc_status` | no | Document status filter: ‘A05’ active, ‘A09’ cancelled, ‘A13’ withdrawn. |
| `event_nature` | no | Event nature: ‘A53’ planned maintenance, ‘A54’ unplanned outage. |

### `outages_prod_units`

Get real production unit unavailability reports (REMIT notifications)
from the ENTSO-E Transparency Platform. Use for requests about forced
outages or planned maintenance of individual production units. Returns
actual ENTSO-E data - do NOT generate synthetic outage records.
Technical: unavailability of production units (15.1.C&D). Max 1-year API
limit. doc_status: ‘A05’ active, ‘A09’ cancelled, ‘A13’ withdrawn
(omitted = active + cancelled). In the result active outages have no
status: select them WHERE doc_status IS NULL, not = ‘Active’. The column
is missing when all outages are active. event_nature: ‘A53’ planned,
‘A54’ unplanned (omitted = both).

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the bidding zone or control area. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `doc_status` | no | Document status filter: ‘A05’ active, ‘A09’ cancelled, ‘A13’ withdrawn. |
| `event_nature` | no | Event nature: ‘A53’ planned maintenance, ‘A54’ unplanned outage. |

### `outages_transmission_grid`

Get real transmission grid unavailability reports on a specific border.
Use for requests about grid outages, line outages, transmission
maintenance, interconnection outages, or REMIT grid reports. Returns
actual ENTSO-E data - do NOT generate synthetic outage records.
Technical: unavailability in the transmission grid (10.1.A&B) on a
border. Max 1-year API limit. Requires both eic_in and eic_out for the
affected border. doc_status: ‘A05’ active, ‘A09’ cancelled, ‘A13’
withdrawn (omitted = active + cancelled). In the result active outages
have no status: select them WHERE doc_status IS NULL, not = ‘Active’.
The column is missing when all outages are active. event_nature: ‘A53’
planned, ‘A54’ unplanned (omitted = both).

| Argument | Required | Description |
|----|----|----|
| `eic_in` | yes | EIC code of the importing side of the affected border. |
| `eic_out` | yes | EIC code of the exporting side of the affected border. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `doc_status` | no | Document status filter: ‘A05’ active, ‘A09’ cancelled, ‘A13’ withdrawn. |
| `event_nature` | no | Event nature: ‘A53’ planned maintenance, ‘A54’ unplanned outage. |

## Balancing

### `imbalance_prices`

Get real imbalance settlement prices for a European scheduling area. Use
for requests about balancing prices, system price, imbalance settlement
price, BRP settlement price, or balancing energy cost. Returns actual
ENTSO-E data - do NOT generate synthetic price values. Technical:
imbalance prices (17.1.G). Max 1-year API limit. Use area_eic() to find
the EIC code.

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the scheduling/control area. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |

### `imbalance_volumes`

Get real imbalance volumes for a European scheduling area. Use for
requests about system imbalance, total balancing volumes, TSO activation
volumes, or balancing energy volumes. Returns actual ENTSO-E data - do
NOT generate synthetic volume values. Technical: imbalance volumes
(17.1.H). Max 1-year API limit.

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the scheduling/control area. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |

### `contracted_reserves`

Get real contracted balancing reserve volumes for a European scheduling
area. Use for requests about FCR (Frequency Containment Reserves), aFRR
(automatic Frequency Restoration Reserves), mFRR (manual FRR), RR
(Replacement Reserves), procured balancing capacity, or balancing
reserve procurement results. Returns actual ENTSO-E data - do NOT
generate synthetic reserve values. Technical: contracted balancing
reserves (17.1.B&C). A contract that touches the period is returned as a
whole, so rows can lie outside the requested days: filter on
ts_point_dt_start_cet. market_agreement_type (required): ‘A01’ Daily,
‘A02’ Weekly, ‘A03’ Monthly, ‘A04’ Yearly, ‘A06’ Long-term, ‘A13’
Hourly. process_type (optional): ‘A52’ FCR, ‘A51’ aFRR, ‘A47’ mFRR,
‘A46’ RR.

| Argument | Required | Description |
|----|----|----|
| `eic` | yes | EIC code of the scheduling/control area. |
| `market_agreement_type` | yes | Required. Agreement type: ‘A01’ Daily, ‘A02’ Weekly, ‘A03’ Monthly, ‘A04’ Yearly, ‘A06’ Long-term, ‘A13’ Hourly. |
| `period_start` | yes | Start date YYYY-MM-DD (CET). Ask for the whole period at once, up to one year: the full result is cached for sql_query, however many rows it has. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `process_type` | no | Optional reserve type: ‘A52’ FCR, ‘A51’ aFRR, ‘A47’ mFRR, ‘A46’ RR. |

### `balancing`

Get real balancing market data beyond imbalance prices/volumes and
contracted reserves: activated balancing energy prices, procured
balancing capacity and its price, area control error, aggregated
balancing energy bids, TSO balancing expenses and income, FCR
dimensioning, FRR/RR capacity, and imbalance netting / aFRR / mFRR
cross-border exchange (PICASSO, MARI, IGCC) volumes. Returns actual
ENTSO-E data - do NOT generate synthetic values. type (per area, needs
eic): ‘procured_capacity’ (default; GL EB 12.3.F, MW in
ts_point_quantity, price in procurement_price_amount; process_type ‘A51’
aFRR (default), ‘A47’ mFRR, ‘A52’ FCR; optional market_agreement_type),
‘activated_prices’ (17.1.F prices of activated balancing energy and aFRR
cross-border marginal prices, in ts_point_activation_price_amount,
UP/DOWN in ts_flow_direction_def; series differing only in
ts_standard_market_product_type are separate products, filter on it;
optional business_type, e.g. ‘A96’ aFRR, ‘A97’ mFRR), ‘current_state’
(12.3.A area control error per minute, at most 100 days),
‘aggregated_bids’ (12.3.E; MW in ts_point_quantity and
ts_point_secondary_quantity; process_type ‘A51’ aFRR (default), ‘A47’
mFRR, ‘A46’ RR, ‘A60’/‘A61’ mFRR scheduled/direct, ‘A67’/‘A68’ aFRR
central/local), ‘financial’ (17.1.I monthly expenses and income in
financial_price_amount, UP/DOWN in financial_price_direction_def; months
to a year are fine), ‘fcr_total’ (SO GL 187.2; eic of a synchronous
area, e.g. ‘10YEU-CONT-SYNC0’ Continental Europe; yearly), ‘fcr_shares’
(187.2 share per LFC block, e.g. ‘10YCB-GERMANY–8’; yearly),
‘rr_frr_capacity’ (SO GL 188.4/189.3; process_type ‘A56’ FRR (default)
or ‘A46’ RR), ‘rr_frr_sharing’ (SO GL 190.1 RR/FRR capacity shared
within a synchronous area; eic of the area, optional eic_in acquiring
and eic_out connecting area; process_type ‘A51’ aFRR (default), ‘A47’
mFRR, ‘A46’ RR; rarely published), ‘bid_availability’ (IF mFRR 9.9, aFRR
9.6/9.8 changes to bid availability; business_type ‘C46’ dynamic
stability limit (default), ‘C40’ conditional bid, ‘C41’ thermal, ‘C42’
frequency, ‘C43’ voltage, ‘C44’ current, ‘C45’ short-circuit current
limit; rarely published), ‘netted_volumes’ (IF 3.10 imbalance netting,
at most 1 day), ‘exchanged_volumes’ (IF 3.16/3.17; process_type ‘A51’
aFRR (default), ‘A60’/‘A61’ mFRR; at most 1 day, very fine-grained: tens
of thousands of rows per day). In both volume types, rows where the
queried eic is in ts_connecting_domain_mrid are exports, in
ts_acquiring_domain_mrid imports. type (per border, needs eic_in and
eic_out): ‘border_volumes’ (IF 3.10/3.16/3.17 volumes from eic_out
(connecting) to eic_in (acquiring); process_type ‘A63’ imbalance netting
(default), ‘A51’ aFRR, ‘A60’/‘A61’ mFRR; at most 1 day),
‘border_capacity_limit’ (IF 4.3/4.4 limits on a border between LFC or
scheduling areas; process_type ‘A51’ aFRR (default), ‘A47’ mFRR, ‘A63’
imbalance netting). ‘procured_capacity’ returns a contract that touches
the period as a whole, so rows can lie outside the requested days:
filter on ts_point_dt_start_cet. Not every TSO publishes every series: a
result with reason_code 999 means ENTSO-E has no data for that area and
period, so try a neighbouring area or another process_type.

| Argument | Required | Description |
|----|----|----|
| `period_start` | yes | Start date YYYY-MM-DD (CET). Keep to 1 day for the volume types and 1-7 days for ‘procured_capacity’, ‘activated_prices’, ‘current_state’, ‘aggregated_bids’ and ‘bid_availability’; use months to a year for ‘financial’, ‘fcr_total’, ‘fcr_shares’, ‘rr_frr_capacity’ and ‘rr_frr_sharing’. |
| `period_end` | yes | End date YYYY-MM-DD (CET), exclusive: data runs up to 00:00 of this day, so pass the day after the last day wanted (e.g. 2025-01-08 for 1-7 January). |
| `type` | no | Series: ‘procured_capacity’ (default), ‘activated_prices’, ‘current_state’, ‘aggregated_bids’, ‘financial’, ‘fcr_total’, ‘fcr_shares’, ‘rr_frr_capacity’, ‘rr_frr_sharing’, ‘bid_availability’, ‘netted_volumes’, ‘exchanged_volumes’, ‘border_volumes’, ‘border_capacity_limit’. |
| `eic` | no | EIC code of the control area, LFC block or synchronous area, e.g. ‘10YCZ-CEPS—–N’, ‘10YAT-APG——L’. Used with every type except ‘border_volumes’ and ‘border_capacity_limit’. |
| `eic_in` | no | EIC code of the in / acquiring area. Used with ‘border_volumes’, ‘border_capacity_limit’ and (optional) ‘rr_frr_sharing’. |
| `eic_out` | no | EIC code of the out / connecting area. Used with ‘border_volumes’, ‘border_capacity_limit’ and (optional) ‘rr_frr_sharing’. |
| `process_type` | no | Reserve or process code; each type’s default and allowed codes are listed in the tool description. Omit for the default. |
| `market_agreement_type` | no | Only with ‘procured_capacity’: ‘A01’ Daily, ‘A02’ Weekly, ‘A03’ Monthly, ‘A04’ Yearly, ‘A06’ Long term, ‘A07’ Intraday, ‘A13’ Hourly. Omit for all of them. |
| `business_type` | no | Only with ‘activated_prices’ (optional filter, e.g. ‘A96’ aFRR, ‘A97’ mFRR) and ‘bid_availability’ (default ‘C46’; codes in the tool description). |

## Session DuckDB cache

### `sql_query`

Run a SQL query (DuckDB dialect) against tables cached in this session.
Every time-series tool inserts its full result into the session DuckDB
and returns a table name; use sql_query to aggregate, filter, or join
those tables instead of re-fetching from the ENTSO-E API. Full SELECT /
WITH / CREATE TEMP / INSERT etc. are supported. Results are returned as
CSV and capped at max_rows (default 100) - aggregate with GROUP BY to
stay under the cap. For plotting raw points, pass max_rows explicitly
(e.g. 800 for one month of hourly data, 3000 for 15-min data); avoid
values above 5000 and prefer GROUP BY aggregation. Use list_tables() or
describe_table() to discover available tables. The database is
sandboxed: file and network access (read_csv, COPY TO, ATTACH, INSTALL)
and SET are disabled, and memory is capped. DuckDB errors are returned
as ‘# error: ’ so you can read them and retry.

| Argument | Required | Description |
|----|----|----|
| `sql` | yes | DuckDB SQL. Example: “SELECT date_trunc(‘week’, ts_point_dt_start_cet) AS wk, AVG(ts_point_quantity) FROM load_actual_a3f7d2 GROUP BY 1 ORDER BY 1”. ts_point_dt_start is UTC; ts_point_dt_start_cet is Central European local time. |
| `max_rows` | no | Row cap on the returned CSV. Default 100 to encourage GROUP BY aggregation. Raise (up to ~5000) only when the LLM needs raw rows for plotting. |

### `list_tables`

List every table cached in this session’s DuckDB with row counts and
column schemas. Returns CSV with columns: table_name, rows, columns
(semicolon-separated). Use this before sql_query() to discover what’s
available without re-calling the ENTSO-E API.

*No arguments.*

### `describe_table`

Return schema + row count + N sample rows for one cached table. Same
envelope shape as the data-fetching tools, so it’s a quick way to
refresh your memory of a table’s columns and types before writing a
sql_query().

| Argument | Required | Description |
|----|----|----|
| `name` | yes | Table name as returned by a data-fetching tool or list_tables(). |
| `n_preview` | no | Number of sample rows to include (default 5). |

### `export_table`

Save a cached table, or the result of a query on the cached tables, as a
CSV or Parquet file in the user’s export folder. Use it when the user
wants the data itself (a file, a download, all rows, to open in Excel,
Python or R) rather than an answer: the rows go to the file, and this
tool returns only the file name, row and column counts and size, so
large tables do not fill the context. Give either table (a name from a
data tool or list_tables()) or sql (a DuckDB query, e.g. to filter
columns or days first). Errors come back as ‘# error: ’; if export is
not set up, pass the message on to the user.

| Argument | Required | Description |
|----|----|----|
| `file_name` | yes | Plain file name, no folders: letters, digits, ‘.’, ’\_‘,’-’. The extension of format is added when missing. Example: “de_lu_day_ahead_2025”. |
| `table` | no | Cached table to export as a whole. |
| `sql` | no | DuckDB query whose result is exported, instead of table. Example: “SELECT ts_point_dt_start_cet, ts_point_price_amount FROM energy_prices\_ WHERE ts_classification_sequence_position = 1 ORDER BY 1”. |
| `format` | no | “csv” (default; opens in any spreadsheet) or “parquet” (smaller and typed; for Python, R, DuckDB or Power BI). |
| `overwrite` | no | Replace an existing file of that name (default false). |
