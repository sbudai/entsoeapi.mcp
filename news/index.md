# Changelog

## entsoeapi.mcp 0.8.0

### New functionality

- **New `border_capacity` tool**, one tool with a `type` argument for
  six kinds of capacity data per border: `implicit_offered` (default)
  and `continuous_offered` (11.1), `allocated` (12.1.C), `nominated`
  (12.1.B), `auction_revenue` (12.1.A) and `dc_link_limits` (11.3).

- **The warning about several series names the contract types** when
  they overlap, e.g. in the nominated capacity, instead of only listing
  `ts_mrid`.

### Bug fixes

- **The outage tools say how active outages appear in the result.** Only
  cancelled and withdrawn outages have a `doc_status`; it is empty for
  active ones, so a filter on “Active” found nothing.

## entsoeapi.mcp 0.7.4

### Bug fixes

- **`contracted_reserves` describes its codes correctly.** Its
  description had FCR and RR the wrong way round, so a request for FCR
  could fetch replacement reserves. `A52` is FCR and `A46` is RR; `A13`
  is an hourly agreement, not an intraday one.

- **Four more tools describe their codes correctly.**
  `net_transfer_capacities` offers the week-ahead (`A02`, the default),
  month-ahead (`A03`) and year-ahead (`A04`) capacities; it called them
  day-ahead, intraday and week-ahead. In
  `forecasted_transfer_capacities`, `A02` is week ahead, not total
  capacity. In `flow_based_allocations`, intraday is `A44`; `A32` is
  month ahead. The auction categories of
  `allocated_transfer_capacities_3rd_countries` are base, peak, off peak
  and hourly.

- **Results keep the direction, the reason and the status** when every
  row has the same value. Such columns were dropped as uninformative, so
  a result with only downward volumes did not say so.

- **A failed download of the EIC codes is reported as such** instead of
  as “(no data)” or “invalid ‘length’ argument”.

- **`get_news` returns the text when a single item is requested.**

- **`list_tables` and `describe_table` accept every table name**,
  including one that needs quotes, such as `"my-table"`.

- **`sql_query` prints midnight as `2026-01-01 00:00:00`**, not as a
  bare date.

- **The suggested query keeps the series apart.** It averaged over all
  of them, although the warning above it said to filter. It now groups
  by the columns that the warning lists, and these include the
  production type, the direction and the price category. A list of more
  than 10 values ends with `...`.

- **Consumption is told apart from generation.** `gen_time_series`
  returns what a production type consumed, e.g. pumped storage, as a
  second series, which halved the averages of Austria. The tool, the
  result and the skill say so, and the suggested query leaves it out.

- **Rows outside the requested period are pointed out**, with the filter
  to remove them. ENTSO-E returns whole contracts, e.g. in
  `contracted_reserves` and the procured capacity of `balancing`.

- **Equal start and end dates are explained** instead of returning “(no
  data)”: the end date is exclusive, and the message names the date to
  pass.

- **`area_eic` and the other EIC tools take two letters as a country
  code.** “DE” matched every “Border”, so the list was cut at 200 rows;
  “UK” found Ukraine. The areas named after the code come first, and UK
  and GB find each other.

- **Ten article numbers are corrected** in the tool descriptions and the
  README, e.g. imbalance prices are 17.1.G.

- **The tools no longer ask for short periods because of a 100-row
  cap.** Only `sql_query` has one; the data tools cache their full
  result.

- **An optional argument sent as `null` takes its default** instead of
  failing with “EXPR must be a length 1 vector”.

- **`sql_query` prints list and struct columns**, e.g. as `[1, 2]`.

The following fixes are in entsoeapi 1.3.6, which is now required:

- **Points are no longer repeated for each reason of their series.**
  Sums came out too high, e.g. in the redispatching data of
  `congestion_management`. All the reasons are listed in one cell,
  separated by `" | "`.

- **`ts_mrid` identifies one series in long results**, e.g. the procured
  capacity of `balancing`. ENTSO-E numbers the series of every page of
  an answer from 1 again, so one id stood for several series.

- **The first calls of a day no longer fail.** Once the stored EIC codes
  were more than a day old, calls failed with errors such as “argument
  is of length zero” until one of the retries worked.

- **Outages say when each capacity level starts**, in the new column
  `ts_available_period_point_dt_start` (UTC). An outage with several
  levels returned them without any time.

- **The status of an outage is translated correctly**: `A09` is
  “Cancelled”, not “Finalised schedule”.

- **A period may start on 29 February.**

## entsoeapi.mcp 0.7.3

### Bug fixes

- **`get_news` no longer fails at the first timeout while the platform
  is busy.** It now makes up to 3 tries on an HTTP 503, 527 or 599
  answer, a timeout or a lost connection, like the data tools; until now
  it retried only a 503. The fix is in entsoeapi 1.3.4.

- **Omitted points no longer lose rows.** ENTSO-E may leave out a point
  that repeats the one before it (curve type A03), and entsoeapi fills
  it in again. When the point had several rows, only the last one was
  repeated, so `imbalance_prices` lost the scarcity component of every
  omitted quarter-hour, without a warning. The fix is in entsoeapi
  1.3.5, which is now required.

### Internal changes

- The server instructions no longer patch a locked function inside
  mcptools; the server runs on a private copy of the mcptools functions
  instead. Clients see no difference. This removes the
  [`unlockBinding()`](https://rdrr.io/r/base/bindenv.html) note of
  `R CMD check`.

## entsoeapi.mcp 0.7.2

Found by testing 0.7.1 live against real ENTSO-E data.

### Bug fixes

- **The “multiple series” warning no longer suggests filtering on a
  `ts_mrid` that only changes from day to day.** ENTSO-E numbers
  `ts_mrid` per document, so a two-day price table has ids 1-2 on the
  first day and 3-4 on the second; the warning listed it, and the
  `energy_prices` description advised `ts_mrid = <one id>`, which
  silently kept one day. A column is now listed only when several of its
  values occur at the same timestamp, beyond what the columns listed
  before it explain. Prices list only
  `ts_classification_sequence_position`; the area control error no
  longer gets a warning; repeated series and side-by-side bids still
  list `ts_mrid`.
- **The end date is documented as exclusive.** Data runs up to 00:00 of
  `period_end`, but the tools said only “End date”, so a model passing
  the last day asked for missed it. Every `period_end`, the server
  instructions and the skill now say to pass the day after the last day
  wanted.
- The `energy_prices` description no longer refers to a `ts_resolution`
  column, which the cached tables do not have.
- The server instructions note that on the last Sunday of October the
  local hour 02:00 occurs twice, to be told apart by the UTC column.
- `export_table` reports small files in bytes or KB instead of “0.00
  MB”.

## entsoeapi.mcp 0.7.1

### Bug fixes

- **Docker image: the disk cache now works when the server runs as
  another user.** The README’s export setup for Docker Engine on Linux
  adds `--user "$(id -u):$(id -g)"`, but the cache folder belonged to
  the image’s user `mcp`, so the server silently fell back to the
  in-memory cache and downloaded the EIC code tables again in every
  session. `/home/mcp/.cache` is now writable for any user. A cache
  volume created by an earlier version keeps the old permissions: remove
  it once (see *Upgrading to 0.7.1* in the README). Podman with
  `--userns=keep-id` and setups without `--user` were not affected.

### Documentation

- **The website now draws the “How it works” diagram.** pkgdown showed
  the Mermaid source as a code block; `_pkgdown.yml` now loads Mermaid
  12.4.1 (pinned, with its SRI hash) and draws it in the site’s dark
  theme. The diagram runs top to bottom, so it stays readable in a text
  column on the website and on GitHub.
- The website’s reference page counts 32 tools (it said 29).

## entsoeapi.mcp 0.7.0

### entsoeapi 1.3.2 and 1.3.3

- **New `balancing` tool**, one tool with a `type` argument so the tool
  list sent with every request grows by one. Per area (`eic`):
  `procured_capacity` (default, GL EB 12.3.F, MW and procurement price),
  `activated_prices` (17.1.F activated balancing energy prices and aFRR
  cross-border marginal prices), `current_state` (12.3.A area control
  error), `aggregated_bids` (12.3.E), `financial` (17.1.I TSO expenses
  and income), `fcr_total` and `fcr_shares` (SO GL 187.2),
  `rr_frr_capacity` (SO GL 188.4 / 189.3), `rr_frr_sharing` (SO GL
  190.1), `bid_availability` (IF mFRR 9.9, aFRR 9.6 / 9.8),
  `netted_volumes` (IF 3.10) and `exchanged_volumes` (IF 3.16 / 3.17).
  Per border (`eic_in` acquiring, `eic_out` connecting):
  `border_volumes` (IF 3.10 / 3.16 / 3.17) and `border_capacity_limit`
  (IF 4.3 / 4.4). Series that need a reserve type default to the most
  published one (aFRR, FRR or imbalance netting).
- **Requires entsoeapi \>= 1.3.3**. Version 1.3.2 keeps the activation
  price, the secondary bid quantity and the market product type in the
  tidy output, and sends the domain parameters the API expects for
  `changes_to_bid_availability()` and
  `sharing_of_rr_and_frr_capacity()`. Version 1.3.3 retries busy API
  answers (HTTP 503, 527, 599) and timed-out requests up to 3 times; see
  the bug fixes below for its EIC cache fix.
- `elastic_demands()` and `allocation_of_cross_zonal_balancing_cap()`
  are not wrapped: they returned no data for any area or border tried.

### Export to CSV or Parquet

- **New `export_table` tool** saves a cached table, or the result of a
  query on the cached tables, as a CSV or Parquet file in an export
  folder, and returns only the file name, row and column counts and
  size, so large tables reach the user’s disk without filling the
  context window. In the Docker image the folder is `/home/mcp/export`
  (`ENTSOEAPI_MCP_EXPORT_DIR`); mount a folder of the host on it, see
  the README. The files are written by a separate DuckDB connection that
  may write to that folder only, so `sql_query` stays without file
  access.
- The image’s `mcp` user now has a fixed uid and gid, 999, which the
  Podman export setup (`--userns=keep-id:uid=999,gid=999`) relies on.

### Documentation

- **The README is written for any MCP client**, not only Claude: setup
  explains the command, arguments and `ENTSOE_PAT` every client needs,
  then gives notes for Claude Desktop, Claude Code, Codex, Cursor,
  Windsurf, VS Code and ChatGPT. It also fixes the location of Claude
  Desktop’s config file on macOS.
- **New “How it works” diagram** (Mermaid) of the client, the container,
  the session DuckDB, the ENTSO-E API and the export folder.
- **Podman** is covered next to Docker (full image name
  `docker.io/sbudai/entsoeapi.mcp`, export options for rootless Podman).
- **Upgrade guide**: steps for every upgrade, the one-off steps for
  0.7.0 (clear the `entsoeapi-cache` volume once, optional export
  folder), and pinning a version tag and rolling back.
- The server instructions, README and skill speak of Central European
  time (CET/CEST) instead of “CET”, and the startup check in the README
  and the release checklist uses MCP protocol version 2025-06-18, which
  also shows the server’s instructions.

### Bug fixes

- **No more `argument "subset" is missing` errors** after a failed
  download of an EIC name table (entsoeapi 1.3.3). entsoeapi used to
  cache the failed download as if it were the table, and because this
  server keeps that cache on disk, every tool that adds area names
  (e.g. `energy_prices` for DE-LU) failed with this error for up to a
  day, also after restarts. A failure is no longer cached, and when the
  names cannot be downloaded the data still comes back, with empty
  `*_name` columns.
- **Dates are parsed in `Europe/Brussels`** instead of the legacy `CET`
  zone, as entsoeapi 1.3.2 does. Newer systems such as Ubuntu 26.04 no
  longer ship `CET`, and R then silently uses UTC, which shifts every
  requested period by one or two hours. The offsets are the same (CET in
  winter, CEST in summer), so results do not change where `CET` exists.

## entsoeapi.mcp 0.6.3

- **Unit EICs survive result slimming**: `slim_ts()` now keeps the
  `*_resource_mrid`, `*_production_mrid` and `*_psr_mrid` columns even
  when they are constant, as in a single-plant result. They identify the
  plant and generator the caller asked about, so pruning them lost the
  key of the answer. The time series `ts_mrid` is still dropped.
- **Setup guides for more MCP clients**: the README has a new “Other MCP
  clients” section covering Claude Code, Codex (CLI, IDE extension and
  desktop app) and ChatGPT Desktop. ChatGPT only connects to remote
  HTTPS servers, so that guide describes an authenticated stdio-to-HTTP
  bridge.
- **Upgrading section**: the README now explains how to upgrade,
  including that a running shared `entsoeapi.mcp` container must be
  stopped (`docker stop entsoeapi.mcp`) before it picks up a newly
  pulled image.

## entsoeapi.mcp 0.6.2

- **One shared, named container instead of one per session**: the
  recommended Claude Desktop config now keeps a single container named
  `entsoeapi.mcp` and starts each session’s MCP server inside it with
  `docker exec -i`, so sessions no longer pile up unnamed containers.
  Each session still has its own server process and DuckDB cache. The
  image ships `entsoeapi-mcp-idle` as the main process of that
  container: it stops the container `ENTSOEAPI_MCP_IDLE_TIMEOUT` seconds
  (default 600) after the last server ended. The per-session
  `docker run --rm -i` config still works, now with `--init` so that the
  container stops promptly.

## entsoeapi.mcp 0.6.1

- **The Docker image builds again**: its build-time smoke test still
  expected 29 tools, so the image failed to build once 0.6.0 added
  `congestion_management`. The test no longer hard-codes a count: it
  checks that every tool defined in the package is served, under a
  unique name, as a valid tool definition. Neither 0.5.0 nor 0.6.0
  reached Docker Hub, so this is the first image since 0.4.0 and carries
  the changes of both.

- **Docker images are published by CI**: pushing a `vX.Y.Z` tag runs
  `.github/workflows/docker.yaml`, which builds the image, smoke-tests
  it (MCP `initialize`, `tools/list` lists every tool, runs as the
  non-root `mcp` user) and pushes `sbudai/entsoeapi.mcp:vX.Y.Z` and
  `:latest`. An existing tag can be (re)published with a manual run of
  the workflow.

- **Release checklist**: the `initialize` smoke test passed without any
  output, because the server exits as soon as stdin closes, before it
  answers; stdin is now kept open. A `tools/list` smoke test was added,
  and section 7 describes the CI publishing, with the manual
  `docker push` kept as a fallback.

## entsoeapi.mcp 0.6.0

### entsoeapi 1.3.1

- **New `congestion_management` tool** (ENTSO-E 13.1.A-C), one tool with
  a `type` argument so the tool list sent with every request grows by
  one: `redispatching_internal` (default, control-area `eic`),
  `redispatching_cross_border` and `countertrading` (`eic_in`,
  `eic_out`), and `costs` (monthly costs of redispatching,
  countertrading and other remedial actions, optional `event_nature`
  `A46` / `B03` / `B04`).

- **Requires entsoeapi \>= 1.3.1**, which fixed the tidy output of
  `costs_of_congestion_management()` (the cost amount was dropped,
  monthly points drifted to Mar 3 instead of Mar 1 and ignored CEST, and
  a sparse A03 series lost its last month). `costs` therefore returns
  `ts_point_congestion_cost_price_amount` with one row per month,
  starting at local midnight (CET/CEST) on the first of the month.

- **`gen_time_series(type = "wind_solar")` takes `process_type`**: `A01`
  day-ahead (new default), `A40` intraday or `A18` current forecast.
  Before, only `A18` (entsoeapi’s default) was reachable, although the
  tool and the README called it a day-ahead forecast.

- **No-data replies no longer fail**: when ENTSO-E has no data it sends
  an acknowledgement, which entsoeapi returns as a one-row frame.
  Caching it emptied every column and DuckDB raised “Data frame with at
  least one column required”. The tools now return `(no data)` followed
  by the API’s reason.

## entsoeapi.mcp 0.5.0

- **Server instructions**: the MCP `initialize` reply now carries real
  instructions for the model (resolve the EIC with `area_eic` first,
  fetch once, answer with `sql_query` on the cached table, handle
  several series and `# error:` results) instead of mcptools’ generic
  “This provides information about a running R session.”. mcptools
  offers no argument for this, so
  [`run()`](https://sbudai.github.io/entsoeapi.mcp/reference/run.md)
  wraps its internal
  [`capabilities()`](https://rdrr.io/r/base/capabilities.html); with an
  mcptools version that lacks it, the server starts with the default
  text. `serverInfo` now reports `entsoeapi.mcp` and the package version
  instead of “R mcptools server”.

- **Agent skill**: `inst/skills/entsoe-market-data/SKILL.md` describes
  the workflow, a question-to-tool map and the common pitfalls (wrong
  area type, several series in one table, UTC timestamps) for agents
  that load skills.

- **DST-safe local time in cached tables**: every point timestamp column
  (`ts_point_dt_start`, `bid_ts_point_dt_start`) now gets a `_cet` twin
  holding the same instant in Central European wall-clock time
  (CET/CEST), computed in R. The sandboxed DuckDB cannot load the ICU
  extension, so `timezone()` was unavailable, and the advised fixed
  `+ INTERVAL 2 HOUR` shift misplaced part of every DST changeover day.
  The envelope gets a `# time:` note, the suggested query groups by the
  `_cet` column, and the server instructions, SKILL.md, `sql_query`
  description and README say to group by it. Envelope sample rows now
  keep `00:00:00` on midnight values, and the multi-series WARNING lists
  values in sorted order.

- **One dependency fewer**: `digest` is dropped. Cache table names are
  now hashed with
  [`rlang::hash()`](https://rlang.r-lib.org/reference/hash.html); rlang
  is already installed as a dependency of entsoeapi, mcptools and
  ellmer, so the install loses a compiled package. Table name suffixes
  differ from 0.4.0, which only matters within a session.

- **Multi-series detection uses the real column names**: the envelope
  WARNING now checks `ts_classification_sequence_position`, `ts_mrid`
  and `ts_resolution`, the columns entsoeapi’s tidy output actually
  carries, so stacked day-ahead price series (e.g. a PT15M and a PT60M
  auction) are flagged again. The suggested query prefers
  `ts_point_dt_start` and a price/quantity column instead of averaging
  `ts_mrid`.

- **Descriptions and README use real column names**: `energy_prices`,
  `intraday_prices` and the `sql_query` example refer to
  `ts_classification_sequence_position`, `ts_point_dt_start` and
  `ts_point_quantity` instead of the non-existent `sequence`, `dt_start`
  and `value` columns. The README example envelope and workflow come
  from real ENTSO-E responses.

## entsoeapi.mcp 0.4.0

### entsoeapi 1.3.0

- **Requires `entsoeapi (>= 1.3.0)`**. Version 1.3.0 parses API
  responses about 10x faster and sends the split requests of a query in
  parallel (e.g. the day-by-day requests of
  `gen_time_series(type = "per_unit")`). Version 1.2.1 adds the
  `constraint_ts_*` columns to `flow_based_allocations` and fixes the
  A03 curve gap filling. No exported function or argument changed, so
  the 29 tools keep their signatures.

- **Persistent EIC cache**:
  [`run()`](https://sbudai.github.io/entsoeapi.mcp/reference/run.md) now
  switches entsoeapi’s EIC code table cache to disk
  (`ENTSOEAPI_CACHE_DIR`, defaulting to
  `tools::R_user_dir("entsoeapi", "cache")`), so the EIC lookup tools no
  longer re-download the tables in every new MCP session. Entries expire
  after one day. An `entsoeapi.cache_dir` option set by the user is
  respected; an empty `ENTSOEAPI_CACHE_DIR` or an unwritable directory
  keeps the in-memory cache. In Docker, mount a volume on
  `/home/mcp/.cache` to keep it.

- The `gen_time_series` description no longer calls `per_unit` “slow”;
  it now says that it sends one request per day, in parallel.

### Speed and robustness

- **Repeated queries no longer hit the API.** The session DuckDB cache
  was checked only after the API call had been made, so an identical
  repeat call downloaded and parsed the data again and then discarded
  it. `safe_to_cache()` now checks for the table first; because the
  tools pipe the `entsoeapi` call into it, the call is a lazy promise
  that is never evaluated on a cache hit (e.g. 3.7 s -\> instant for two
  days of day-ahead prices).
- **Clear date errors**: `parse_date()` now fails with
  `period_start must be a date in YYYY-MM-DD format (...), got "Oct 1"`
  instead of passing `NA` on to entsoeapi, so the LLM can fix the call
  straight away.
- **Sandboxed `sql_query`**: the session DuckDB now runs with file
  system and network access disabled (`read_csv()`, `COPY ... TO`,
  `ATTACH`, `INSTALL`), a memory cap (`ENTSOEAPI_MCP_DB_MEMORY`, default
  `1GB`), and a locked configuration, so LLM-written SQL cannot read
  container files, reach the network, or exhaust memory. Temp tables and
  all queries work as before.
- **Faster EIC filtering**: the `query` filter of the EIC tools is
  vectorised per column (1.1 s -\> 0.15 s on the 74k-row
  `all_approved_eic` table). A query that is not a valid regular
  expression (e.g. `C++`) is matched literally instead of failing, and
  empty cells no longer match the query `NA`.

### Docker image

- **~230 MB instead of ~1.8 GB.** Multi-stage build: `rocker/r-ver`
  installs the binaries, then R and the packages are copied onto
  `ubuntu:noble` with only the shared libraries they link against
  (worked out with `ldd` at build time). pak no longer installs system
  requirements (a JDK, LLVM, compilers, `-dev` headers, …), and the
  build drops unused recommended packages, package docs, the
  X11/cairo/Tcl-Tk modules and debug symbols.
- Dependencies are now read from `DESCRIPTION`, so the image follows the
  narrowed entsoeapi dependency tree (no more `tidyr`, `readr`, `vroom`,
  `xmlconvert`, `httr`, …) automatically; `mcptools` comes from CRAN.
- R 4.6.1 (was 4.4.3), selectable with `--build-arg R_VERSION=...`.
- The image is smoke-tested at build time (all namespaces load, DuckDB
  connects, 29 tools register).
- A `.dockerignore` keeps `.git`, `.RData`, etc. out of the build
  context.

## entsoeapi.mcp 0.3.2

### LLM guidance improvements

- **Natural language trigger phrases**: all 22 tool descriptions (21
  data-fetching tools + `area_eic`) now lead with a human-phrasing
  sentence covering synonyms users actually speak — e.g. *“power prices,
  spot prices, SDAC prices, EPEX prices”* for `energy_prices`; *“total
  load, power demand, electricity consumption”* for `load`; *“fuel mix,
  renewable generation, wind power output”* for `gen_time_series` — plus
  explicit country/zone examples (Germany (DE-LU), Austria (AT), Hungary
  (HU), France (FR), …). This improves tool routing accuracy when the
  user asks in plain language rather than ENTSO-E document codes.

- **Anti-hallucination instruction**: every data-fetching tool
  description now contains *“Returns actual ENTSO-E data — do NOT
  generate synthetic \[prices/load/generation/…\] when this tool is
  available.”* This directly prevents the LLM from substituting
  synthetic values when a live data tool is reachable.

- **Balancing terminology**: `contracted_reserves` description now names
  FCR, aFRR, mFRR, and RR by their full names alongside the ENTSO-E
  process type codes, eliminating a routing gap for users who ask about
  frequency reserves by acronym.

- **Third-country specifics**:
  `allocated_transfer_capacities_3rd_countries` now lists example third
  countries (Ukraine, Serbia, Norway, Switzerland) for border-specific
  queries.

### Compatibility

- No tool signatures, return types, argument names, or runtime
  dependencies change. Tool count stays at 29.

## entsoeapi.mcp 0.3.1

### Bug fix

- **Tool error resilience**: API errors (invalid EIC code, missing
  token, HTTP failures) previously propagated as unhandled R exceptions,
  causing Claude Desktop to show “Failed to call tool”. The
  `mute_stdout_tool()` wrapper now catches these errors via `tryCatch`
  and returns a `# error: <message>` text string so the LLM can read the
  message and self-correct (e.g. by calling `area_eic` first to obtain a
  valid EIC code).

### LLM guidance improvements

- **`sql_querymax_rows` guidance**: the tool description now explains
  when to raise `max_rows` beyond the 100-row default —
  e.g. `max_rows = 800` for one month of hourly data, `max_rows = 3000`
  for 15-min data — while recommending that values above 5000 be avoided
  to prevent filling the context window. The `max_rows` argument
  description notes that the 100-row default is intentional: it
  encourages `GROUP BY` aggregation inside DuckDB rather than bulk dumps
  through the JSON-RPC pipe.

### Internal

- Completed roxygen2 `@param` descriptions for all internal helper
  functions that previously had bare (empty) `@param` tags:
  `.eic_filter()`, `.format_envelope()`, `.detect_multi_series()`,
  `.build_hint()`.

### Compatibility

- No tool signatures, return types, tool count, or runtime dependencies
  change.

## entsoeapi.mcp 0.3.0

### LLM-usability fixes for the DuckDB cache

- **Envelope rewrite**: every cached-table envelope now leads with an
  explicit directive — never compute statistics from the schema sample;
  always use `sql_query` against the named table. The block previously
  labelled `# preview (first N rows)` is now
  `# schema sample (N of M rows; do not use for analysis)` so the LLM
  does not mistake it for the result.

- **Multi-series detection**: when a cached table contains more than one
  distinct value in any of the ENTSO-E series-discriminator columns
  (`sequence`, `business_type`, `process_type`, `time_series_mrid`,
  `auction_type`, etc.), the envelope now carries a
  `# WARNING: multiple series present` line listing the values. The LLM
  is instructed to filter explicitly before aggregating.

- **EIC disambiguation**: `area_eic` description now requires the LLM to
  present every match with its `area_type_code` and ask the user when a
  country resolves to multiple EICs (e.g. Germany: DE-LU bidding zone
  vs. DE control area). Prices → bidding zone, load → control area,
  flows → border.

- **Binding-sequence guidance**: `energy_prices` and `intraday_prices`
  descriptions now explain that Sequence 1 is normally the binding
  auction price and Sequence 2 is secondary/shadow, and require explicit
  filtering when both are present.

### Compatibility

- No tool signatures, return types, or arguments change. Tool count
  stays at 29. No new runtime dependencies.

## entsoeapi.mcp 0.2.0

### DuckDB-backed result cache

- New: in-process DuckDB (in-memory, per session) caches every
  time-series result. The 21 data tools now return a compact envelope
  `{table, rows, schema, 5-row preview, SQL hint}` instead of capped
  CSV.

- New tools: `sql_query`, `list_tables`, `describe_table`. Tool count:
  26 → 29.

- Repeat calls with identical arguments reuse the existing cached table
  (content-addressed via a short md5 hash) — no second hit to the
  Transparency Platform within a session.

- `slim_ts()` still drops constant metadata columns before insertion to
  save memory and preview tokens.

### Compatibility

- **Behaviour change**: the 21 time-series tools no longer return a raw
  CSV string. Anything parsing the old format would break. EIC lookup
  tools (`area_eic`, `party_eic`, `all_approved_eic`,
  `resource_object_eic`) and `get_news` are unchanged — they still
  return CSV directly.

- New runtime dependencies: `duckdb`, `DBI`, `digest`.

## entsoeapi.mcp 0.1.0

### Initial release

- Provides a Model Context Protocol (MCP) server that exposes the
  `entsoeapi` package as 26 structured tools for LLM-enabled
  applications such as Claude Desktop.

- Tools cover all major ENTSO-E Transparency Platform domains:

  - **EIC lookup** – area, party, resource-object and all-approved EIC
    codes, and ENTSO-E news.
  - **Load** – actual, day-ahead, week-ahead, month-ahead, year-ahead,
    and margin load (unified `tool_load` with a `type` parameter).
  - **Generation** – time-series (`tool_gen_time_series`) and installed
    capacity (`tool_gen_capacity`), each merging several underlying API
    document types.
  - **Market** – day-ahead energy prices, intraday prices, net transfer
    capacities, day-ahead commercial schedules, explicit offered
    transfer capacities, flow-based allocations, congestion income, and
    allocated transfer capacities for third countries.
  - **Transmission** – cross-border physical flows, total commercial
    schedules, net positions, and forecasted transfer capacities.
  - **Outages** – generation units, production units, and transmission
    grid.
  - **Balancing** – imbalance prices, imbalance volumes, and contracted
    reserves.

### Key implementation details

- MCP server runs over stdin/stdout via
  [`mcptools::mcp_server()`](https://posit-dev.github.io/mcptools/reference/server.html);
  the `ENTSOE_PAT` security token is read automatically from the
  environment.

- All tool results are serialised as CSV (instead of JSON), reducing
  context-window token usage by 60–70 % for wide time-series data
  frames. Results are capped at 100 rows with a truncation notice
  appended when data is partial.

- Uninformative constant columns (repeated domain names, currency codes,
  unit labels) are dropped from every result via an internal `slim_ts()`
  helper, further reducing payload size.

- HTTP response headers printed by
  [`httr2::req_verbose()`](https://httr2.r-lib.org/reference/req_verbose.html)
  are suppressed before they can corrupt the JSON-RPC stream on the MCP
  stdio transport.

- Tool argument descriptions steer the LLM toward short date ranges to
  avoid unnecessarily large API responses.
