
<!-- README.md is generated from README.Rmd. Please edit that file -->

# entsoeapi.mcp

<!-- badges: start -->

![Tests](https://img.shields.io/badge/tests-191%20passing-brightgreen)
![Coverage](https://img.shields.io/badge/coverage-98%25-brightgreen)
![Tools](https://img.shields.io/badge/tools-33-blue)
![R](https://img.shields.io/badge/R-%E2%89%A5%204.2.0-blue)
![License](https://img.shields.io/badge/license-MIT-blue)

<!-- badges: end -->

An [MCP](https://modelcontextprotocol.io) server that gives AI assistants live access to the [ENTSO-E Transparency Platform](https://transparency.entsoe.eu): European electricity prices, load, generation, transmission, outages and balancing data, asked for in plain language. It works with any MCP client that can start a local command, such as Claude Desktop, Claude Code, OpenAI Codex, VS Code (GitHub Copilot) or Cursor.

Built in pure R on top of [`entsoeapi`](https://github.com/krose/entsoeapi) and [`mcptools`](https://github.com/posit-dev/mcptools). Distributed as a container image for Docker or Podman — no R installation required.

------------------------------------------------------------------------

## How it works

``` mermaid
flowchart TB
  user([You]) -->|question| client["MCP client<br/>(Claude, Codex, VS Code, Cursor, …)"]
  client <-->|"MCP over stdio:<br/>tool calls and short results"| server
  subgraph container["Container (Docker or Podman)"]
    server["entsoeapi.mcp<br/>server"] --> pkg["entsoeapi<br/>R package"]
    server <-->|"full results"| duck[("Session DuckDB<br/>(sandboxed)")]
  end
  pkg -->|"HTTPS with your token"| api["ENTSO-E<br/>Transparency Platform"]
  server -->|"export_table:<br/>CSV or Parquet"| folder[/"Your export folder"/]
```

1. Your MCP client starts the server in a container and talks to it over stdio; nothing listens on a network port.
2. A data tool fetches from the ENTSO-E API with your token and stores the **full result** in an in-memory DuckDB table inside the container.
3. The model gets back only the table name, its schema and a few sample rows, then answers with `sql_query` (aggregate, filter, join), so a year of 15-minute data never floods its context window.
4. When you want the data itself, `export_table` writes it as a CSV or Parquet file to a folder you mount (optional).

Your token stays in the container's environment; the model never sees it. The SQL the model writes runs in a sandbox without file or network access.

------------------------------------------------------------------------

## What you can ask

> *"What was the actual electricity load in Germany on 3 January 2025?"*\
> *"Show me day-ahead prices for France and Germany last Monday."*\
> *"Which generation units in Belgium had unplanned outages this week?"*\
> *"What is the installed solar capacity in the Netherlands in 2024?"*\
> *"Get the net transfer capacity from Germany to Poland for today."*\
> *"How much did Belgium spend on redispatching each month in 2025?"*\
> *"Save the 2025 day-ahead prices of DE-LU as a Parquet file."*

------------------------------------------------------------------------

## Prerequisites

| Requirement | Purpose | Notes |
|----|----|----|
| [Docker](https://docs.docker.com/get-docker/) or [Podman](https://podman.io/docs/installation) | Runs the server container | Any version that supports `run`, `exec` and named volumes. |
| An MCP client | Talks to the server | Any client that can run a local command (stdio transport), e.g. Claude Desktop, Claude Code, Codex, VS Code, Cursor. See [Client notes](#client-notes). |
| [ENTSO-E API token](https://transparency.entsoe.eu/usrm/user/createPublicUser) | Access to the Transparency Platform | Free registration; UUID v4 format. |

------------------------------------------------------------------------

## Quick start

### Step 1 — Get an ENTSO-E API token

1.  Register at [transparency.entsoe.eu](https://transparency.entsoe.eu/usrm/user/createPublicUser)
2.  After logging in, go to **My Account Settings → Web API Security Token**
3.  Generate a token — it looks like [`xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx`](https://en.wikipedia.org/wiki/Universally_unique_identifier)

### Step 2 — Pull the image

``` bash
docker pull sbudai/entsoeapi.mcp:latest
```

With Podman, use the full image name, here and in every configuration below:

``` bash
podman pull docker.io/sbudai/entsoeapi.mcp:latest
```

Or build from source (see [Building from source](#building-from-source) below).

### Step 3 — Register the server with your MCP client

Every MCP client needs the same three things: a **command**, its **arguments**, and the **`ENTSOE_PAT`** environment variable holding your token. Most clients (Claude Desktop, Claude Code's `.mcp.json`, Cursor, Windsurf and others) take them in this JSON form; [Client notes](#client-notes) shows where each client keeps it and the formats of the others.

**Recommended on macOS and Linux — one shared container:**

``` json
{
  "mcpServers": {
    "entsoe": {
      "command": "sh",
      "args": ["-c", "docker start entsoeapi.mcp >/dev/null 2>&1 || docker run -d --rm --init --name entsoeapi.mcp -v entsoeapi-cache:/home/mcp/.cache sbudai/entsoeapi.mcp:latest entsoeapi-mcp-idle >/dev/null 2>&1; for i in 1 2 3 4 5 6 7 8 9 10; do docker exec entsoeapi.mcp true >/dev/null 2>&1 && break; sleep 1; done; exec docker exec -i -e ENTSOE_PAT entsoeapi.mcp Rscript -e 'entsoeapi.mcp::run()'"],
      "env": {
        "ENTSOE_PAT": "your-entsoe-api-token-here"
      }
    }
  }
}
```

Every session of your client (each chat, each coding session) starts its own MCP server. With this entry they all share **one container, named `entsoeapi.mcp`**, and each session runs its own server process inside it, with its own DuckDB cache:

- `docker start … || docker run -d …` — reuses the running `entsoeapi.mcp` container, or creates it when there is none
- `entsoeapi-mcp-idle` — the container's main process; it stops the container 10 minutes after the last session ended, and `--rm` then removes it. Change the delay with `-e ENTSOEAPI_MCP_IDLE_TIMEOUT=<seconds>` in the `docker run` part, or stop it at once with `docker stop entsoeapi.mcp`
- `--init` — lets the container stop promptly on `docker stop`
- the `for` loop — waits for the container when two sessions start at the same moment
- `docker exec -i -e ENTSOE_PAT` — runs this session's server, keeping stdin open for the MCP stdio transport and forwarding the token from your client's configuration
- `-v entsoeapi-cache:/home/mcp/.cache` — optional; keeps the downloaded EIC code tables in a named volume for a day, so the EIC lookup tools answer instantly in later sessions instead of re-downloading them

**On Windows, or without `sh` — one container per session;** `--rm` removes it when the session ends:

``` json
{
  "mcpServers": {
    "entsoe": {
      "command": "docker",
      "args": ["run", "--rm", "-i", "--init", "-e", "ENTSOE_PAT", "-v", "entsoeapi-cache:/home/mcp/.cache", "sbudai/entsoeapi.mcp:latest"],
      "env": {
        "ENTSOE_PAT": "your-entsoe-api-token-here"
      }
    }
  }
}
```

**With Podman,** write `podman` wherever these entries say `docker`, and `docker.io/sbudai/entsoeapi.mcp:latest` as the image; everything else stays the same, rootless Podman included. To receive exported files, add the folder mount described in [Exporting to CSV or Parquet](#exporting-to-csv-or-parquet).

When switching from the per-session setup to the shared container, quit your client and remove the leftover unnamed containers once:

``` bash
docker ps -q --filter ancestor=sbudai/entsoeapi.mcp:latest | xargs -r docker rm -f
```

### Step 4 — Restart your client and verify

Restart your client, or start a new session, so it launches the server. It should list an **entsoe** server with 33 tools (in Claude Code and Codex, `/mcp` shows it). Then ask:

> *"What is the EIC code for Germany?"*

The model should call the `area_eic` tool and return a list of German bidding zones and control areas.

### Client notes

The server speaks MCP over **stdio**, so any client that can launch a local command works. Do Steps 1–2 first; only where and how the entry of Step 3 is registered differs.

#### Claude Desktop

Paste the Step 3 JSON into the config file, merging it with an existing `"mcpServers"` block, then restart Claude Desktop:

- **macOS**: `~/Library/Application Support/Claude/claude_desktop_config.json`
- **Windows**: `%APPDATA%\Claude\claude_desktop_config.json`
- **Linux**: `~/.config/Claude/claude_desktop_config.json`

**Settings → Developer → Edit Config** opens it on every system.

All Claude sessions on the machine (chat, Claude Code, Cowork) then share the one `entsoeapi.mcp` container.

#### Claude Code

Register the server once for all your projects (`--scope user`), using the simple one-container-per-session form:

``` bash
claude mcp add entsoe --scope user \
  -e ENTSOE_PAT=your-entsoe-api-token-here \
  -- docker run --rm -i --init -e ENTSOE_PAT \
     -v entsoeapi-cache:/home/mcp/.cache sbudai/entsoeapi.mcp:latest
```

To use the shared `entsoeapi.mcp` container instead, paste the Step 3 JSON into a `.mcp.json` file in your project root (or into `~/.claude.json` under `"mcpServers"`). Then check it with:

``` bash
claude mcp list
```

Inside a session, `/mcp` shows the connection status. Use `--scope project` to write the entry to `.mcp.json` and share it with your team (keep the token out of the committed file, e.g. with `"ENTSOE_PAT": "${ENTSOE_PAT}"`).

#### Codex (CLI, IDE extension and desktop app)

Codex keeps MCP servers in `~/.codex/config.toml`, shared by all its front-ends. Either use the CLI:

``` bash
codex mcp add entsoe \
  --env ENTSOE_PAT=your-entsoe-api-token-here \
  -- docker run --rm -i --init -e ENTSOE_PAT \
     -v entsoeapi-cache:/home/mcp/.cache sbudai/entsoeapi.mcp:latest
```

or edit the file directly (this variant uses the shared container):

``` toml
[mcp_servers.entsoe]
command = "sh"
args = ["-c", "docker start entsoeapi.mcp >/dev/null 2>&1 || docker run -d --rm --init --name entsoeapi.mcp -v entsoeapi-cache:/home/mcp/.cache sbudai/entsoeapi.mcp:latest entsoeapi-mcp-idle >/dev/null 2>&1; for i in 1 2 3 4 5 6 7 8 9 10; do docker exec entsoeapi.mcp true >/dev/null 2>&1 && break; sleep 1; done; exec docker exec -i -e ENTSOE_PAT entsoeapi.mcp Rscript -e 'entsoeapi.mcp::run()'"]
env = { ENTSOE_PAT = "your-entsoe-api-token-here" }
startup_timeout_sec = 30
```

`startup_timeout_sec` leaves room for the first container start. Run `codex mcp list` (or `/mcp` in the Codex TUI) to verify.

#### Cursor, Windsurf and other `mcpServers` clients

These take the Step 3 JSON as it is: in Cursor `~/.cursor/mcp.json` (all projects) or `.cursor/mcp.json` (one project), in Windsurf `~/.codeium/windsurf/mcp_config.json`. Other clients usually document a file of the same shape.

#### VS Code (GitHub Copilot)

VS Code reads `.vscode/mcp.json` in a workspace (or the user-level file opened with **MCP: Open User Configuration**). Its top-level key is `"servers"`, not `"mcpServers"`, and each entry names its transport:

``` json
{
  "servers": {
    "entsoe": {
      "type": "stdio",
      "command": "docker",
      "args": ["run", "--rm", "-i", "--init", "-e", "ENTSOE_PAT", "-v", "entsoeapi-cache:/home/mcp/.cache", "sbudai/entsoeapi.mcp:latest"],
      "env": {
        "ENTSOE_PAT": "your-entsoe-api-token-here"
      }
    }
  }
}
```

The shared-container form works here too: use `"command": "sh"` and the `"args"` of Step 3.

#### ChatGPT Desktop

ChatGPT cannot launch a local stdio server: it only connects to **remote MCP servers reachable over HTTPS** (a custom connector, which needs Developer mode and a plan that offers it). To use this server there you have to put an HTTP bridge in front of it, for example a stdio-to-Streamable-HTTP proxy such as `mcp-proxy` or `supergateway` running the same `docker run --rm -i --init -e ENTSOE_PAT … sbudai/entsoeapi.mcp:latest` command, published through an HTTPS tunnel or reverse proxy. Then in ChatGPT open **Settings → Connectors → Advanced → Developer mode**, create a connector and enter the public URL of the bridge.

> The ChatGPT, Cursor, Windsurf and VS Code routes are not tested by the project, and menu names and file locations change between releases. A ChatGPT bridge exposes a server that spends *your* ENTSO-E token, so protect it with authentication and never publish it unauthenticated. If you only need a desktop client, the clients above that start a local command are the zero-bridge options.

------------------------------------------------------------------------

## Upgrading

The client configuration does not change between versions, only the image behind it does. Check what is new in [NEWS.md](NEWS.md), then follow the steps for your setup.

### Every upgrade

1.  Pull the new image (Podman: `podman pull docker.io/sbudai/entsoeapi.mcp:latest`):

    ``` bash
    docker pull sbudai/entsoeapi.mcp:latest
    ```

2.  **Shared container** (the recommended Step 3 entry, also used by the Codex `config.toml` block): a running `entsoeapi.mcp` container keeps using the *old* image, and new sessions attach to it. Stop it so that the next session recreates it from the new image (it also stops by itself 10 minutes after the last session ended):

    ``` bash
    docker stop entsoeapi.mcp
    ```

    **One container per session** (the `docker run --rm -i` entries): nothing to do, the next session starts from the new image.\
    **Native R**: reinstall the package, e.g. `git pull` in your clone, then `R CMD INSTALL /path/to/entsoeapi.mcp`, and restart R sessions that had it loaded.

3.  Restart your client, or start a new session, so it launches the server again; the config files and your token stay as they are.

4.  Check which version you got:

    ``` bash
    docker run --rm sbudai/entsoeapi.mcp:latest Rscript -e 'cat(as.character(packageVersion("entsoeapi.mcp")))'
    ```

### Upgrading to 0.7.1

0.7.1 fixes the disk cache for Docker Engine on Linux started with `--user "$(id -u):$(id -g)"` (the export setup): the server used to fall back to an in-memory cache and download the EIC tables again in every session. If your configuration has `--user`, remove the cache volume once after pulling, because a volume keeps the permissions it was created with:

``` bash
docker stop entsoeapi.mcp
docker volume rm entsoeapi-cache
```

Other setups need only the steps of every upgrade.

### Upgrading to 0.7.0

0.7.0 adds the `balancing` and `export_table` tools (32 in all) and requires entsoeapi 1.3.3; the client configuration stays as it is. Two one-off steps:

- **Clear the EIC cache volume once.** Earlier entsoeapi versions could store a *failed* download of an EIC code table in the `entsoeapi-cache` volume, which showed up as `argument "subset" is missing` errors. 0.7.0 no longer fails on such an entry, but area names could stay empty until it expires (up to a day). Remove the volume after stopping the container; the next session refills it:

  ``` bash
  docker stop entsoeapi.mcp
  docker volume rm entsoeapi-cache
  ```

- **Optional: mount an export folder** if you want `export_table` to save files on your computer; see [Exporting to CSV or Parquet](#exporting-to-csv-or-parquet). In the shared-container entry the mount goes into the `docker run -d …` part, so stop the container after changing it.

### Pinning a version and rolling back

`:latest` always follows the newest release. To upgrade only when you choose, use a version tag in the configuration instead, e.g. `sbudai/entsoeapi.mcp:v0.7.0` (the tags are listed on [Docker Hub](https://hub.docker.com/r/sbudai/entsoeapi.mcp/tags)). To roll back, put the previous tag in the configuration, run `docker stop entsoeapi.mcp` for the shared container, and restart your client.

------------------------------------------------------------------------

## Available tools (33)

The time-series tools return a compact envelope pointing at a cached
DuckDB table (`{table, rows, schema, preview, SQL hint}`). Use
`sql_query` to aggregate or join. EIC lookup tools and `get_news` return
CSV directly. All date parameters use **Central European time (CET/CEST)** and **YYYY-MM-DD format**.

### EIC lookup

| Tool | Description |
|----|----|
| `area_eic` | Bidding zones, control areas, member states — look up EIC codes by country name |
| `party_eic` | Market participants (TSOs, traders, etc.) |
| `all_approved_eic` | All approved EIC codes across all types |
| `resource_object_eic` | Generation units and other resource objects |
| `get_news` | Latest news and maintenance notices from ENTSO-E |

### Load

One tool with a `type` parameter:

| `type` value         | ENTSO-E dataset | Description                           |
|----------------------|-----------------|---------------------------------------|
| `actual` *(default)* | 6.1.A           | Actual total load                     |
| `day_ahead`          | 6.1.B           | Day-ahead total load forecast         |
| `week_ahead`         | 6.1.C           | Week-ahead total load forecast        |
| `month_ahead`        | 6.1.D           | Month-ahead total load forecast       |
| `year_ahead`         | 6.1.E           | Year-ahead total load forecast        |
| `margin`             | 8.1             | Year-ahead generation forecast margin |

### Generation

One tool (`gen_time_series`) with a `type` parameter:

| `type` value | ENTSO-E dataset | Description |
|----|----|----|
| `actual` *(default)* | 16.1.B&C | Actual generation per production type |
| `wind_solar` | 14.1.D | Wind and solar forecast; `process_type` `A01` day-ahead *(default)*, `A40` intraday, `A18` current |
| `day_ahead` | 14.1.C | Day-ahead aggregated generation forecast |
| `per_unit` | 16.1.A | Actual generation per generation unit *(slow)* |
| `storage` | 16.1.D | Hydro reservoir / water storage filling rate |

### Generation — installed capacity

One tool (`gen_capacity`) with a `per_unit` parameter:

| `per_unit` value    | ENTSO-E dataset | Description                      |
|---------------------|-----------------|----------------------------------|
| `FALSE` *(default)* | 14.1.A          | aggregate by production type     |
| `TRUE`              | 14.1.B          | individual production unit level |

### Market

| Tool | ENTSO-E dataset | Description |
|----|----|----|
| `energy_prices` | 12.1.D | Day-ahead / intraday market clearing prices |
| `intraday_prices` | 12.1.D | intraday market prices |
| `net_transfer_capacities` | 11.1 | NTC between two bidding zones |
| `day_ahead_commercial_sched` | 12.1.F | Day-ahead commercial schedules |
| `explicit_offered_transfer_capacities` | 11.1 | Explicit offered transfer capacities |
| `flow_based_allocations` | 11.1.B | Flow-based allocations for CWE/Core region |
| `congestion_income` | 12.1.E | Congestion income |
| `allocated_transfer_capacities_3rd_countries` | 12.1.H | Allocated transfer capacities on third-country borders |

### Transmission

| Tool | ENTSO-E dataset | Description |
|----|----|----|
| `cross_border_physical_flows` | 12.1.G | Physical cross-border flows |
| `total_commercial_sched` | 12.1.F | Total commercial schedules |
| `net_positions` | 12.1.E | Net positions |
| `forecasted_transfer_capacities` | 11.1 | Forecasted transfer capacities |

### Border capacity

One tool (`border_capacity`) with a `type` parameter. All types take `eic_in` and `eic_out`; the direction matters:

| `type` value | ENTSO-E dataset | Description |
|----|----|----|
| `implicit_offered` *(default)* | 11.1 | Capacity offered to market coupling, day-ahead or intraday (`contract_type`) |
| `continuous_offered` | 11.1 | Capacity offered to continuous intraday trading |
| `allocated` | 12.1.C | Already allocated capacity, per `contract_type` |
| `nominated` | 12.1.B | Nominated capacity: one series per contract type, not to be added up |
| `auction_revenue` | 12.1.A | Revenue of explicit auctions, per `contract_type` |
| `dc_link_limits` | 11.3 | Intraday limits of DC links. For France–Great Britain use `11Y0-0000-0265-K` for the British side |

### Congestion management

One tool (`congestion_management`) with a `type` parameter:

| `type` value | ENTSO-E dataset | Description |
|----|----|----|
| `redispatching_internal` *(default)* | 13.1.A | Internal redispatching in a control area (`eic`) |
| `redispatching_cross_border` | 13.1.A | Cross-border redispatching (`eic_in`, `eic_out`; direction matters) |
| `countertrading` | 13.1.B | Countertrading on a border (`eic_in`, `eic_out`) |
| `costs` | 13.1.C | Monthly costs of redispatching, countertrading and other congestion management (`eic`, optional `event_nature`) |

### Outages

| Tool | ENTSO-E dataset | Description |
|----|----|----|
| `outages_gen_units` | 15.1.A&B | Unavailability of generation units |
| `outages_prod_units` | 15.1.C&D | Unavailability of production units |
| `outages_transmission_grid` | 10.1.A&B | Unavailability in the transmission grid |

### Balancing

| Tool                  | ENTSO-E dataset | Description                   |
|-----------------------|-----------------|-------------------------------|
| `imbalance_prices`    | 17.1.G          | Imbalance prices              |
| `imbalance_volumes`   | 17.1.H          | Imbalance volumes             |
| `contracted_reserves` | 17.1.B&C        | Contracted balancing reserves |

Plus one tool (`balancing`) with a `type` parameter. Area types take `eic`; border types take `eic_in` (acquiring) and `eic_out` (connecting). Types with a reserve choice default to the `process_type` shown.

| `type` value | ENTSO-E dataset | Description |
|----|----|----|
| `procured_capacity` *(default)* | GL EB 12.3.F | Procured balancing capacity (MW) and its price; `A51` aFRR, `A47` mFRR, `A52` FCR |
| `activated_prices` | 17.1.F | Prices of activated balancing energy and aFRR cross-border marginal prices; optional `business_type` |
| `current_state` | GL EB 12.3.A | Area control error, per minute (at most 100 days) |
| `aggregated_bids` | GL EB 12.3.E | Aggregated balancing energy bids; `A51` aFRR, `A47` mFRR, `A46` RR, ... |
| `financial` | 17.1.I | Monthly balancing expenses and income of the TSO |
| `fcr_total` | SO GL 187.2 | FCR total capacity of a synchronous area |
| `fcr_shares` | SO GL 187.2 | FCR share of an LFC block |
| `rr_frr_capacity` | SO GL 188.4 & 189.3 | Actual FRR (`A56`) or RR (`A46`) capacity |
| `rr_frr_sharing` | SO GL 190.1 | Sharing of RR and FRR capacity in a synchronous area; `eic`, optional `eic_in` / `eic_out`; `A51` aFRR, `A47` mFRR, `A46` RR |
| `bid_availability` | IF mFRR 9.9, aFRR 9.6 & 9.8 | Changes to bid availability; `business_type` (default `C46`) |
| `netted_volumes` | IF 3.10 | Imbalance netting volumes of an area (at most 1 day) |
| `exchanged_volumes` | IF 3.16 & 3.17 | aFRR (`A51`) / mFRR (`A60`, `A61`) exchanged volumes of an area (at most 1 day) |
| `border_volumes` | IF 3.10, 3.16 & 3.17 | Netted (`A63`) or exchanged volumes on one border (at most 1 day) |
| `border_capacity_limit` | IF 4.3 & 4.4 | Balancing capacity limits on a border; `A51` aFRR, `A47` mFRR, `A63` netting |

### Session DuckDB cache

| Tool | Description |
|----|----|
| `sql_query` | Run a SQL query (DuckDB dialect) against cached tables. Returns CSV, capped at `max_rows` (default 100). Raise the cap for plotting (e.g. 800 for monthly hourly data); avoid values above 5000. |
| `list_tables` | List every cached table in this session with row counts and column schemas. |
| `describe_table` | Schema + row count + N sample rows for one named table. |
| `export_table` | Save a cached table, or a query result, as a CSV or Parquet file in your export folder. Returns only the file name, row and column counts and size, never the rows. See [Exporting to CSV or Parquet](#exporting-to-csv-or-parquet). |

Every time-series tool inserts its full result into an in-memory DuckDB
table and returns an envelope. The envelope tells the model — in every call — that statistics must be computed via `sql_query`, never from the
schema sample, and warns when several `TimeSeries` are stacked together
in one cached table. This is the real envelope for Austrian day-ahead
prices on 12 October 2026: one day of 15-minute prices, but 288 rows,
because the document holds classification sequence 2, sequence 1, and
sequence 1 again under a third `ts_mrid`. `<hash>` stands for the six
characters that the server derives from the arguments of the call, so
the same call always gets the same table:

    # table: energy_prices_<hash>
    # rows: 288
    # columns: ts_in_domain_name VARCHAR, ts_out_domain_name VARCHAR, type VARCHAR, type_def VARCHAR, market_agreement_type VARCHAR, market_agreement_type_def VARCHAR, ts_auction_type VARCHAR, ts_auction_type_def VARCHAR, ts_business_type VARCHAR, ts_business_type_def VARCHAR, ts_time_interval_start TIMESTAMP, ts_time_interval_end TIMESTAMP, ts_mrid DOUBLE, ts_point_dt_start TIMESTAMP, ts_point_dt_start_cet TIMESTAMP, ts_point_price_amount DOUBLE, ts_currency_unit_name VARCHAR, ts_price_measure_unit_name VARCHAR, ts_classification_sequence_position DOUBLE
    # ------------------------------------------------------------
    # IMPORTANT - read before using this result:
    #   This is a CACHED TABLE, not a result set. The rows below
    #   are a SCHEMA SAMPLE only - they are NOT representative of
    #   the data, may omit other series, and MUST NOT be used for
    #   any analysis. NEVER compute averages, totals, min/max,
    #   counts, or any statistic from this sample.
    #   ALWAYS call sql_query(...) against the table named above
    #   for ANY aggregation, filter, statistic, or join.
    # ------------------------------------------------------------
    # time: ts_point_dt_start is UTC; ts_point_dt_start_cet is the same
    #   instant in Central European wall-clock time (CET/CEST, DST
    #   handled). Group by it for local days and hours; do not shift
    #   by a fixed INTERVAL.
    # WARNING: multiple series present in this table:
    #   ts_classification_sequence_position: 1, 2     (filter explicitly; do not assume one)
    #   ts_mrid: 1, 2, 3     (filter explicitly; do not assume one)
    # schema sample (5 of 288 rows; do not use for analysis):
    "ts_in_domain_name","ts_out_domain_name","type","type_def","market_agreement_type","market_agreement_type_def","ts_auction_type","ts_auction_type_def","ts_business_type","ts_business_type_def","ts_time_interval_start","ts_time_interval_end","ts_mrid","ts_point_dt_start","ts_point_dt_start_cet","ts_point_price_amount","ts_currency_unit_name","ts_price_measure_unit_name","ts_classification_sequence_position"
    "Austria","Austria","A44","Price Document","A01","Daily contract","A01","Implicit","A62","Spot price",2026-10-11 22:00:00,2026-10-12 22:00:00,1,2026-10-11 22:00:00,2026-10-12 00:00:00,195.36,"EUR","MWH",2
    "Austria","Austria","A44","Price Document","A01","Daily contract","A01","Implicit","A62","Spot price",2026-10-11 22:00:00,2026-10-12 22:00:00,1,2026-10-11 22:15:00,2026-10-12 00:15:00,190.12,"EUR","MWH",2
    "Austria","Austria","A44","Price Document","A01","Daily contract","A01","Implicit","A62","Spot price",2026-10-11 22:00:00,2026-10-12 22:00:00,1,2026-10-11 22:30:00,2026-10-12 00:30:00,178.49,"EUR","MWH",2
    "Austria","Austria","A44","Price Document","A01","Daily contract","A01","Implicit","A62","Spot price",2026-10-11 22:00:00,2026-10-12 22:00:00,1,2026-10-11 22:45:00,2026-10-12 00:45:00,178.24,"EUR","MWH",2
    "Austria","Austria","A44","Price Document","A01","Daily contract","A01","Implicit","A62","Spot price",2026-10-11 22:00:00,2026-10-12 22:00:00,1,2026-10-11 23:00:00,2026-10-12 01:00:00,190,"EUR","MWH",2
    # suggested query: SELECT date_trunc('week', ts_point_dt_start_cet) AS wk, ts_classification_sequence_position, ts_mrid, AVG(ts_point_price_amount) FROM energy_prices_<hash> GROUP BY 1, 2, 3 ORDER BY 1, 2, 3

Note that `ts_point_dt_start` is UTC (22:00 UTC is midnight in Vienna in
summer), while `ts_point_dt_start_cet` holds the same instant in Central
European wall-clock time, with daylight saving applied. The server
computes it in R because the sandboxed DuckDB cannot load its time-zone
extension, and a fixed `+ INTERVAL 2 HOUR` shift is wrong on changeover
days. The sample rows show only sequence 2, so the model should filter
first,
e.g. `WHERE ts_classification_sequence_position = 1 AND ts_mrid = 2`,
then group by `ts_point_dt_start_cet`.

The cache lives for the lifetime of one client session (its own MCP server process). Identical queries within a session reuse the same table
— no second API hit.

The database is sandboxed: SQL cannot read or write files, reach the
network, install extensions, or change settings, and its memory is
capped at 1 GB (override with `-e ENTSOEAPI_MCP_DB_MEMORY=2GB`).

**Example workflow** the model would run for *“Weekly average German load
for January 2024”*:

1.  `area_eic(query = "Germany")` — resolve EIC code
2.  `load(eic = "10Y1001A1001A83F", period_start = "2024-01-01", period_end = "2024-02-01")`
    — envelope with `table = load_actual_<hash>`
3.  `sql_query(sql = "SELECT date_trunc('week', ts_point_dt_start_cet) AS wk, AVG(ts_point_quantity)::INT AS avg_mw FROM load_actual_<hash> GROUP BY 1 ORDER BY 1")`
    — 5 weekly rows instead of 2,976 quarter-hourly rows

------------------------------------------------------------------------

## Exporting to CSV or Parquet

When you want the data itself rather than an answer, ask for a file: *"Save the 2025 day-ahead prices of DE-LU as a Parquet file."* The model calls `export_table`, which writes the cached table (or the result of a query on it) to a file and returns only its name, row and column counts and size, so even a year of 15-minute data never passes through the context window. CSV opens in any spreadsheet; Parquet is smaller and keeps the column types, for Python, R, DuckDB or Power BI.

The server writes to `/home/mcp/export` inside the container. Mount a folder of your computer there by adding a `-v` option to the `docker run` part of your client configuration (Step 3):

| Setup | Add to `docker run` |
|----|----|
| Docker Desktop on macOS | `-v ~/entsoe-exports:/home/mcp/export` |
| Docker Desktop on Windows | `-v C:\Users\<you>\entsoe-exports:/home/mcp/export` (in JSON: `"-v", "C:\\Users\\<you>\\entsoe-exports:/home/mcp/export"`) |
| Docker Engine on Linux | the `-v` as on macOS, plus `--user "$(id -u):$(id -g)"` so the server may write to your folder |
| Podman (rootless) | `-v ~/entsoe-exports:/home/mcp/export:Z` plus `--userns=keep-id:uid=999,gid=999` |
| Native R (any system) | no mount; set `ENTSOEAPI_MCP_EXPORT_DIR` to a folder, e.g. `C:/Users/<you>/entsoe-exports` |

On SELinux systems (Fedora, RHEL) end the `-v` option with `:Z` for Docker too, so the container may write to the folder. `~` and `$(id -u)` are expanded only by a shell, as in the `sh -c` entry of Step 3; where the client runs `docker` directly, write the full path (e.g. `/home/<you>/entsoe-exports`). `/home/mcp/export` is a path inside the container, which is Linux on every system, so it stays the same on Windows. Create the folder first. Without a mount the tool says that export is not set up, so nothing is written where you cannot reach it. Export never weakens the sandbox of `sql_query`: the files are written by a separate DuckDB connection that may write to the export folder only. In the shared-container setup, run `docker stop entsoeapi.mcp` after changing the options, so the next session recreates the container with them.

## Tips for good results

- **Always call `area_eic` first** to resolve a country name to its EIC
  code before querying data. Many countries have multiple bidding zones
  (e.g. Norway has NO1–NO5).
- **Fetch generously, aggregate via SQL.** The 100-row cap only applies
  to `sql_query` output — the cached DuckDB table holds the full result.
  Fetch a month or year of data once, then aggregate down to weekly /
  daily values via `sql_query(...)`.
- **For generation time-series**, omit `gen_type` to get all production
  types, or filter with codes like `B16` (Solar) or `B18` (Wind
  offshore).
- **Never accept synthetic values.** Every data-fetching tool explicitly
  instructs the LLM not to generate synthetic data when a live ENTSO-E
  tool is available. If the model produces values without calling a tool, ask it to retry using the appropriate tool.

The server also sends these rules to the client as its MCP
`instructions` when a session starts, so the model sees the workflow
(EIC first, fetch once, aggregate with `sql_query`) before its first
tool call.

## Agent skill

[`inst/skills/entsoe-market-data/SKILL.md`](inst/skills/entsoe-market-data/SKILL.md)
is an [Agent Skill](https://agentskills.io) that teaches an agent when
and how to use this server: picking the right EIC per dataset, reading
the cache envelope, writing the `sql_query` step, and the common
pitfalls (several series in one table, UTC versus local timestamps). It needs the MCP server above to be connected, and a client that supports Agent Skills. Most load a skill from a skills folder: for example, Claude Code from `~/.claude/skills/` (or a project's `.claude/skills/`) and Codex from `~/.codex/skills/`; in Claude Desktop, upload it as a zip under **Settings → Customize → Skills**. In an R installation it is at
`system.file("skills", "entsoe-market-data", package = "entsoeapi.mcp")`.

## Data notes

- **Timezone**: All dates are interpreted in Central European time (`Europe/Brussels`: CET, UTC+1, in winter and CEST, UTC+2, in summer) regardless of your local time zone. Cached
  tables keep point timestamps in UTC (`ts_point_dt_start`) and add a
  Central European wall-clock copy (`ts_point_dt_start_cet`) for
  grouping by local day or hour.
- **Resolution**: Load and generation data is typically at 15-minute or
  1-hour intervals
- **Row cap**: The time-series tools store their **full result** in
  DuckDB — no row cap at the fetch stage. The cap applies to `sql_query`
  output (default 100 rows) to keep aggregated results compact; raise
  `max_rows` explicitly when you need raw rows for plotting (e.g. 800
  for a month of hourly data). A truncation notice is appended when
  output is cut.
- **Max range**: Most time-series tools accept up to 1 year per query
- **EIC codes**: Use `area_eic` to resolve country or zone names to EIC
  codes before querying data

------------------------------------------------------------------------

## Alternative: native R (no Docker)

If you already have R ≥ 4.2.0 installed:

``` bash
# Install dependencies
Rscript -e "install.packages('pak'); pak::pkg_install(c('krose/entsoeapi', 'posit-dev/mcptools', 'ellmer', 'lubridate', 'jsonlite'))"

# Install this package
R CMD INSTALL /path/to/entsoeapi.mcp
```

Then in `claude_desktop_config.json`:

``` json
{
  "mcpServers": {
    "entsoe": {
      "command": "Rscript",
      "args": ["-e", "entsoeapi.mcp::run()"],
      "env": {
        "ENTSOE_PAT": "your-entsoe-api-token-here"
      }
    }
  }
}
```

------------------------------------------------------------------------

## Building from source

``` bash
git clone https://github.com/sbudai/entsoeapi.mcp.git
cd entsoeapi.mcp

# Build the Docker image
docker build -t sbudai/entsoeapi.mcp:latest .

# Verify the server starts and responds to MCP initialize
echo '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18","capabilities":{},"clientInfo":{"name":"test","version":"0"}}}' \
  | docker run --rm -i -e ENTSOE_PAT=test sbudai/entsoeapi.mcp:latest
```

The image is built in two stages:
[`rocker/r-ver`](https://rocker-project.org) installs the pre-built
Linux binaries from [Posit Public Package
Manager](https://packagemanager.posit.co), then R and the packages are
copied onto a plain `ubuntu:noble` together with only the shared
libraries they link against (~230 MB instead of ~1.8 GB). It runs as a
non-root `mcp` user. Override the R version with
`--build-arg R_VERSION=4.6.1`.

------------------------------------------------------------------------

## Testing

The package ships with **191 unit tests** that exercise every tool
wrapper, every dispatch branch, and every utility — yielding **98% line
coverage** across `R/run.R`, `R/tools.R`, `R/utils.R`, and `R/db.R`.

Run the suite locally:

``` r
# Plain run (fast)
pkgload::load_all()
testthat::test_dir("tests/testthat")

# With coverage report
covr::package_coverage() |> covr::report()
```

Tests are network-free: every `entsoeapi::*` call is mocked at the
package’s *imports environment* via a small `.with_imp_bindings()`
helper, and `safe_to_csv()` is mocked in the namespace via
`testthat::with_mocked_bindings(.package = "entsoeapi.mcp")`. This lets
the suite run in CI without an `ENTSOE_PAT` token and without hitting
the Transparency Platform.

------------------------------------------------------------------------

## Repository structure

    entsoeapi.mcp/
    ├── Dockerfile            # Self-contained runtime image
    ├── DESCRIPTION           # Package metadata and dependencies
    ├── NAMESPACE             # Exported functions (generated by roxygen2)
    ├── LICENSE               # MIT
    ├── NEWS.md               # What has changed in each version
    ├── README.md             # GitHub standard version of README.Rmd
    ├── README.Rmd            # Comprehensive introduction of the project
    ├── RELEASE_CHECKLIST     # What to check during launching a new version
    ├── R/
    |   ├── run.R             # Entry point: run() → mcp_server(tools = all_tools()), server instructions
    |   ├── tools.R           # All 33 ellmer::tool() definitions
    |   ├── utils.R           # parse_date(), slim_ts(), safe_to_csv(), safe_to_cache()
    |   └── db.R              # In-memory DuckDB singleton + sql_query / list / describe / export helpers
    ├── tests
    |   ├── testthat.R        # Test framework helper
    |   └── testthat
    |       ├── test-run.R    # Unit tests of run.R (19 tests)
    |       ├── test-tools.R  # Unit tests of tools.R (93 tests)
    |       ├── test-utils.R  # Unit tests of utils.R (24 tests)
    |       └── test-db.R     # Unit tests of db.R (55 tests)
    ├── inst
    |   └── skills
    |       └── entsoe-market-data
    |           └── SKILL.md  # Agent Skill: how an agent should use this server
    ├── man
    |   └── run.Rd            # Documentation of functions in R/run.R
    └── .github/
        ├── pull_request_template.md
        └── ISSUE_TEMPLATE
           ├── bug_report.md
           └── feature_request.md

### Token budget design

Tool results from the time-series tools are inserted into an
in-process **DuckDB** (in-memory, per session) and the LLM gets a
compact envelope back — table name, row count, column schema, a 5-row
preview, and an SQL hint. The LLM then issues SQL via `sql_query` to
aggregate, filter, or join inside the container, so only the
*aggregated* result ever reaches the prompt context. `slim_ts()` still
drops constant metadata columns before insertion to save memory and
preview tokens. The EIC lookup tools and `get_news` keep their
direct-CSV path because they’re small and interactive.

------------------------------------------------------------------------

## Requirements

- R ≥ 4.2.0
- [`entsoeapi`](https://github.com/krose/entsoeapi) (GitHub)
- [`mcptools`](https://github.com/posit-dev/mcptools) (GitHub)
- `ellmer`, `lubridate`, `jsonlite`, `duckdb`, `DBI`, `rlang` (CRAN)

------------------------------------------------------------------------

## License

MIT © Sándor Budai. See [LICENSE](LICENSE).

The underlying data is provided by [ENTSO-E](https://www.entsoe.eu)
under their [terms of
use](https://transparencyplatform.zendesk.com/hc/en-us/articles/40921911218961-Legal-Terms-and-Conditions).
