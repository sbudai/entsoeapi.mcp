testthat::test_that(
  desc = "all_tools() returns a list of 33 tool definitions",
  code = {
    tools <- entsoeapi.mcp:::all_tools()
    testthat::expect_type(object = tools, type = "list")
    testthat::expect_length(object = tools, n = 33L)
  }
)

testthat::test_that(
  desc = "all_tools() includes the four session DuckDB tools",
  code = {
    tools <- entsoeapi.mcp:::all_tools()
    names_vec <- vapply(
      X         = tools,
      FUN       = \(t) attr(x = t, which = "name") %||% "",
      FUN.VALUE = character(1L)
    )
    testthat::expect_true(object = "sql_query"      %in% names_vec)
    testthat::expect_true(object = "list_tables"    %in% names_vec)
    testthat::expect_true(object = "describe_table" %in% names_vec)
    testthat::expect_true(object = "export_table"   %in% names_vec)
  }
)

# test mute_stdout_tool()
# Helper: build a minimal ToolDef-like object matching ellmer's real class.
make_mock_tool <- function(fn = \(...) "result", extra_attrs = list()) {
  class(fn) <- c("ellmer::ToolDef", "function", "S7_object")
  attr(x = fn, which = "name") <- "mock_tool"
  attr(x = fn, which = "description") <- "A mock tool for testing"
  for (nm in names(extra_attrs)) attr(x = fn, which = nm) <- extra_attrs[[nm]]
  fn
}

testthat::test_that(
  desc = "mute_stdout_tool() preserves class and regular attributes",
  code = {
    tool  <- make_mock_tool()
    muted <- entsoeapi.mcp:::mute_stdout_tool(tool_def = tool)
    testthat::expect_equal(
      object = class(muted),
      expected = c("ellmer::ToolDef", "function", "S7_object")
    )
    testthat::expect_equal(
      object = attr(x = muted, which = "name"),
      expected = "mock_tool"
    )
    testthat::expect_equal(
      object = attr(x = muted, which = "description"),
      expected = "A mock tool for testing"
    )
  }
)

testthat::test_that(
  desc = paste(
    "mute_stdout_tool() does not copy srcref / srcfile / srcfilecopy",
    "from the original"
  ),
  code = {
    # These src attrs are set on the original tool, not on the wrapper.
    # R may attach its own srcref to the wrapper's body, but the original's
    # fake string values must not appear on the muted wrapper.
    tool <- make_mock_tool(
      extra_attrs = list(
        srcref      = "fake_srcref",
        srcfile     = "fake_srcfile",
        srcfilecopy = "fake_srcfilecopy"
      )
    )
    muted <- entsoeapi.mcp:::mute_stdout_tool(tool_def = tool)
    testthat::expect_false(
      object = identical(x = attr(muted, "srcref"), y = "fake_srcref")
    )
    testthat::expect_false(
      object = identical(x = attr(muted, "srcfile"), y = "fake_srcfile")
    )
    testthat::expect_false(
      object = identical(x = attr(muted, "srcfilecopy"), y = "fake_srcfilecopy")
    )
  }
)

testthat::test_that(
  desc = "mute_stdout_tool() wrapper returns the original function's value",
  code = {
    tool <- make_mock_tool(fn = \(...) 42L)
    muted <- entsoeapi.mcp:::mute_stdout_tool(tool_def = tool)
    testthat::expect_equal(object = muted(), expected = 42L)
  }
)

testthat::test_that(
  desc = paste(
    "run() calls mcp_server with all tools and session_tools = FALSE",
    "by default"
  ),
  code = {
    captured <- NULL
    fake_server <- \(tools, session_tools) {
      captured <<- list(tools = tools, session_tools = session_tools)
      invisible(NULL)
    }
    testthat::with_mocked_bindings(
      use_eic_disk_cache = \(...) invisible(NULL),
      mcp_server_with_instructions = \(...) fake_server,
      .package = "entsoeapi.mcp",
      {
        run()
      }
    )
    testthat::expect_false(object = captured$session_tools)
    testthat::expect_length(object = captured$tools, n = 33L)
  }
)

testthat::test_that(
  desc = "run() forwards session_tools = TRUE to mcp_server",
  code = {
    captured <- NULL
    fake_server <- \(tools, session_tools) {
      captured <<- list(tools = tools, session_tools = session_tools)
      invisible(NULL)
    }
    testthat::with_mocked_bindings(
      use_eic_disk_cache = \(...) invisible(NULL),
      mcp_server_with_instructions = \(...) fake_server,
      .package = "entsoeapi.mcp",
      {
        run(session_tools = TRUE)
      }
    )
    testthat::expect_true(object = captured$session_tools)
  }
)

testthat::test_that(
  desc = "run() wraps every tool with mute_stdout_tool()",
  code = {
    captured_tools <- NULL
    fake_server <- \(tools, session_tools) {
      captured_tools <<- tools
      invisible(NULL)
    }
    testthat::with_mocked_bindings(
      use_eic_disk_cache = \(...) invisible(NULL),
      mcp_server_with_instructions = \(...) fake_server,
      .package = "entsoeapi.mcp",
      {
        run()
      }
    )
    # Every element should be an ellmer ToolDef
    # (class preserved by mute_stdout_tool).
    classes <- vapply(
      X   = captured_tools,
      FUN = \(t) inherits(x = t, what = "ellmer::ToolDef"),
      FUN.VALUE = logical(1L)
    )
    testthat::expect_true(object = all(classes))
  }
)

# test use_eic_disk_cache()
testthat::test_that(
  desc = "use_eic_disk_cache() sets entsoeapi.cache_dir to a writable dir",
  code = {
    old <- options(entsoeapi.cache_dir = NULL)
    on.exit(options(old), add = TRUE)
    dir <- file.path(tempdir(), "eic-cache-ok")
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    res <- entsoeapi.mcp:::use_eic_disk_cache(cache_dir = dir)
    testthat::expect_identical(object = res, expected = dir)
    testthat::expect_identical(
      object = getOption("entsoeapi.cache_dir"),
      expected = dir
    )
    testthat::expect_true(object = dir.exists(dir))
  }
)

testthat::test_that(
  desc = "use_eic_disk_cache() keeps the memory cache for an empty dir",
  code = {
    old <- options(entsoeapi.cache_dir = NULL)
    on.exit(options(old), add = TRUE)
    res <- entsoeapi.mcp:::use_eic_disk_cache(cache_dir = "")
    testthat::expect_null(object = res)
    testthat::expect_null(object = getOption("entsoeapi.cache_dir"))
  }
)

testthat::test_that(
  desc = "use_eic_disk_cache() keeps the memory cache for an unusable dir",
  code = {
    old <- options(entsoeapi.cache_dir = NULL)
    on.exit(options(old), add = TRUE)
    # a regular file cannot serve as a cache directory
    blocker <- tempfile()
    file.create(blocker)
    on.exit(unlink(blocker), add = TRUE)
    res <- entsoeapi.mcp:::use_eic_disk_cache(
      cache_dir = file.path(blocker, "sub")
    )
    testthat::expect_null(object = res)
    testthat::expect_null(object = getOption("entsoeapi.cache_dir"))
  }
)

testthat::test_that(
  desc = "use_eic_disk_cache() respects a pre-set entsoeapi.cache_dir",
  code = {
    old <- options(entsoeapi.cache_dir = "/user/choice")
    on.exit(options(old), add = TRUE)
    res <- entsoeapi.mcp:::use_eic_disk_cache(cache_dir = tempdir())
    testthat::expect_identical(object = res, expected = "/user/choice")
    testthat::expect_identical(
      object = getOption("entsoeapi.cache_dir"),
      expected = "/user/choice"
    )
  }
)

# test mcp_server_with_instructions()
# The reply of `server` to an MCP initialize request. mcptools writes replies
# to the process' stdout, bypassing R's connections, so the function doing that
# is replaced in the server's private environment.
initialize_reply <- function(server, protocol_version = "2025-06-18") {
  request <- jsonlite::toJSON(
    x = list(
      jsonrpc = "2.0",
      id = 1L,
      method = "initialize",
      params = list(protocolVersion = protocol_version)
    ),
    auto_unbox = TRUE
  )
  private <- environment(server)
  private$cat_json <- \(x) private$test_reply <- x
  private$handle_message_from_client(as.character(request))
  private$test_reply$result
}

testthat::test_that(
  desc = "mcp_server_with_instructions() customizes the initialize reply",
  code = {
    server <- entsoeapi.mcp:::mcp_server_with_instructions(
      instructions = "hello"
    )
    testthat::expect_identical(
      object = formals(server),
      expected = formals(mcptools::mcp_server)
    )
    res <- initialize_reply(server = server)
    testthat::expect_identical(object = res$instructions, expected = "hello")
    testthat::expect_identical(
      object = res$serverInfo$name,
      expected = "entsoeapi.mcp"
    )
    # the capability flags still come from mcptools
    testthat::expect_true(object = "tools" %in% names(res$capabilities))
  }
)

testthat::test_that(
  desc = "mcp_server_with_instructions() leaves mcptools itself untouched",
  code = {
    before <- as.list(x = asNamespace("mcptools"), all.names = TRUE)
    server <- entsoeapi.mcp:::mcp_server_with_instructions(
      instructions = "hello"
    )
    after <- as.list(x = asNamespace("mcptools"), all.names = TRUE)
    testthat::expect_identical(object = after, expected = before)
    testthat::expect_no_match(
      object = mcptools:::capabilities()$instructions,
      regexp = "hello"
    )
    # both use the same mcptools state
    testthat::expect_identical(
      object = get(x = "the", envir = environment(server)),
      expected = mcptools:::the
    )
  }
)

testthat::test_that(
  desc = "mcp_server_with_instructions() adds none to old protocols",
  code = {
    server <- entsoeapi.mcp:::mcp_server_with_instructions(
      instructions = "hello"
    )
    res <- initialize_reply(server = server, protocol_version = "2024-11-05")
    testthat::expect_identical(
      object = res$protocolVersion,
      expected = "2024-11-05"
    )
    testthat::expect_null(object = res$instructions)
  }
)

testthat::test_that(
  desc = "mcp_server_with_instructions() falls back without capabilities()",
  code = {
    testthat::expect_identical(
      object = entsoeapi.mcp:::mcp_server_with_instructions(ns = new.env()),
      expected = mcptools::mcp_server
    )
  }
)

testthat::test_that(
  desc = "server_instructions mentions the core workflow tools",
  code = {
    text <- entsoeapi.mcp:::server_instructions
    for (tool_name in c("area_eic", "sql_query", "list_tables")) {
      testthat::expect_match(object = text, regexp = tool_name, fixed = TRUE)
    }
  }
)

testthat::test_that(
  desc = paste(
    "server_instructions explain the exclusive end date and the repeated",
    "October hour"
  ),
  code = {
    text <- entsoeapi.mcp:::server_instructions
    testthat::expect_match(object = text, regexp = "end date is exclusive")
    testthat::expect_match(object = text, regexp = "02:00 occurs twice")
  }
)


testthat::test_that(
  desc = "an optional argument sent as null takes its default",
  code = {
    tool <- make_mock_tool(
      fn = \(eic, type = "actual", gen_type = NULL) {
        paste(eic, type, is.null(gen_type))
      }
    )
    muted <- entsoeapi.mcp:::mute_stdout_tool(tool_def = tool)
    testthat::expect_equal(
      object = muted(eic = "X", type = NULL, gen_type = NULL),
      expected = "X actual TRUE"
    )
    testthat::expect_equal(object = muted("X", "margin"), "X margin TRUE")
    # a required one is still missed
    testthat::expect_match(
      object = muted(eic = NULL), regexp = '^# error: .*"eic" is missing'
    )
  }
)
