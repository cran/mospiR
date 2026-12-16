test_that(".parse_mcp_response_body handles SSE and plain JSON envelopes", {
  sse <- paste(
    "event: message",
    'data: {"jsonrpc":"2.0","id":1,"result":{"content":[{"type":"text","text":"{\\"ok\\":true}"}]}}',
    "",
    sep = "\n"
  )
  env1 <- mospiR:::.parse_mcp_response_body(sse)
  expect_equal(env1$result$content[[1]]$text, '{"ok":true}')

  plain <- '{"jsonrpc":"2.0","id":1,"result":{"content":[{"type":"text","text":"{}"}]}}'
  env2 <- mospiR:::.parse_mcp_response_body(plain)
  expect_equal(env2$result$content[[1]]$text, "{}")
})

test_that("esankhyiki_datasets lists, caches, and filters aggregate datasets", {
  withr::local_envvar(MOSPI_CACHE = "", MOSPI_CACHE_DIR = "")
  withr::local_options(mospiR.cache = FALSE)
  mospiR:::.clear_cache()
  withr::defer(mospiR:::.clear_cache())

  calls <- 0L
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    expect_equal(tool_name, "list_datasets")
    calls <<- calls + 1L
    list(datasets = list(
      PLFS = list(name = "Periodic Labour Force Survey", description = "Jobs", use_for = "Employment"),
      CPI = list(name = "Consumer Price Index", description = "Retail prices", use_for = "Inflation")
    ))
  })

  ds <- esankhyiki_datasets()
  expect_equal(calls, 1L)
  expect_equal(ds$dataset, c("PLFS", "CPI"))

  # Uses session cache
  cpi <- esankhyiki_datasets(query = "inflation")
  expect_equal(calls, 1L)
  expect_equal(cpi$dataset, "CPI")

  # Refresh reloads
  esankhyiki_datasets(refresh = TRUE)
  expect_equal(calls, 2L)
})

test_that("esankhyiki_indicators flattens frequency-grouped, record-list, and option-map responses", {
  withr::local_envvar(MOSPI_CACHE = "", MOSPI_CACHE_DIR = "")
  withr::local_options(mospiR.cache = FALSE)
  mospiR:::.clear_cache()
  withr::defer(mospiR:::.clear_cache())
  # Frequency-grouped (PLFS style)
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    expect_equal(arguments$dataset, "PLFS")
    list(
      indicators_by_frequency = list(
        frequency_code_1_Annual = list(list(indicator_code = 1L, description = "LFPR")),
        frequency_code_2_Quarterly = list(list(indicator_code = 2L, description = "WPR"))
      ),
      `_note` = "Pass frequency_code to get_metadata."
    )
  })
  plfs <- esankhyiki_indicators("plfs")
  expect_s3_class(plfs, "mospi_esankhyiki_indicators")
  expect_equal(nrow(plfs), 2L)
  expect_equal(plfs$group, c("frequency_code_1_Annual", "frequency_code_2_Quarterly"))
  expect_output(print(plfs), "Pass frequency_code")

  # Option-map (CPI style)
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    list(data = list(base_year = list("2012", "2024"), level = list("Group", "Item")))
  })
  cpi <- esankhyiki_indicators("CPI")
  expect_equal(cpi$parameter, c("base_year", "base_year", "level", "level"))
  expect_equal(cpi$value, c("2012", "2024", "Group", "Item"))

  # Named list with indicator table (NAS style)
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    list(data = list(
      indicator = list(list(indicator_code = 1L, indicator_name = "GDP")),
      base_year = list("2011-12", "2022-23")
    ))
  })
  nas <- esankhyiki_indicators("NAS")
  expect_equal(nas$indicator_name, "GDP")
  expect_equal(unlist(attr(nas, "options")$base_year), c("2011-12", "2022-23"))
})

test_that("esankhyiki_filters parses filter tables and api_params", {
  withr::local_envvar(MOSPI_CACHE = "", MOSPI_CACHE_DIR = "")
  withr::local_options(mospiR.cache = FALSE)
  mospiR:::.clear_cache()
  withr::defer(mospiR:::.clear_cache())
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    expect_equal(tool_name, "get_metadata")
    expect_equal(arguments$indicator_code, 1L)
    list(
      dataset = "PLFS",
      filter_values = list(data = list(
        state = list(list(state_code = 99L, description = "All India")),
        year = list(list(year = "PLFS 2024"))
      )),
      api_params = list(list(name = "year", required = TRUE)),
      parameter_notes = "Use exact year string."
    )
  })

  f <- esankhyiki_filters("PLFS", indicator_code = 1L, frequency_code = 1L)
  expect_s3_class(f, "mospi_esankhyiki_filters")
  expect_equal(f$filters$state$state_code, 99L)
  expect_equal(f$params$name, "year")
  expect_output(print(f), "All India")
})

test_that("esankhyiki_data handles pagination, numeric coercion, empty objects, and empty results", {
  pages_seen <- integer(0)
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    expect_equal(tool_name, "get_data")
    p <- arguments$filters$page
    pages_seen <<- c(pages_seen, p)
    if (p == 1L) {
      list(
        data = list(list(state_code = "07", value = "65.7", religion = list())),
        meta_data = list(page = 1L, totalPages = 2L, totalRecords = 2L)
      )
    } else {
      list(
        data = list(list(state_code = "27", value = "-3.03", religion = list())),
        meta_data = list(page = 2L, totalPages = 2L, totalRecords = 2L)
      )
    }
  })

  df <- esankhyiki_data("PLFS", indicator_code = 1L, all_pages = TRUE, limit = 1L)
  expect_equal(pages_seen, c(1L, 2L))
  expect_equal(nrow(df), 2L)
  # Leading-zero code preserved as character; numeric values coerced to numeric; {} becomes NA
  expect_equal(df$state_code, c("07", "27"))
  expect_equal(df$value, c(65.7, -3.03))
  expect_true(all(is.na(df$religion)))
  expect_equal(attr(df, "meta_data")$totalPages, 2L)

  # Empty response prints troubleshooting message
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    list(data = list(), msg = "No Data Found", troubleshooting = "Check filter values.")
  })
  expect_message(empty <- esankhyiki_data("PLFS"), "Check filter values")
  expect_equal(nrow(empty), 0L)
})
