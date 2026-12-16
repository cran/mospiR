test_that("list_datasets fetches public catalog, caches it, and searches across columns", {
  withr::local_envvar(MOSPI_KEY = "", MOSPI_API_KEY = "", MOSPI_CACHE = "", MOSPI_CACHE_DIR = "")
  withr::local_options(mospiR.cache = FALSE)
  mospiR:::.clear_cache()
  withr::defer(mospiR:::.clear_cache())

  calls <- 0L
  fake_catalog <- list(result = list(
    total = "3",
    limit = "500",
    rows = list(
      list(id = "10", idno = "DDI-IND-NSO-ASI-2020-21", title = "Annual Survey 2020-21", repo_title = "Annual Survey of Industries"),
      list(id = "206", idno = "DDI-IND-CSO-PLFS-2020-21", title = "Periodic Labour Force Survey", repo_title = "PLFS"),
      list(id = "310", idno = "DDI-IND-NSO-HCES-2023-24", title = "Household Consumption Expenditure", repo_title = "HCES")
    )
  ))

  local_mocked_bindings(.fetch_catalog_page = function(page, page_size = 500L) {
    calls <<- calls + 1L
    fake_catalog
  })

  # Works with no API key and sorts newest id first
  all_ds <- list_datasets()
  expect_equal(calls, 1L)
  expect_equal(all_ds$id, c("310", "206", "10"))

  # Uses session cache on subsequent queries
  asi <- list_datasets(query = "ASI")
  expect_equal(calls, 1L)
  expect_equal(asi$idno, "DDI-IND-NSO-ASI-2020-21")

  # Matches idno and repo_title as well as title
  hces <- list_datasets(query = "hces")
  expect_equal(hces$id, "310")

  # Zero matches preserves columns
  none <- list_datasets(query = "no-such-survey")
  expect_equal(nrow(none), 0L)
  expect_true("idno" %in% names(none))

  # refresh = TRUE refetches
  list_datasets(refresh = TRUE)
  expect_equal(calls, 2L)
})

test_that("list_datasets falls back to /listdatasets when catalog/search fails and api_key is given", {
  withr::local_envvar(MOSPI_CACHE = "", MOSPI_CACHE_DIR = "")
  withr::local_options(mospiR.cache = FALSE)
  mospiR:::.clear_cache()
  withr::defer(mospiR:::.clear_cache())

  local_mocked_bindings(
    .fetch_catalog_page = function(page, page_size = 500L) NULL,
    .fetch_page = function(api_key, page) {
      expect_equal(api_key, "my-key")
      list(result = list(
        total = "1",
        limit = "15",
        rows = list(list(id = "5", idno = "DDI-5", title = "Fallback Survey"))
      ))
    }
  )

  df <- list_datasets("my-key")
  expect_equal(df$idno, "DDI-5")
})

test_that("list_datasets does not cache incomplete multi-page fetches", {
  withr::local_envvar(MOSPI_CACHE = "", MOSPI_CACHE_DIR = "")
  withr::local_options(mospiR.cache = FALSE)
  mospiR:::.clear_cache()
  withr::defer(mospiR:::.clear_cache())

  local_mocked_bindings(.fetch_catalog_page = function(page, page_size = 500L) {
    if (page == 1L) {
      list(result = list(total = "4", limit = "2", rows = list(list(id = "1", title = "A"))))
    } else {
      NULL
    }
  })

  expect_message(res <- list_datasets(), "incomplete")
  expect_null(res)
  expect_length(ls(envir = mospiR:::.mospi_cache), 0L)
})

test_that("list_datasets validates page argument", {
  expect_message(expect_null(list_datasets(page = 0)), "positive")
  expect_message(expect_null(list_datasets(page = "abc")), "positive")
})

test_that("get_metadata parses public study metadata by idno and numeric id", {
  mospiR:::.clear_cache()
  on.exit(mospiR:::.clear_cache(), add = TRUE)

  local_mocked_bindings(
    .fetch_catalog_page = function(page, page_size = 500L) {
      list(result = list(
        total = "1",
        limit = "500",
        rows = list(list(id = "206", idno = "DDI-IND-CSO-PLFS-2020-21", title = "PLFS"))
      ))
    },
    .request_with_retry = function(url, api_key = NULL, ...) {
      expect_null(api_key)
      expect_match(url, "/catalog/DDI-IND-CSO-PLFS-2020-21$")
      httr2::response(
        200L,
        headers = list(`Content-Type` = "application/json"),
        body = charToRaw(paste0(
          '{"dataset":{"id":"206","idno":"DDI-IND-CSO-PLFS-2020-21",',
          '"title":"PLFS 2020-21","year_start":2020,"year_end":2021,',
          '"nation":"India","repositoryid":"PLFS","varcount":332,',
          '"total_views":1000,"total_downloads":500,"data_access_type":"public",',
          '"metadata":{"study_desc":{"study_info":{"abstract":"Labour force survey."}}}}}'
        ))
      )
    }
  )

  m1 <- get_metadata("DDI-IND-CSO-PLFS-2020-21")
  expect_s3_class(m1, "mospi_metadata")
  expect_equal(m1$id, "206")
  expect_equal(m1$variables, 332L)
  expect_equal(m1$abstract, "Labour force survey.")
  expect_output(print(m1), "PLFS 2020-21")

  # Numeric id resolves through catalog
  m2 <- get_metadata(206)
  expect_equal(m2$idno, "DDI-IND-CSO-PLFS-2020-21")
})

test_that("list_files uses default env API key and URL-encodes dataset_id", {
  withr::local_envvar(MOSPI_KEY = "env-key")
  seen_url <- NULL
  seen_key <- NULL
  local_mocked_bindings(.request_with_retry = function(url, api_key = NULL, ...) {
    seen_url <<- url
    seen_key <<- api_key
    httr2::response(
      200L,
      body = charToRaw('{"files":[{"name":"a.zip","base64":"YQ==","size":"1 KB"}]}')
    )
  })

  files <- list_files("DDI WITH SPACE")
  expect_equal(seen_key, "env-key")
  expect_match(seen_url, "DDI%20WITH%20SPACE/fileslist$")
  expect_equal(files$name, "a.zip")
})
