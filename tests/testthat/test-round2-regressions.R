test_that("compute_multiplier handles pre-combined weights, PLFS periods, HCES NSS/NSC, factors, NA, and 0-row frames", {
  # Pre-combined WGT_SS_Combined must NEVER be double-divided by 100/200
  df_pre <- data.frame(WGT_SS_Combined = c(250, 500), B3_q1 = c(4, 3))
  expect_message(w_pre <- compute_multiplier(df_pre, "nss"), "pre-combined")
  expect_equal(as.numeric(w_pre), c(250, 500))
  w_pre_p <- compute_multiplier(df_pre, "nss", person_weight = TRUE, verbose = FALSE)
  expect_equal(as.numeric(w_pre_p), c(1000, 1500))

  # PLFS period = "quarterly" and qtr_col = FALSE skip quarter division; single-quarter annual warns
  df_q1 <- data.frame(
    qtr_hhrv = c("Q1", "Q1"),
    mult_hhrv = c(40000, 40000),
    nss_hhrv = c(4, 2),
    nsc_hhrv = c(4, 4),
    no_qtr_hhrv = c(4, 4)
  )
  expect_warning(w_ann <- compute_multiplier(df_q1, "plfs", verbose = FALSE), "only 1 quarter")
  expect_equal(as.numeric(w_ann), c(100, 50))
  w_qtr <- compute_multiplier(df_q1, "plfs", period = "quarterly", verbose = FALSE)
  expect_equal(as.numeric(w_qtr), c(400, 200))
  w_noq <- compute_multiplier(df_q1, "plfs", qtr_col = FALSE, verbose = FALSE)
  expect_equal(as.numeric(w_noq), c(400, 200))

  # Single sub-sample mode divides by 100 even when NSS != NSC
  w_ss <- compute_multiplier(df_q1, "nss", subsample = TRUE, verbose = FALSE)
  expect_equal(as.numeric(w_ss), c(400, 400))

  # Pre-2022 HCES with NSS/NSC columns uses NSS == NSC rule
  df_hces_old <- data.frame(MLT = c(20000, 20000), NSS = c(4, 2), NSC = c(4, 4))
  expect_equal(as.numeric(compute_multiplier(df_hces_old, "hces", verbose = FALSE)), c(200, 100))

  # Factor inputs, NA/0/NSS>NSC, and invalid no_qtr return NA with warning
  df_fac <- data.frame(
    MULT = factor(c("20000", "40000", "10000", "30000")),
    NSS = factor(c("4", "2", "5", NA)),
    NSC = factor(c("4", "4", "4", "4"))
  )
  expect_warning(w_fac <- compute_multiplier(df_fac, "nss", verbose = FALSE), "invalid NSS/NSC")
  expect_equal(as.numeric(w_fac), c(200, 200, NA_real_, NA_real_))

  df_badq <- data.frame(MULT = c(20000, 20000), NSS = c(4, 4), NSC = c(4, 4), no_qtr = c(2, 0))
  expect_warning(w_badq <- compute_multiplier(df_badq, "plfs", verbose = FALSE), "non-positive no_qtr")
  expect_equal(as.numeric(w_badq), c(100, NA_real_))

  # 0-row data frame returns numeric(0) not logical(0)
  df0 <- data.frame(MULT = numeric(0), NSS = numeric(0), NSC = numeric(0))
  w0 <- compute_multiplier(df0, "nss", verbose = FALSE)
  expect_type(w0, "double")
  expect_length(w0, 0L)

  # Person-level table warning and explicit invalid column validation
  df_per <- data.frame(mult_perv1 = 10000, nss_perv1 = 4, nsc_perv1 = 4, hh_size = 5)
  expect_warning(compute_multiplier(df_per, "nss", person_weight = TRUE, verbose = FALSE), "person-level")
  expect_message(expect_null(compute_multiplier(df_pre, "nss", nss_col = "NONEXISTENT")), "was not found")
})

test_that("build_hhid covers PLFS perv1, HCES 2022-23/2023-24, empty strings, and validates inputs", {
  # PLFS perv1 with visit separation
  df_perv1 <- data.frame(
    qtr_perv1 = c("Q1", "Q2"),
    visit_perv1 = c(1, 2),
    b1q1_perv1 = c(10001, 10001),
    b1q15_perv1 = c(3, 3)
  )
  id_v <- build_hhid(df_perv1, verbose = FALSE)
  expect_equal(attr(id_v, "n_unique"), 2L)
  id_nov <- build_hhid(df_perv1, include_visit = FALSE, verbose = FALSE)
  expect_equal(attr(id_nov, "n_unique"), 1L)

  # HCES 2022-23 b1q1pt* schema
  df_hces <- data.frame(b1q1pt7 = c(501, 501), b1q1pt10 = c(1, 1), b1q1pt11 = c(2, 2), b1q1pt12 = c(1, 12))
  id_h <- build_hhid(df_hces, verbose = FALSE)
  expect_equal(as.character(id_h), c("5011201", "5011212"))

  # Blank strings become NA
  df_blank <- data.frame(FSU = c("101", ""), HH_No = c("1", "2"), stringsAsFactors = FALSE)
  expect_equal(as.character(build_hhid(df_blank, cols = c("FSU", "HH_No"))), c("1011", NA_character_))

  # Validates widths, sep, duplicate cols
  expect_message(expect_null(build_hhid(df_hces, cols = c("b1q1pt7", "b1q1pt7"))), "duplicate")
  expect_message(expect_null(build_hhid(df_hces, cols = "b1q1pt7", widths = 1.5)), "positive integer")
  expect_message(expect_null(build_hhid(df_hces, cols = "b1q1pt7", sep = NA_character_)), "non-NA")
})

test_that("mospi_states and standardize_states reflect Nov 2023 ISO codes, active flag, and MoSPI spellings", {
  st <- mospi_states()
  expect_true("active" %in% names(st))
  expect_equal(st$iso[st$code == "05"], "IN-UK")
  expect_equal(st$iso[st$code == "21"], "IN-OD")
  expect_equal(st$iso[st$code == "22"], "IN-CG")
  expect_equal(st$iso[st$code == "36"], "IN-TS")
  expect_equal(st$active[st$code %in% c("25", "26")], c(FALSE, FALSE))
  expect_true(st$active[st$code == "38"])

  # Accepts both current and legacy ISO codes, strips leading "The ", handles real MoSPI typos
  expect_equal(
    standardize_states(c(
      "IN-UK", "IN-UT", "IN-OD", "IN-OR", "IN-CG", "IN-CT", "IN-TS", "IN-TG",
      "The Dadra And Nagar Haveli And Daman And Diu",
      "Pondicheri", "Andaman & Nicober", "Chatisgarh", "Himachal Pardesh"
    ), to = "code"),
    c("05", "05", "21", "21", "22", "22", "36", "36", "38", "34", "35", "22", "02")
  )
  # "Total" must NOT silently map to All India
  expect_equal(standardize_states("Total", to = "code"), "Total")
  expect_message(expect_null(standardize_states("Delhi", to = "invalid")), "name")
})

test_that("esankhyiki_filters handles res$data and res$data[[1]] shapes and esankhyiki_data coerces suppressed cells", {
  withr::local_envvar(MOSPI_CACHE = "", MOSPI_CACHE_DIR = "")
  withr::local_options(mospiR.cache = FALSE)
  mospiR:::.clear_cache()
  withr::defer(mospiR:::.clear_cache())

  # CPI 2012 / HCES / ASI shape: res$data is a named list
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    list(
      data = list(
        state = list(list(state_code = 1L, name = "All India")),
        year = list(list(year = 2024L))
      ),
      `_next_step` = "Call get_data."
    )
  })
  f1 <- esankhyiki_filters("HCES", indicator_code = 1L)
  expect_equal(names(f1$filters), c("state", "year"))
  expect_equal(f1$next_step, "Call get_data.")

  # CPI 2024 shape: res$data is a length-1 array wrapping a named list
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    list(
      data = list(list(
        state = list(list(state_code = 1L, description = "All India")),
        division = list(list(division_code = 1L, description = "Food"))
      ))
    )
  })
  f2 <- esankhyiki_filters("CPI", base_year = "2024", level = "Group")
  expect_equal(names(f2$filters), c("state", "division"))

  # Suppressed cells ("-", "*", "NA") and thousands commas coerce to numeric with NAs
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    list(
      data = list(
        list(state_code = "07", value = "1,234.50", note = "-"),
        list(state_code = "27", value = "-", note = "-"),
        list(state_code = "33", value = ".5", note = "-")
      ),
      meta_data = list(page = 1L, totalPages = 1L, totalRecords = 3L)
    )
  })
  df <- esankhyiki_data("HCES", indicator_code = 3L)
  expect_type(df$value, "double")
  expect_equal(df$value, c(1234.5, NA_real_, 0.5))
  expect_type(df$note, "character")
  expect_type(df$state_code, "character")
})

test_that("apply_labels matches verbatim trimmed codes before normalized fallback", {
  skip_if_not_installed("xml2")
  ddi <- read_ddi(system.file("extdata", "sample-ddi.xml", package = "mospiR"))
  ddi$values <- rbind(
    ddi$values,
    data.frame(file_id = "F1", file = "households", name = "nic", value = c("01", "001"), label = c("Division 01", "Group 001"), stringsAsFactors = FALSE)
  )
  df <- data.frame(nic = c("01", "001", "1"), stringsAsFactors = FALSE)
  out <- apply_labels(df, ddi, file = "households")
  expect_equal(as.character(out$nic), c("Division 01", "Group 001", "Division 01"))
})

test_that("download URL keeps base64 '=' literal and encodes '/' only, and redirects strip API key cross-origin", {
  seen_urls <- character(0)
  has_key <- logical(0)
  local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      seen_urls <<- c(seen_urls, req$url)
      has_key <<- c(has_key, "X-API-KEY" %in% names(req$headers))
      if (length(seen_urls) == 1L) {
        httr2::response(302L, headers = list(Location = "https://cdn.other-host.example/file.pdf"))
      } else {
        if (!is.null(path)) writeBin(charToRaw("%PDF-1.4\ncontent"), path)
        httr2::response(200L, headers = list(`Content-Type` = "application/pdf"))
      }
    }
  )

  dir <- withr::local_tempdir()
  res <- suppressMessages(mospiR:::.download_one_file(
    "DDI-1", "doc.pdf", "Q29kZWxpc3QyMS5wZGY=", dir, "secret-key"
  ))
  expect_true(file.exists(res))
  # '=' MUST NOT be percent-encoded to %3D
  expect_match(seen_urls[1], "Q29kZWxpc3QyMS5wZGY=$")
  # First hop carried X-API-KEY, cross-origin second hop stripped it
  expect_equal(has_key, c(TRUE, FALSE))
})

test_that(".cache_filename avoids precision-loss collisions and MOSPI_CACHE=true enables disk cache", {
  keys <- paste0("catalog:key:", c("a", "b", "c", "d", "e"))
  fnames <- vapply(keys, mospiR:::.cache_filename, character(1))
  expect_equal(length(unique(fnames)), length(keys))

  cdir <- withr::local_tempdir()
  withr::local_envvar(MOSPI_CACHE = "true", MOSPI_CACHE_DIR = "")
  withr::local_options(mospiR.cache = FALSE)
  expect_true(mospiR:::.disk_cache_enabled())
})

test_that(".safe_filename rejects Windows reserved names and forbidden characters", {
  expect_null(suppressMessages(mospiR:::.safe_filename("CON.txt")))
  expect_null(suppressMessages(mospiR:::.safe_filename("NUL")))
  expect_null(suppressMessages(mospiR:::.safe_filename("bad:name.csv")))
  expect_null(suppressMessages(mospiR:::.safe_filename("trailing.")))
  expect_null(suppressMessages(mospiR:::.safe_filename("trailing ")))
})

test_that("read_layout_excel handles en-dash byte ranges, single byte 125, title banner, and Total row", {
  skip_if_not_installed("readxl")
  en_dash <- intToUtf8(0x2013L)
  fake_sheet <- data.frame(
    X1 = c("Variable Name and Byte Positions Layout", "Variable Name", "FSU", "Sector", "Weight", "Total"),
    X2 = c(NA, "Byte Position", paste0("1", en_dash, "5"), "125", "126-135", NA),
    X3 = c(NA, "Width", "5", "1", "10", "16"),
    X4 = c(NA, "Data Type", "Char", "Char", "Numeric", NA),
    X5 = c(NA, "Decimals", "0", "0", "2", NA),
    X6 = c(NA, "Description", "First stage unit", "Rural/Urban", "Multiplier", NA),
    stringsAsFactors = FALSE
  )
  f <- withr::local_tempfile(fileext = ".xlsx")
  writeLines("stub", f)

  local_mocked_bindings(
    read_excel = function(...) fake_sheet,
    .package = "readxl"
  )
  lay <- read_layout_excel(f)
  expect_equal(lay$name, c("FSU", "Sector", "Weight"))
  expect_equal(lay$start, c(1L, 125L, 126L))
  expect_equal(lay$end, c(5L, 125L, 135L))
  expect_equal(lay$numeric, c(FALSE, FALSE, TRUE))
  expect_equal(lay$decimals, c(0L, 0L, 2L))
  expect_equal(lay$label, c("First stage unit", "Rural/Urban", "Multiplier"))
})

test_that("streaming read_microdata locks numeric schema across dirty chunks and supports explicit format", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("DBI")

  f <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("A 100", "B 200", "C BAD", "D 400"), f)
  lay <- data.frame(name = c("id", "val"), start = c(1L, 3L), end = c(1L, 5L), numeric = c(FALSE, TRUE))

  dir <- withr::local_tempdir()
  db <- file.path(dir, "dirty.duckdb")
  expect_warning(
    out <- read_microdata(f, layout = lay, chunk_size = 2L, output = db, table = "t1", stream = TRUE),
    "coerced to NA during streaming"
  )
  expect_equal(out, db)
  con <- mospiR:::.duckdb_connect(db, read_only = TRUE)
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  tbl <- DBI::dbReadTable(con, "t1")
  expect_equal(tbl$val, c(100, 200, NA_real_, 400))

  # Explicit format override works in streaming mode
  out_dat <- file.path(dir, "out.dat")
  expect_warning(
    res_csv <- read_microdata(f, layout = lay, chunk_size = 2L, output = out_dat, format = "csv", stream = TRUE),
    "coerced to NA during streaming"
  )
  expect_equal(res_csv, out_dat)
  expect_equal(nrow(utils::read.csv(out_dat)), 4L)
})

test_that("XML entity scan blocks huge entity-bearing XML and .staging_is_safe rejects directory symlinks", {
  f_ent <- withr::local_tempfile(fileext = ".xml")
  writeLines(c("<!DOCTYPE lolz [<!ENTITY lol \"lol\">]>", "<codeBook/>"), f_ent)
  expect_true(mospiR:::.xml_has_entity_decl(f_ent))

  f_ok <- withr::local_tempfile(fileext = ".xml")
  writeLines("<codeBook/>", f_ok)
  expect_false(mospiR:::.xml_has_entity_decl(f_ok))

  # Symlink check on Unix
  if (.Platform$OS.type != "windows") {
    outside <- withr::local_tempdir()
    writeLines("secret", file.path(outside, "secret.txt"))
    stg <- withr::local_tempdir()
    file.symlink(outside, file.path(stg, "link_dir"))
    expect_false(mospiR:::.staging_is_safe(stg))
  }
})

test_that("mospi_sitrep tolerates corrupt .rds files in cache directory without reading them", {
  cdir <- withr::local_tempdir()
  withr::local_envvar(MOSPI_CACHE_DIR = cdir)
  writeLines("not-an-rds-file", file.path(cdir, "broken.rds"))
  expect_output(sr <- mospi_sitrep(), "mospi_sitrep")
  expect_equal(sr$cache$files, 1L)
  expect_true(sr$cache$bytes > 0)
})

test_that("mospi_search returns NULL when both portals fail and view_ddi escapes single quotes", {
  local_mocked_bindings(
    esankhyiki_datasets = function(...) NULL,
    list_datasets = function(...) NULL
  )
  expect_null(mospi_search("PLFS"))

  skip_if_not_installed("xml2")
  ddi <- read_ddi(system.file("extdata", "sample-ddi.xml", package = "mospiR"))
  ddi$title <- "India's <Survey>"
  html_path <- view_ddi(ddi, output = file.path(withr::local_tempdir(), "q.html"), browse = FALSE)
  txt <- paste(readLines(html_path), collapse = "\n")
  expect_match(txt, "India&#39;s &lt;Survey&gt;", fixed = TRUE)
})

test_that("CLI joins multi-word search, strips refresh in kv pairs, and preflights invalid format before API calls", {
  seen_query <- NULL
  api_called <- FALSE
  local_mocked_bindings(
    mospi_search = function(query, refresh = FALSE) {
      seen_query <<- query
      data.frame(portal = "esankhyiki", id = "CPI", title = "Consumer Price Index", collection = "Prices", stringsAsFactors = FALSE)
    },
    esankhyiki_data = function(...) {
      api_called <<- TRUE
      data.frame(x = 1)
    }
  )

  expect_output(expect_equal(mospiR:::.cli_main(c("search", "consumer", "price")), 0L), "CPI")
  expect_equal(seen_query, "consumer price")

  # Invalid --format / missing --out for parquet fails BEFORE calling esankhyiki_data()
  expect_message(
    expect_equal(mospiR:::.cli_main(c("stats", "data", "CPI", "--format", "parquet")), 1L),
    "requires --out"
  )
  expect_false(api_called)
})

test_that("catalog search resolves survey acronyms (NHTS, AIDIS, HCES) and multi-word queries", {
  withr::local_envvar(MOSPI_CACHE = "", MOSPI_CACHE_DIR = "")
  withr::local_options(mospiR.cache = FALSE)
  mospiR:::.clear_cache()
  withr::defer(mospiR:::.clear_cache())

  fake_cat <- list(result = list(
    total = "3",
    limit = "500",
    rows = list(
      list(id = "310", idno = "DDI-IND-NSO-DTES-2025-26", title = "National Household Travel Survey July 2025-June 2026", repo_title = "Other Surveys"),
      list(id = "83", idno = "DDI-IND-MOSPI-NSSO-62Rnd-Sch1.0-2005-06", title = "Household Consumer Expenditure, July 2005 - June 2006", repo_title = "NSS"),
      list(id = "42", idno = "DDI-IND-MOSPI-NSSO-77Rnd-Sch18.2-2019", title = "Debt and Investment 77th Round 2019", repo_title = "NSS")
    )
  ))
  local_mocked_bindings(.fetch_catalog_page = function(page, page_size = 500L) fake_cat)

  expect_equal(list_datasets(query = "NHTS")$idno, "DDI-IND-NSO-DTES-2025-26")
  expect_equal(list_datasets(query = "HCES 2005")$idno, "DDI-IND-MOSPI-NSSO-62Rnd-Sch1.0-2005-06")
  expect_equal(list_datasets(query = "AIDIS")$idno, "DDI-IND-MOSPI-NSSO-77Rnd-Sch18.2-2019")
  expect_equal(list_datasets(query = "national travel")$idno, "DDI-IND-NSO-DTES-2025-26")
})
