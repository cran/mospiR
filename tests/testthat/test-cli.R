test_that("mospi_cli_path resolves the executable script", {
  p <- mospi_cli_path()
  expect_true(nzchar(p))
  expect_true(file.exists(p))
})

test_that("CLI help, version, and unknown command exit cleanly", {
  expect_output(code_h <- mospiR:::.cli_main(c("--help")), "Usage: mospi")
  expect_equal(code_h, 0L)

  expect_output(code_v <- mospiR:::.cli_main(c("--version")), "mospiR")
  expect_equal(code_v, 0L)

  expect_message(code_bad <- mospiR:::.cli_main(c("nonexistent")), "Unknown command")
  expect_equal(code_bad, 1L)
})

test_that("CLI key=value parser types *_code as integer and preserves years/leading zeros", {
  kv <- mospiR:::.cli_parse_kv_pairs(c(
    "indicator_code=1",
    "base_year=2012",
    "state_code=07",
    "year=PLFS 2024",
    "limit=50"
  ))
  expect_identical(kv$indicator_code, 1L)
  expect_identical(kv$base_year, "2012")
  expect_identical(kv$state_code, "07")
  expect_identical(kv$year, "PLFS 2024")
  expect_identical(kv$limit, 50L)
})

test_that("CLI ddi, vars, read, and manifest subcommands run offline end-to-end", {
  skip_if_not_installed("xml2")
  xml_path <- system.file("extdata", "sample-ddi.xml", package = "mospiR")
  txt_path <- system.file("extdata", "sample-microdata.txt", package = "mospiR")
  out_dir <- withr::local_tempdir()

  # ddi summary
  expect_output(
    expect_equal(mospiR:::.cli_main(c("ddi", xml_path)), 0L),
    "Synthetic Household Survey Example"
  )

  # vars -> json
  vars_json <- capture.output(
    code <- mospiR:::.cli_main(c("vars", xml_path, "maharashtra", "--in-values", "--format", "json"))
  )
  expect_equal(code, 0L)
  parsed <- jsonlite::fromJSON(paste(vars_json, collapse = "\n"))
  expect_equal(parsed$name, "state_code")

  # read -> labelled CSV file
  out_csv <- file.path(out_dir, "out.csv")
  code_r <- mospiR:::.cli_main(c(
    "read", txt_path, "--ddi", xml_path, "--file", "households",
    "--apply-decimals", "--label", "--out", out_csv
  ))
  expect_equal(code_r, 0L)
  df <- utils::read.csv(out_csv, stringsAsFactors = FALSE)
  expect_equal(df$state_code, c("Delhi", "Maharashtra", "Delhi", "Maharashtra"))
  expect_equal(df$mpce[1], 125.5)

  # manifest write & verify (exit 0 when ok, exit 1 when modified)
  capture.output(expect_equal(mospiR:::.cli_main(c("manifest", "write", out_dir, "--dataset", "DDI-1")), 0L))
  capture.output(expect_equal(mospiR:::.cli_main(c("manifest", "verify", out_dir)), 0L))
  writeLines("tampered", out_csv)
  capture.output(expect_equal(mospiR:::.cli_main(c("manifest", "verify", out_dir)), 1L))
})

test_that("CLI datasets and stats subcommands emit CSV and JSON cleanly", {
  local_mocked_bindings(
    list_datasets = function(...) data.frame(id = "1", idno = "DDI-1", title = "Survey", stringsAsFactors = FALSE),
    esankhyiki_datasets = function(...) data.frame(dataset = "CPI", name = "Consumer Price Index", description = "Prices", use_for = "Inflation", stringsAsFactors = FALSE),
    esankhyiki_data = function(dataset, filters, ...) {
      expect_equal(dataset, "CPI")
      expect_equal(filters$base_year, "2012")
      data.frame(year = 2025L, index = 198.5, stringsAsFactors = FALSE)
    }
  )

  csv_lines <- capture.output(
    code1 <- mospiR:::.cli_main(c("datasets", "--format", "csv"))
  )
  expect_equal(code1, 0L)
  expect_match(csv_lines[1], "idno")

  out_tsv <- file.path(withr::local_tempdir(), "cpi.tsv")
  code2 <- mospiR:::.cli_main(c("stats", "data", "CPI", "base_year=2012", "--out", out_tsv))
  expect_equal(code2, 0L)
  expect_equal(utils::read.delim(out_tsv)$index, 198.5)
})

test_that("CLI outputs Parquet and DuckDB files and requires --out for binary formats", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("DBI")
  skip_if_not(
    requireNamespace("nanoparquet", quietly = TRUE) ||
      requireNamespace("arrow", quietly = TRUE)
  )

  local_mocked_bindings(
    esankhyiki_data = function(dataset, filters, ...) {
      data.frame(year = 2025L, index = 198.5, stringsAsFactors = FALSE)
    }
  )

  expect_message(
    expect_equal(mospiR:::.cli_main(c("stats", "data", "CPI", "--format", "parquet")), 1L),
    "requires --out"
  )

  dir <- withr::local_tempdir()
  pq <- file.path(dir, "cpi.parquet")
  db <- file.path(dir, "stats.duckdb")

  expect_equal(mospiR:::.cli_main(c("stats", "data", "CPI", "--out", pq)), 0L)
  expect_true(file.exists(pq))

  expect_equal(mospiR:::.cli_main(c("stats", "data", "CPI", "--out", db, "--table", "cpi_tbl")), 0L)
  expect_equal(mospiR:::.cli_main(c("stats", "data", "CPI", "--out", db, "--table", "cpi_tbl", "--append")), 0L)

  con <- mospiR:::.duckdb_connect(db, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  expect_equal(nrow(DBI::dbReadTable(con, "cpi_tbl")), 2L)
})

test_that("rich UI table formats cleanly, respects --no-color, and writes ANSI-free text to --out", {
  df <- data.frame(
    portal = c("esankhyiki", "microdata"),
    id = c("PLFS", "DDI-IND-NSO-DTES-2025-26"),
    title = c("Periodic Labour Force Survey", "National Household Travel Survey July 2025-June 2026"),
    status = c("ok", "modified"),
    stringsAsFactors = FALSE
  )
  tbl <- mospiR:::.ui_table(df, styled = TRUE)
  plain <- cli::ansi_strip(tbl)
  expect_match(plain, "DDI-IND-NSO-DTES-2025-26", fixed = TRUE)
  expect_match(plain, "esankhyiki", fixed = TRUE)

  # --no-color produces zero ANSI escapes
  out_nc <- capture.output(code <- mospiR:::.cli_main(c("--help", "--no-color")))
  expect_equal(code, 0L)
  expect_equal(paste(out_nc, collapse = "\n"), cli::ansi_strip(paste(out_nc, collapse = "\n")))

  # --format table --out writes plain ANSI-free table
  out_txt <- withr::local_tempfile(fileext = ".txt")
  local_mocked_bindings(
    mospi_search = function(query, refresh = FALSE) df[, c("portal", "id", "title")]
  )
  expect_equal(mospiR:::.cli_main(c("search", "NHTS", "--format", "table", "--out", out_txt)), 0L)
  saved <- paste(readLines(out_txt), collapse = "\n")
  expect_equal(saved, cli::ansi_strip(saved))
  expect_match(saved, "DDI-IND-NSO-DTES-2025-26", fixed = TRUE)

  # Long idno is NEVER truncated even on 80-column terminals
  withr::local_envvar(COLUMNS = "80")
  long_df <- data.frame(
    portal = "microdata",
    id = "DDI-IND-MOSPI-NSSO-77Rnd-Sch18.2-January2019-December2019",
    title = "Debt and Investment 77th Round",
    collection = "Other Surveys",
    stringsAsFactors = FALSE
  )
  plain_narrow <- cli::ansi_strip(mospiR:::.ui_table(long_df, styled = TRUE))
  expect_match(plain_narrow, "DDI-IND-MOSPI-NSSO-77Rnd-Sch18.2-January2019-December2019", fixed = TRUE)
  expect_match(plain_narrow, "microdata", fixed = TRUE)
})

test_that("CLI download supports optional dir, single-match acronym resolution, and multi-match hints", {
  td <- withr::local_tempdir()
  old_wd <- setwd(td)
  withr::defer(setwd(old_wd))

  seen_calls <- list()
  local_mocked_bindings(
    list_datasets = function(query = NULL, ...) {
      if (identical(query, "NHTS")) {
        data.frame(
          idno = "DDI-IND-NSO-DTES-2025-26",
          title = "National Household Travel Survey",
          year_start = 2025L, year_end = 2026L,
          stringsAsFactors = FALSE
        )
      } else if (identical(query, "HCES") || identical(query, "DDI-IND-NSSO-66-SCHEDULE-1.0T")) {
        data.frame(
          idno = c("DDI-IND-NSSO-66-SCHEDULE-1.0T2", "DDI-IND-NSSO-66-SCHEDULE-1.0T1"),
          title = c("HCES Type 2", "HCES Type 1"),
          year_start = c(2009L, 2009L), year_end = c(2010L, 2010L),
          stringsAsFactors = FALSE
        )
      } else {
        data.frame()
      }
    },
    download_dataset = function(dataset_id, folder_path, ...) {
      seen_calls[[length(seen_calls) + 1L]] <<- list(id = dataset_id, dir = folder_path)
      if (dataset_id == "DDI-IND-NSSO-66-SCHEDULE-1.0T") {
        return(character(0))
      }
      file.path(folder_path, "a.zip")
    }
  )

  # Single-match acronym without dir -> resolves ID and defaults dir to ./<id>
  expect_message(
    expect_equal(mospiR:::.cli_main(c("download", "NHTS")), 0L),
    "Matched dataset: DDI-IND-NSO-DTES-2025-26"
  )
  expect_equal(seen_calls[[1L]]$id, "DDI-IND-NSO-DTES-2025-26")
  expect_equal(seen_calls[[1L]]$dir, "DDI-IND-NSO-DTES-2025-26")

  # Multi-match query shows full IDs and helpful example command
  expect_output(
    expect_message(
      expect_equal(mospiR:::.cli_main(c("download", "HCES")), 1L),
      "Found 2 matching"
    ),
    "DDI-IND-NSSO-66-SCHEDULE-1.0T2"
  )

  # Truncated ID prefix falls back to catalog suggestions
  expect_output(
    expect_message(
      expect_equal(mospiR:::.cli_main(c("download", "DDI-IND-NSSO-66-SCHEDULE-1.0T")), 1L),
      "DDI-IND-NSSO-66-SCHEDULE-1.0T2"
    ),
    "DDI-IND-NSSO-66-SCHEDULE-1.0T1"
  )
})
