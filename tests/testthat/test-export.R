test_that("export_data writes CSV, TSV, and JSON and flattens list columns", {
  dir <- withr::local_tempdir()
  df <- data.frame(
    state = c("07", "27"),
    val = c(10.5, 20.2),
    stringsAsFactors = FALSE
  )
  df$tags <- I(list(c("a", "b"), "c"))

  p_csv <- export_data(df, file.path(dir, "out.csv"))
  expect_true(file.exists(p_csv))
  r_csv <- utils::read.csv(p_csv, colClasses = c(state = "character"), stringsAsFactors = FALSE)
  expect_equal(r_csv$state, c("07", "27"))
  expect_equal(r_csv$tags, c("a;b", "c"))

  p_tsv <- export_data(df, file.path(dir, "out.tsv"))
  expect_true(file.exists(p_tsv))

  p_json <- export_data(df, file.path(dir, "out.json"))
  expect_true(file.exists(p_json))
  expect_equal(jsonlite::fromJSON(p_json)$val, c(10.5, 20.2))

  # overwrite = FALSE skips existing file
  expect_message(expect_null(export_data(df, p_csv, overwrite = FALSE)), "already exists")
})

test_that("export_data writes Apache Parquet files cleanly", {
  skip_if_not(
    requireNamespace("nanoparquet", quietly = TRUE) ||
      requireNamespace("arrow", quietly = TRUE)
  )
  dir <- withr::local_tempdir()
  df <- data.frame(
    state = c("07", "27"),
    sector = factor(c("Rural", "Urban")),
    mpce = c(125.5, 240.75),
    stringsAsFactors = FALSE
  )

  pq <- export_data(df, file.path(dir, "data.parquet"))
  expect_true(file.exists(pq))

  read_back <- if (requireNamespace("nanoparquet", quietly = TRUE)) {
    nanoparquet::read_parquet(pq)
  } else {
    as.data.frame(arrow::read_parquet(pq))
  }
  expect_equal(as.character(read_back$state), c("07", "27"))
  expect_equal(as.character(read_back$sector), c("Rural", "Urban"))
  expect_equal(read_back$mpce, c(125.5, 240.75))
})

test_that("export_data writes, overwrites, and appends DuckDB tables safely", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("DBI")
  dir <- withr::local_tempdir()
  db <- file.path(dir, "mospi.duckdb")

  df1 <- data.frame(id = 1:2, val = c(10, 20))
  df2 <- data.frame(id = 3:4, val = c(30, 40))

  out1 <- export_data(df1, db, table = "survey_a")
  expect_equal(out1, db)
  export_data(df2, db, table = "survey_a", overwrite = FALSE, append = TRUE)
  export_data(df1, db, table = "survey_b")

  con <- mospiR:::.duckdb_connect(db, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  expect_true(all(c("survey_a", "survey_b") %in% DBI::dbListTables(con)))
  a <- DBI::dbReadTable(con, "survey_a")
  expect_equal(a$id, 1:4)
  expect_equal(a$val, c(10, 20, 30, 40))

  # Reject conflicting overwrite + append
  expect_message(expect_null(export_data(df1, db, table = "x", overwrite = TRUE, append = TRUE)), "not both")
})

test_that("read_microdata, apply_labels, and esankhyiki_data support direct Parquet and DuckDB export", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("duckdb")
  skip_if_not_installed("DBI")
  skip_if_not(
    requireNamespace("nanoparquet", quietly = TRUE) ||
      requireNamespace("arrow", quietly = TRUE)
  )

  dir <- withr::local_tempdir()
  ddi <- read_ddi(system.file("extdata", "sample-ddi.xml", package = "mospiR"))
  txt <- system.file("extdata", "sample-microdata.txt", package = "mospiR")

  pq <- file.path(dir, "hh.parquet")
  db <- file.path(dir, "combined.duckdb")

  df <- read_microdata(txt, ddi = ddi, file = "households", apply_decimals = TRUE, output = pq)
  expect_true(file.exists(pq))
  expect_equal(nrow(df), 4L)

  lab <- apply_labels(df, ddi = ddi, file = "households", output = db, table = "hh_labelled")
  expect_equal(as.character(lab$state_code[1]), "Delhi")

  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    list(data = list(list(year = "2025", index = "198.5")), meta_data = list(totalPages = 1L))
  })
  cpi <- esankhyiki_data("CPI", output = db, table = "cpi_2025")
  expect_equal(cpi$index, 198.5)

  con <- mospiR:::.duckdb_connect(db, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  expect_true(all(c("hh_labelled", "cpi_2025") %in% DBI::dbListTables(con)))
  expect_equal(nrow(DBI::dbReadTable(con, "hh_labelled")), 4L)
  expect_equal(DBI::dbReadTable(con, "cpi_2025")$index, 198.5)
})
