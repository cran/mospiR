test_that("persistent disk cache reads, writes, inspects, and clears cleanly", {
  cdir <- withr::local_tempdir()
  withr::local_envvar(MOSPI_CACHE_DIR = cdir, MOSPI_CACHE = "")
  withr::local_options(mospiR.cache = TRUE, mospiR.cache_ttl = 3600)
  mospi_cache_clear(memory = TRUE, disk = TRUE)
  withr::defer(mospi_cache_clear(memory = TRUE, disk = TRUE))

  expect_equal(mospi_cache_dir(), cdir)
  expect_equal(nrow(mospi_cache_info()), 0L)

  mospiR:::.cache_set("test:key", data.frame(a = 1:3))
  # Clear memory only; must reload from disk
  mospi_cache_clear(memory = TRUE, disk = FALSE)
  reloaded <- mospiR:::.cache_get("test:key")
  expect_equal(reloaded$a, 1:3)

  info <- mospi_cache_info()
  expect_equal(nrow(info), 1L)
  expect_equal(info$key, "test:key")

  removed <- mospi_cache_clear(memory = TRUE, disk = TRUE)
  expect_equal(removed, 1L)
  expect_equal(nrow(mospi_cache_info()), 0L)
})

test_that("read_microdata streams out-of-core to DuckDB, Parquet, and CSV and writes DuckDB column comments", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("duckdb")
  skip_if_not_installed("DBI")

  dir <- withr::local_tempdir()
  ddi <- read_ddi(system.file("extdata", "sample-ddi.xml", package = "mospiR"))
  txt <- system.file("extdata", "sample-microdata.txt", package = "mospiR")

  db <- file.path(dir, "stream.duckdb")
  pq <- file.path(dir, "stream.parquet")
  csv <- file.path(dir, "stream.csv")

  out_db <- read_microdata(
    txt,
    ddi = ddi, file = "households",
    apply_decimals = TRUE, chunk_size = 2L,
    output = db, table = "hh", labels = TRUE, stream = TRUE
  )
  expect_equal(out_db, db)

  con <- mospiR:::.duckdb_connect(db, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  tbl <- DBI::dbReadTable(con, "hh")
  expect_equal(nrow(tbl), 4L)
  expect_equal(tbl$state_code, c("Delhi", "Maharashtra", "Delhi", "Maharashtra"))
  expect_equal(tbl$mpce[1], 125.5)

  comments <- DBI::dbGetQuery(con, "SELECT column_name, comment FROM duckdb_columns() WHERE table_name = 'hh'")
  expect_equal(comments$comment[comments$column_name == "mpce"], "Monthly per capita expenditure")

  out_pq <- read_microdata(
    txt,
    ddi = ddi, file = "households",
    apply_decimals = TRUE, chunk_size = 2L,
    output = pq, labels = TRUE, stream = TRUE
  )
  expect_true(file.exists(out_pq))
  if (requireNamespace("nanoparquet", quietly = TRUE)) {
    pq_df <- nanoparquet::read_parquet(out_pq)
    expect_equal(nrow(pq_df), 4L)
    expect_equal(as.character(pq_df$state_code[2]), "Maharashtra")
  }

  out_csv <- read_microdata(
    txt,
    ddi = ddi, file = "households",
    chunk_size = 2L, output = csv, labels = TRUE, stream = TRUE
  )
  expect_true(file.exists(out_csv))
  expect_equal(nrow(utils::read.csv(out_csv)), 4L)
})

test_that("compute_multiplier applies official NSS, PLFS, HCES, and ASI formulas", {
  df_nss <- data.frame(MULT = c(20000, 40000), NSS = c(4, 2), NSC = c(4, 4), HH_Size = c(5, 3))
  expect_message(w_nss <- compute_multiplier(df_nss, "nss"), "MULT / 100")
  expect_equal(as.numeric(w_nss), c(200, 200))

  w_pers <- compute_multiplier(df_nss, "nss", person_weight = TRUE, verbose = FALSE)
  expect_equal(as.numeric(w_pers), c(1000, 600))

  df_plfs <- data.frame(mult_hhrv = c(40000, 40000), nss_hhrv = c(4, 2), nsc_hhrv = c(4, 4), no_qtr_hhrv = c(4, 2))
  w_plfs <- compute_multiplier(df_plfs, "plfs", verbose = FALSE)
  expect_equal(as.numeric(w_plfs), c(100, 100))

  df_hces <- data.frame(MULT = c(15000, 25000))
  expect_equal(as.numeric(compute_multiplier(df_hces, "hces", verbose = FALSE)), c(150, 250))
  expect_equal(as.numeric(compute_multiplier(df_hces, "asi", verbose = FALSE)), c(15000, 25000))
})

test_that("build_hhid zero-pads composite keys and reports uniqueness", {
  df <- data.frame(FSU = c(101, 101, 102), Sector = c(1, 1, 2), HH_No = c(2, 12, 1))
  id <- build_hhid(df)
  expect_equal(as.character(id), c("101102", "101112", "102201"))
  expect_equal(attr(id, "n_unique"), 3L)

  id_sep <- build_hhid(df, cols = c("FSU", "HH_No"), widths = c(5L, 3L), sep = "-")
  expect_equal(as.character(id_sep), c("00101-002", "00101-012", "00102-001"))
})

test_that("mospi_states and standardize_states fix common MoSPI typos and codes", {
  st <- mospi_states()
  expect_true(all(c("07", "27", "36", "99") %in% st$code))

  expect_equal(
    standardize_states(c("07", 27, "Gujrat", "Maharastra", "Andhra Pardesh", "Orissa", "All India")),
    c("Delhi", "Maharashtra", "Gujarat", "Maharashtra", "Andhra Pradesh", "Odisha", "All India")
  )
  expect_equal(
    standardize_states(c("NCT of Delhi", "Pondicherry", "Telengana", "Unknown Place"), to = "code"),
    c("07", "34", "36", "Unknown Place")
  )
})

test_that("mospi_search, mospi_sitrep, view_ddi, and new CLI commands work offline", {
  skip_if_not_installed("xml2")

  local_mocked_bindings(
    esankhyiki_datasets = function(query = NULL, refresh = FALSE) {
      data.frame(dataset = "PLFS", name = "Periodic Labour Force Survey", use_for = "Jobs", stringsAsFactors = FALSE)
    },
    list_datasets = function(query = NULL, refresh = FALSE, ...) {
      data.frame(idno = "DDI-IND-CSO-PLFS-2020-21", title = "PLFS 2020-21", repo_title = "PLFS", stringsAsFactors = FALSE)
    }
  )

  res <- mospi_search("PLFS")
  expect_equal(res$portal, c("esankhyiki", "microdata"))
  expect_equal(res$id, c("PLFS", "DDI-IND-CSO-PLFS-2020-21"))

  # CLI search, sitrep, completion
  expect_output(expect_equal(mospiR:::.cli_main(c("search", "PLFS")), 0L), "esankhyiki")
  expect_output(sr <- mospi_sitrep(), "mospi_sitrep")
  expect_s3_class(sr, "mospi_sitrep")
  expect_output(expect_equal(mospiR:::.cli_main(c("sitrep")), 0L), "mospi_sitrep")
  expect_output(expect_equal(mospiR:::.cli_main(c("completion", "bash")), 0L), "_mospi_completions")
  expect_output(expect_equal(mospiR:::.cli_main(c("completion", "zsh")), 0L), "#compdef mospi")

  # view_ddi creates standalone searchable HTML
  ddi <- read_ddi(system.file("extdata", "sample-ddi.xml", package = "mospiR"))
  html_path <- view_ddi(ddi, output = file.path(withr::local_tempdir(), "cb.html"), browse = FALSE)
  expect_true(file.exists(html_path))
  html_txt <- paste(readLines(html_path), collapse = "\n")
  expect_match(html_txt, "Synthetic Household Survey Example")
  expect_match(html_txt, "Maharashtra")
})
