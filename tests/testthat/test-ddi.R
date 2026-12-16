sample_ddi_path <- function() {
  system.file("extdata", "sample-ddi.xml", package = "mospiR")
}

test_that("read_ddi parses study metadata, files, explicit/width positions, and labelled categories", {
  skip_if_not_installed("xml2")
  ddi <- read_ddi(sample_ddi_path())
  expect_s3_class(ddi, "mospi_ddi")
  expect_equal(ddi$idno, "DDI-IND-EXAMPLE-2025")
  expect_equal(ddi$title, "Synthetic Household Survey Example")
  expect_equal(ddi$keywords, c("Household", "Expenditure"))

  # .NSDstat suffix stripped and position_source classified per file
  expect_equal(ddi$files$name, c("households", "members", "notes_only"))
  expect_equal(ddi$files$position_source, c("explicit", "width", "none"))

  # Explicit start/end filled in when width or end was missing
  f1 <- ddi$variables[ddi$variables$file_id == "F1", ]
  expect_equal(f1$start, c(1L, 3L, 4L, 6L))
  expect_equal(f1$end, c(2L, 3L, 5L, 11L))
  expect_equal(f1$width, c(2L, 1L, 2L, 6L))
  expect_equal(f1$decimals[4], 2L)
  expect_equal(f1$mean[3], 3.75)

  # Width-only file gets sequential start/end inferred from width
  f2 <- ddi$variables[ddi$variables$file_id == "F2", ]
  expect_equal(f2$start, c(1L, 4L, 6L))
  expect_equal(f2$end, c(3L, 5L, 7L))

  # Unlabelled frequency-only <catgry> nodes (hh_size) are dropped
  expect_false("hh_size" %in% ddi$values$name)
  expect_setequal(unique(ddi$values$name), c("state_code", "sector", "activity"))
  expect_output(print(ddi), "Synthetic Household Survey Example")
})

test_that("read_ddi rejects missing or non-DDI files gracefully", {
  skip_if_not_installed("xml2")
  expect_message(expect_null(read_ddi(tempfile())), "does not exist")

  bad <- withr::local_tempfile(fileext = ".xml")
  writeLines("<html><body>not ddi</body></html>", bad)
  expect_message(expect_null(read_ddi(bad)), "not a DDI")

  writeLines("<<<not xml", bad)
  expect_message(expect_null(read_ddi(bad)), "Cannot read XML")
})

test_that("find_variables searches names, labels, questions, value labels, and multiple codebooks", {
  skip_if_not_installed("xml2")
  ddi <- read_ddi(sample_ddi_path())

  expect_equal(find_variables(ddi, "expenditure")$name, "mpce")
  expect_equal(find_variables(ddi, "location of the household")$name, "sector")
  expect_equal(nrow(find_variables(ddi, "urban", in_values = FALSE)), 1L) # in question text
  expect_equal(nrow(find_variables(ddi, "maharashtra", in_values = FALSE)), 0L)
  expect_equal(find_variables(ddi, "maharashtra", in_values = TRUE)$name, "state_code")

  # File filter and regex mode
  expect_equal(find_variables(ddi, "age", file = "members")$name, "age")
  expect_equal(nrow(find_variables(ddi, "age", file = "households")), 0L)
  expect_equal(find_variables(ddi, "^hh_", fixed = FALSE)$name, c("hh_size", "hh_id"))

  # Multi-codebook search
  both <- find_variables(list(r1 = ddi, r2 = ddi), "mpce")
  expect_equal(both$source, c("r1", "r2"))
  expect_equal(both$name, c("mpce", "mpce"))
})

test_that("get_ddi downloads DDI XML without an API key and optionally saves it", {
  skip_if_not_installed("xml2")
  raw_xml <- readBin(sample_ddi_path(), "raw", file.info(sample_ddi_path())$size)
  dest <- file.path(withr::local_tempdir(), "saved.xml")

  local_mocked_bindings(
    .resolve_dataset_numeric_id = function(id) "206",
    .request_with_retry = function(url, api_key = NULL, path = NULL, ...) {
      expect_null(api_key)
      expect_match(url, "/metadata/export/206/ddi$")
      writeBin(raw_xml, path)
      httr2::response(200L)
    }
  )

  ddi <- get_ddi("DDI-IND-EXAMPLE-2025", dest_path = dest)
  expect_s3_class(ddi, "mospi_ddi")
  expect_true(file.exists(dest))
  expect_equal(ddi$idno, "DDI-IND-EXAMPLE-2025")
})
