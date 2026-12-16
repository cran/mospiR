sample_ddi <- function() {
  read_ddi(system.file("extdata", "sample-ddi.xml", package = "mospiR"))
}

sample_txt <- function() {
  system.file("extdata", "sample-microdata.txt", package = "mospiR")
}

test_that("read_microdata parses explicit DDI layouts, preserves leading zeros, and sets variable labels", {
  skip_if_not_installed("xml2")
  ddi <- sample_ddi()

  expect_message(
    df <- read_microdata(sample_txt(), ddi = ddi, file = "households", chunk_size = 2L),
    "apply_decimals = TRUE"
  )
  expect_equal(nrow(df), 4L)
  expect_equal(df$state_code, c("07", "27", "07", "27"), ignore_attr = "label")
  expect_equal(df$sector, c("1", "2", "9", NA), ignore_attr = "label") # numeric with value labels stays character
  expect_equal(df$hh_size, c(4, 6, 2, 3), ignore_attr = "label") # unlabelled discrete numeric becomes numeric
  expect_equal(df$mpce, c(12550, 24075, 8525, NA), ignore_attr = "label")
  expect_equal(attr(df$mpce, "label"), "Monthly per capita expenditure")

  # apply_decimals scales implied-decimal integer columns
  df_dec <- read_microdata(sample_txt(), ddi = ddi, file = "F1", apply_decimals = TRUE)
  expect_equal(df_dec$mpce, c(125.50, 240.75, 85.25, NA), ignore_attr = "label")

  # Column-level explicit decimal check: whole number beside explicit decimal must NOT be scaled
  f_mix <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("071 4   100", "272 6 85.25"), f_mix)
  expect_warning(
    df_mix <- read_microdata(f_mix, ddi = ddi, file = "households", apply_decimals = TRUE),
    "explicit decimal points"
  )
  expect_equal(df_mix$mpce, c(100, 85.25), ignore_attr = "label")
})

test_that("read_microdata handles width-only DDI files, CRLF endings, blank lines, columns, and n_max", {
  skip_if_not_installed("xml2")
  ddi <- sample_ddi()
  f <- withr::local_tempfile(fileext = ".txt")
  writeBin(charToRaw("H013411\r\n\r\nH02 831\r\n"), f)

  expect_message(
    mem <- read_microdata(f, ddi = ddi, file = "members"),
    "field widths"
  )
  expect_equal(mem$hh_id, c("H01", "H02"), ignore_attr = "label")
  expect_equal(mem$age, c(34, 8), ignore_attr = "label")
  expect_equal(mem$activity, c("11", "31"), ignore_attr = "label")

  sub <- suppressMessages(
    read_microdata(f, ddi = ddi, file = "members", columns = c("age", "hh_id"), n_max = 1)
  )
  expect_named(sub, c("age", "hh_id"))
  expect_equal(nrow(sub), 1L)

  # Warns if line length mismatches summed DDI field widths
  bad_w <- withr::local_tempfile(fileext = ".txt")
  writeLines("H013411EXTRA", bad_w)
  expect_warning(
    suppressMessages(read_microdata(bad_w, ddi = ddi, file = "members")),
    "summed DDI field width"
  )
})

test_that("read_microdata supports manual layout and warns on short lines or non-numeric values", {
  layout <- data.frame(
    name = c("state", "size"),
    start = c(1L, 4L),
    end = c(2L, 5L),
    numeric = c(FALSE, TRUE)
  )
  df <- read_microdata(sample_txt(), layout = layout, n_max = 2)
  expect_equal(df$state, c("07", "27"))
  expect_equal(df$size, c(4, 6))

  too_wide <- data.frame(name = "x", start = 1L, end = 50L)
  expect_warning(read_microdata(sample_txt(), layout = too_wide), "shorter than the layout")

  f <- withr::local_tempfile(fileext = ".txt")
  writeLines(c("     10", "NA_TEXT"), f)
  bad_num <- data.frame(name = "x", start = 1L, end = 7L, numeric = TRUE)
  expect_warning(res <- read_microdata(f, layout = bad_num), "kept as character")
  expect_type(res$x, "character")
})

test_that("read_microdata rejects files without positions gracefully", {
  skip_if_not_installed("xml2")
  ddi <- sample_ddi()
  expect_message(expect_null(read_microdata(sample_txt(), ddi = ddi, file = "notes_only")), "usable column positions")
  expect_message(expect_null(read_microdata(sample_txt(), ddi = ddi)), "Specify `file`")
})

test_that("apply_labels replaces codes with labels, normalizes codes, and attaches variable labels", {
  skip_if_not_installed("xml2")
  ddi <- sample_ddi()
  df <- suppressMessages(read_microdata(sample_txt(), ddi = ddi, file = "households"))

  lab <- apply_labels(df, ddi, file = "households")
  expect_s3_class(lab$state_code, "factor")
  expect_equal(as.character(lab$state_code), c("Delhi", "Maharashtra", "Delhi", "Maharashtra"))
  expect_equal(as.character(lab$sector), c("Rural", "Urban", "9", NA))
  expect_equal(attr(lab$sector, "label"), "Sector")
  expect_equal(attr(lab$hh_size, "label"), "Household size")

  # keep_unlabelled = FALSE turns unlabelled codes into NA; as_factor = FALSE returns character
  lab_chr <- apply_labels(df, ddi, file = "households", as_factor = FALSE, keep_unlabelled = FALSE)
  expect_type(lab_chr$sector, "character")
  expect_equal(lab_chr$sector, c("Rural", "Urban", NA, NA), ignore_attr = "label")

  # Case-insensitive column match and numeric/zero-padded code normalization
  ext_df <- data.frame(STATE_CODE = c(7, "07", "27.0"), SECTOR = c("01", 2.0, "1"))
  ext_lab <- apply_labels(ext_df, ddi, file = "households")
  expect_equal(as.character(ext_lab$STATE_CODE), c("Delhi", "Delhi", "Maharashtra"))
  expect_equal(as.character(ext_lab$SECTOR), c("Rural", "Urban", "Rural"))
})
