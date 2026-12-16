test_that(".parse_size_string converts units to bytes", {
  expect_equal(mospiR:::.parse_size_string("2 KB"), 2048)
  expect_equal(mospiR:::.parse_size_string("1.5 mb"), 1.5 * 1024^2)
  expect_equal(mospiR:::.parse_size_string("1 TB"), 1024^4)
  expect_true(is.na(mospiR:::.parse_size_string("lots")))
  expect_true(is.na(mospiR:::.parse_size_string(NULL)))
})

test_that(".rows_to_df fills missing keys and preserves nested list columns", {
  df <- mospiR:::.rows_to_df(list(list(id = 1, title = "a"), list(id = 2)))
  expect_equal(nrow(df), 2)
  expect_equal(df$title, c("a", NA))

  nested <- mospiR:::.rows_to_df(list(
    list(id = 1, tags = list("a", "b")),
    list(id = 2, tags = list("c"))
  ))
  expect_equal(nrow(nested), 2)
  expect_equal(nested$tags[[1]], list("a", "b"))
  expect_equal(nrow(mospiR:::.rows_to_df(list())), 0)
})

test_that(".safe_filename strips directory paths and rejects unsafe names", {
  expect_equal(mospiR:::.safe_filename("a.zip"), "a.zip")
  expect_equal(mospiR:::.safe_filename("../../evil.txt"), "evil.txt")
  expect_equal(mospiR:::.safe_filename("..\\..\\win.csv"), "win.csv")
  expect_null(suppressMessages(mospiR:::.safe_filename("..")))
  expect_null(suppressMessages(mospiR:::.safe_filename("")))
  expect_null(suppressMessages(mospiR:::.safe_filename("bad\nname.txt")))
})

test_that(".looks_like_html identifies HTML pages and ignores binary files", {
  f <- withr::local_tempfile()
  writeLines("  <!DOCTYPE html><html><body>Login</body></html>", f)
  expect_true(mospiR:::.looks_like_html(f))

  writeBin(as.raw(c(0x50, 0x4b, 0x03, 0x04, 0x00, 0x14)), f)
  expect_false(mospiR:::.looks_like_html(f))

  writeLines("<?xml version=\"1.0\"?><codeBook/>", f)
  expect_false(mospiR:::.looks_like_html(f))
})

test_that("mospi_api_key reads MOSPI_KEY with MOSPI_API_KEY fallback", {
  withr::local_envvar(MOSPI_KEY = "primary-key", MOSPI_API_KEY = "secondary-key")
  expect_equal(mospi_api_key(), "primary-key")

  withr::local_envvar(MOSPI_KEY = "", MOSPI_API_KEY = "secondary-key")
  expect_equal(mospi_api_key(), "secondary-key")

  withr::local_envvar(MOSPI_KEY = "", MOSPI_API_KEY = "")
  expect_message(expect_null(mospi_api_key()), "not set")
})

test_that(".mospi_request redacts X-API-KEY header", {
  req <- mospiR:::.mospi_request("https://example.org/api", "super-secret-value")
  out <- capture.output(print(req))
  expect_false(any(grepl("super-secret-value", out, fixed = TRUE)))
})
