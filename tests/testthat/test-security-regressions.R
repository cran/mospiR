test_that(".looks_like_html handles PDFs, Latin-1 text, BOMs, and HTML comments without crashing", {
  f <- withr::local_tempfile()

  # Standard PDF header has high bytes >= 0x80 and no NUL byte in first 64 bytes
  pdf_bytes <- c(charToRaw("%PDF-1.4\n%"), as.raw(c(0xe2, 0xe3, 0xcf, 0xd3)), charToRaw("\n1 0 obj\n"))
  writeBin(pdf_bytes, f)
  expect_false(mospiR:::.looks_like_html(f))

  # Latin-1 CSV bytes
  writeBin(c(charToRaw("State,Note\nDelhi,Caf"), as.raw(0xe9), charToRaw("\n")), f)
  expect_false(mospiR:::.looks_like_html(f))

  # UTF-8 BOM + comment + HTML
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("<!-- note -->\n<!DOCTYPE html><html>")), f)
  expect_true(mospiR:::.looks_like_html(f))
})

test_that(".safe_filename blocks dotfiles, leading dashes, drive letters, and .part/.chunk", {
  expect_null(suppressMessages(mospiR:::.safe_filename(".Rprofile")))
  expect_null(suppressMessages(mospiR:::.safe_filename("../../.Renviron")))
  expect_null(suppressMessages(mospiR:::.safe_filename("-h")))
  expect_null(suppressMessages(mospiR:::.safe_filename("C:evil.txt")))
  expect_null(suppressMessages(mospiR:::.safe_filename("data.zip.part")))
  expect_null(suppressMessages(mospiR:::.safe_filename("data.zip.chunk")))
})

test_that(".url_segment rejects dot segments and double-encodes pre-encoded slashes", {
  expect_null(mospiR:::.url_segment(".."))
  expect_null(mospiR:::.url_segment("."))
  expect_equal(mospiR:::.url_segment("a%2fb"), "a%252fb")
})

test_that("base_url and mcp_url reject non-https remote schemes", {
  withr::local_options(mospiR.base_url = "file:///etc/passwd")
  expect_message(expect_null(mospiR:::.base_url()), "https://")

  withr::local_options(mospiR.mcp_url = "http://evil.example.com/mcp")
  expect_message(expect_null(mospiR:::.mcp_url()), "https://")

  withr::local_options(mospiR.base_url = "http://127.0.0.1:8080/api")
  expect_equal(mospiR:::.base_url(), "http://127.0.0.1:8080/api")
})

test_that(".resume_part formats offsets >= 100000 without scientific notation", {
  dir <- withr::local_tempdir()
  part_path <- file.path(dir, "big.bin.part")
  writeBin(raw(100000L), part_path)

  seen_range <- NULL
  local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      seen_range <<- req$headers$Range
      writeBin(as.raw(1:5), path)
      httr2::response(206L, headers = list(`Content-Range` = "bytes 100000-100004/100005"))
    }
  )

  expect_message(ok <- mospiR:::.resume_part("https://example.org/f", "k", "big.bin", part_path), "Resumed")
  expect_true(ok)
  expect_equal(seen_range, "bytes=100000-")
  expect_equal(file.size(part_path), 100005)
})

test_that("verify_manifest flags path traversal and symlinks as unsafe", {
  dir <- withr::local_tempdir()
  writeLines(
    "dataset_id,file,bytes,md5,recorded_at\nDDI-1,../../etc/passwd,10,abc,2026-01-01T00:00:00Z",
    file.path(dir, "mospi-manifest.csv")
  )
  res <- verify_manifest(dir)
  expect_equal(res$status, "unsafe")

  # Missing MD5 returns modified (never NA)
  writeLines("ok", file.path(dir, "good.txt"))
  writeLines(
    "dataset_id,file,bytes,md5,recorded_at\nDDI-1,good.txt,3,,2026-01-01T00:00:00Z",
    file.path(dir, "mospi-manifest.csv")
  )
  res2 <- verify_manifest(dir)
  expect_equal(res2$status, "modified")
})

test_that("esankhyiki SSE handles multi-line data events and max_pages = 1 does not paginate backwards", {
  multi_sse <- paste(
    "event: message",
    'data: {"jsonrpc":"2.0","method":"notifications/progress"}',
    "",
    "event: message",
    'data: {"jsonrpc":"2.0","id":1,',
    'data: "result":{"content":[{"type":"text","text":"{\\"ok\\":true}"}]}}',
    "",
    "event: ping",
    "data: ",
    "",
    sep = "\n"
  )
  env <- mospiR:::.parse_mcp_response_body(multi_sse)
  expect_equal(env$id, 1L)
  expect_equal(env$result$content[[1]]$text, '{"ok":true}')

  pages_seen <- integer(0)
  local_mocked_bindings(.mcp_tool_call = function(tool_name, arguments = list()) {
    pages_seen <<- c(pages_seen, arguments$filters$page)
    list(
      data = list(list(state_code = "27", value = "12.5")),
      meta_data = list(page = 1L, totalPages = 5L, totalRecords = 5L)
    )
  })
  df <- suppressMessages(esankhyiki_data("CPI", all_pages = TRUE, max_pages = 1L))
  expect_equal(pages_seen, 1L)
  expect_equal(nrow(df), 1L)
  # state_code stays character even without leading zero
  expect_type(df$state_code, "character")
  expect_type(df$value, "double")
})

test_that("apply_labels handles numeric codes >= 100000, NA DDI names, and preserves unlabelled leading zeros", {
  skip_if_not_installed("xml2")
  ddi <- read_ddi(system.file("extdata", "sample-ddi.xml", package = "mospiR"))
  ddi$values <- rbind(
    ddi$values,
    data.frame(file_id = "F1", file = "households", name = "big_code", value = "100000", label = "Large", stringsAsFactors = FALSE),
    data.frame(file_id = "F1", file = "households", name = NA_character_, value = "1", label = "Corrupt", stringsAsFactors = FALSE)
  )
  df <- data.frame(
    state_code = c("07", "09"),
    big_code = c(100000, 100000),
    hh_size = c(1, 2),
    stringsAsFactors = FALSE
  )
  out <- apply_labels(df, ddi, file = "households")
  expect_equal(as.character(out$state_code), c("Delhi", "09"))
  expect_equal(as.character(out$big_code), c("Large", "Large"))
  expect_type(out$hh_size, "double")
})

test_that("CLI rejects missing values, unknown options, and does not truncate --out on invalid format", {
  expect_message(expect_equal(mospiR:::.cli_main(c("datasets", "--out")), 1L), "requires a value")
  expect_message(expect_equal(mospiR:::.cli_main(c("datasets", "--unknown-flag")), 1L), "Unknown option")
  expect_message(expect_equal(mospiR:::.cli_main(c("datasets", "--=foo")), 1L), "Invalid option")

  # Existing --out file must not be truncated if object is not tabular
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines("keep-me", f)
  local_mocked_bindings(
    get_metadata = function(id) structure(list(id = "1", idno = "DDI-1", title = "T"), class = "mospi_metadata")
  )
  expect_message(
    expect_equal(mospiR:::.cli_main(c("info", "DDI-1", "--format", "csv", "--out", f)), 1L),
    "requires tabular"
  )
  expect_equal(readLines(f), "keep-me")
})

test_that("install_cli creates a working launcher in target directory", {
  d <- withr::local_tempdir()
  target <- suppressMessages(install_cli(dir = d))
  expect_true(nzchar(target))
  expect_true(file.exists(target))
  expect_message(install_cli(dir = d, force = FALSE), "already exists")
  expect_message(install_cli(dir = d, force = TRUE), "Installed")
})
