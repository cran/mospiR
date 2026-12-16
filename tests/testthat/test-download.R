# .request_with_retry() mock: writes bytes as the full download
full_download <- function(bytes) function(..., path) writeBin(bytes, path)

httr2_error <- function(message, class) {
  errorCondition(message, class = c(class, "httr2_error"))
}

# req_perform() mock for the Range request of .resume_part()
range_response <- function(status, bytes, content_range) {
  function(req, path = NULL, ...) {
    writeBin(bytes, path)
    headers <- if (!is.null(content_range)) list(`Content-Range` = content_range) else list()
    httr2::response(status, headers = headers)
  }
}

dir_contents <- function(dir) list.files(dir, all.files = TRUE, no.. = TRUE)

test_that(".download_one_file renames a complete download into place", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(.request_with_retry = full_download(as.raw(1:10)))
  expect_message(
    out <- .download_one_file("ID", "a.zip", "b64", dir, "key", expected_size = "10 B"),
    "Downloaded"
  )
  expect_equal(out, file.path(dir, "a.zip"))
  expect_equal(readBin(out, "raw", 10), as.raw(1:10))
  expect_equal(dir_contents(dir), "a.zip")
})

test_that(".download_one_file keeps a partial file after a connection failure", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(.request_with_retry = function(..., path) {
    writeBin(as.raw(1:5), path) # partial body, then the connection drops
    stop(httr2_error("connection reset", "httr2_failure"))
  })
  expect_message(out <- .download_one_file("ID", "a.zip", "b64", dir, "key"), "connection reset")
  expect_null(out)
  expect_equal(dir_contents(dir), "a.zip.part")
  expect_equal(file.size(file.path(dir, "a.zip.part")), 5)
})

test_that(".download_one_file removes the error body of an HTTP error", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(.request_with_retry = function(..., path) {
    writeLines('{"error": "forbidden"}', path)
    stop(httr2_error("HTTP 403 Forbidden", c("httr2_http_403", "httr2_http")))
  })
  expect_message(out <- .download_one_file("ID", "a.zip", "b64", dir, "key"), "403")
  expect_null(out)
  expect_length(dir_contents(dir), 0)
})

test_that(".download_one_file resumes a partial file when the server sends 206", {
  dir <- withr::local_tempdir()
  writeBin(as.raw(1:5), file.path(dir, "a.zip.part"))
  local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      expect_equal(req$headers$Range, "bytes=5-")
      range_response(206, as.raw(6:10), "bytes 5-9/10")(req, path)
    },
    .request_with_retry = function(...) stop("must not download the full file")
  )
  expect_message(
    expect_message(out <- .download_one_file("ID", "a.zip", "b64", dir, "key"), "Resumed"),
    "Downloaded"
  )
  expect_equal(readBin(out, "raw", 20), as.raw(1:10))
  expect_equal(dir_contents(dir), "a.zip")
})

test_that(".download_one_file uses the full file when the server ignores Range", {
  dir <- withr::local_tempdir()
  writeBin(as.raw(1:5), file.path(dir, "a.zip.part"))
  local_mocked_bindings(
    req_perform = range_response(200, as.raw(1:10), NULL),
    .request_with_retry = function(...) stop("must not download the full file again")
  )
  expect_message(out <- .download_one_file("ID", "a.zip", "b64", dir, "key"), "Downloaded")
  expect_equal(readBin(out, "raw", 20), as.raw(1:10))
  expect_equal(dir_contents(dir), "a.zip")
})

test_that(".download_one_file starts again when the server does not resume", {
  dir <- withr::local_tempdir()
  writeBin(as.raw(1:5), file.path(dir, "a.zip.part"))
  local_mocked_bindings(
    # microdata.gov.in reply to Range: 500, empty body, Content-Range set
    req_perform = range_response(500, raw(0), "bytes 5-9/10"),
    .request_with_retry = function(..., path) {
      expect_false(file.exists(path))
      writeBin(as.raw(1:10), path)
    }
  )
  expect_message(
    expect_message(out <- .download_one_file("ID", "a.zip", "b64", dir, "key"), "starts again"),
    "Downloaded"
  )
  expect_equal(readBin(out, "raw", 20), as.raw(1:10))
  expect_equal(dir_contents(dir), "a.zip")
})

test_that(".download_one_file starts again when the resumed size does not match", {
  dir <- withr::local_tempdir()
  writeBin(as.raw(1:5), file.path(dir, "a.zip.part"))
  local_mocked_bindings(
    req_perform = range_response(206, as.raw(6:10), "bytes 5-9/12"),
    .request_with_retry = full_download(as.raw(1:12))
  )
  expect_message(out <- .download_one_file("ID", "a.zip", "b64", dir, "key"), "starts again")
  expect_equal(file.size(out), 12)
})

test_that(".download_one_file rejects an empty body and keeps an earlier file", {
  dir <- withr::local_tempdir()
  writeLines("old", file.path(dir, "a.zip"))
  local_mocked_bindings(.request_with_retry = function(..., path) file.create(path))
  expect_message(out <- .download_one_file("ID", "a.zip", "b64", dir, "key"), "empty")
  expect_null(out)
  expect_equal(readLines(file.path(dir, "a.zip")), "old")
  expect_equal(dir_contents(dir), "a.zip")
})

test_that(".download_one_file warns when the size is too small", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(.request_with_retry = full_download(as.raw(1:10)))
  expect_message(.download_one_file("ID", "a.zip", "b64", dir, "key", expected_size = "1 KB"), "not correct")
})

test_that(".download_one_file rejects an HTML error page served for a non-HTML file", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(
    .request_with_retry = full_download(charToRaw("<!DOCTYPE html><html><body>Error</body></html>"))
  )
  expect_message(out <- .download_one_file("ID", "data.zip", "b64", dir, "key"), "HTML page")
  expect_null(out)
  expect_length(dir_contents(dir), 0)
})

test_that(".download_one_file sanitizes path traversal filenames into folder_path", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(.request_with_retry = full_download(as.raw(1:8)))
  out <- suppressMessages(.download_one_file("ID", "../../evil.zip", "b64", dir, "key"))
  expect_equal(out, file.path(dir, "evil.zip"))
  expect_equal(dir_contents(dir), "evil.zip")
})

test_that("download_file skips existing file without calling list_files when overwrite = FALSE", {
  dir <- withr::local_tempdir()
  existing <- file.path(dir, "a.zip")
  writeBin(as.raw(1:4), existing)

  local_mocked_bindings(
    list_files = function(...) stop("list_files must not be called when skipping")
  )
  expect_message(out <- download_file("ID", "a.zip", dir, overwrite = FALSE), "SKIP")
  expect_equal(out, existing)
})

test_that("download_dataset supports pattern filtering and manifest recording", {
  dir <- withr::local_tempdir()
  withr::local_envvar(MOSPI_KEY = "test-key")
  fake_files <- data.frame(
    name = c("data_Csv.zip", "notes.pdf"),
    base64 = c("YQ==", "Yg=="),
    size = c("10 B", "10 B"),
    stringsAsFactors = FALSE
  )
  local_mocked_bindings(
    list_files = function(dataset_id, api_key = NULL) fake_files,
    .request_with_retry = full_download(as.raw(1:10))
  )

  paths <- suppressMessages(
    download_dataset("DDI-1", dir, pattern = "csv\\.zip$", manifest = TRUE)
  )
  expect_equal(basename(paths), "data_Csv.zip")
  ver <- verify_manifest(dir)
  expect_equal(ver$file, "data_Csv.zip")
  expect_equal(ver$status, "ok")
})

test_that("download progress helpers format bytes, honor options, and handle braces and unknown totals", {
  expect_equal(mospiR:::.fmt_bytes(512), "512 B")
  expect_equal(mospiR:::.fmt_bytes(2048), "2.0 KB")
  expect_equal(mospiR:::.fmt_bytes(5 * 1024^2), "5.0 MB")
  expect_equal(mospiR:::.fmt_bytes(2 * 1024^3), "2.00 GB")

  expect_false(mospiR:::.show_progress(FALSE))
  withr::local_options(mospiR.progress = TRUE)
  expect_true(mospiR:::.show_progress(TRUE))
  withr::local_options(mospiR.progress = FALSE)
  expect_false(mospiR:::.show_progress(TRUE))

  # Callback returns TRUE for known total, chunked fallback, and filenames with braces
  pb <- mospiR:::.make_download_progress("file_{2025}.zip", expected_bytes = 1000)
  expect_true(pb$xfer(c(0, 0), c(0, 0)))
  expect_true(pb$xfer(c(0, 500), c(0, 0)))
  expect_true(pb$xfer(c(1000, 1000), c(0, 0)))
  pb$close()
})
