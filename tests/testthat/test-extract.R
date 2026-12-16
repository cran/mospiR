make_zip <- function(env = parent.frame()) {
  src <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(src, "sub"))
  writeLines("one", file.path(src, "one.txt"))
  writeLines("two", file.path(src, "sub", "two.txt"))
  zip_file <- withr::local_tempfile(fileext = ".zip", .local_envir = env)
  archive::archive_write_dir(zip_file, src)
  zip_file
}

test_that("extract_archive extracts with the archive package", {
  skip_if_not_installed("archive")
  dir <- file.path(withr::local_tempdir(), "out")
  out <- extract_archive(make_zip(), dir)
  expect_setequal(out, file.path(dir, c("one.txt", "sub/two.txt")))
  expect_equal(readLines(file.path(dir, "sub", "two.txt")), "two")
})

test_that("extract_archive keeps non-colliding files in existing subdirectories", {
  skip_if_not_installed("archive")
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "sub"))
  writeLines("keep-root", file.path(dir, "keep.txt"))
  writeLines("keep-sub", file.path(dir, "sub", "other.txt"))
  out <- extract_archive(make_zip(), dir)
  expect_false(file.path(dir, "keep.txt") %in% out)
  expect_true(file.exists(file.path(dir, "keep.txt")))
  expect_true(file.exists(file.path(dir, "sub", "other.txt")))
  expect_equal(readLines(file.path(dir, "sub", "other.txt")), "keep-sub")
  # A second extraction replaces colliding files
  expect_length(extract_archive(make_zip(), dir), 2)
})

test_that("extract_archive uses unar when archive_extract() fails", {
  skip_if_not_installed("archive")
  skip_if(!nzchar(Sys.which("unar")), "unar is not installed")
  zip_file <- make_zip()
  local_mocked_bindings(.extract_with_archive = function(path, dir) FALSE)
  dir <- file.path(withr::local_tempdir(), "out")
  expect_message(out <- extract_archive(zip_file, dir), "unar")
  expect_setequal(out, file.path(dir, c("one.txt", "sub/two.txt")))
})

test_that("extract_archive returns NULL and leaves dir unchanged on failure", {
  bad <- withr::local_tempfile(fileext = ".rar")
  writeBin(as.raw(1:100), bad)
  parent <- withr::local_tempdir()
  dir <- file.path(parent, "out")
  expect_null(suppressMessages(extract_archive(bad, dir)))
  expect_length(list.files(parent, all.files = TRUE, no.. = TRUE), 0)
  expect_null(suppressMessages(extract_archive(tempfile(), dir)))

  dir.create(dir)
  writeLines("keep", file.path(dir, "keep.txt"))
  expect_null(suppressMessages(extract_archive(bad, dir)))
  expect_equal(list.files(dir), "keep.txt")
})

test_that("extract_archive uses default dir, strips trailing slash, and falls back to base unzip", {
  skip_if_not_installed("archive")
  parent <- withr::local_tempdir()
  zip_file <- file.path(parent, "bundle.zip")
  file.copy(make_zip(), zip_file)

  local_mocked_bindings(
    .extract_with_archive = function(path, dir) FALSE,
    .extract_with_unar = function(path, dir) FALSE
  )
  out <- extract_archive(zip_file)
  expected_dir <- file.path(parent, "bundle")
  expect_true(dir.exists(expected_dir))
  expect_setequal(out, file.path(expected_dir, c("one.txt", "sub/two.txt")))

  # Trailing slash on non-existent target dir succeeds
  dir_slash <- paste0(file.path(parent, "withslash"), "/")
  out2 <- extract_archive(zip_file, dir_slash)
  expect_length(out2, 2L)
})

test_that("extract_archive fails closed on uninspectable archives, unsafe paths, and symlinks", {
  zip_file <- withr::local_tempfile(fileext = ".zip")
  file.create(zip_file)
  dir <- file.path(withr::local_tempdir(), "out")

  # Fail closed when entry inspection returns NULL
  local_mocked_bindings(.list_archive_entries = function(path) NULL)
  expect_message(out0 <- extract_archive(zip_file, dir), "refusing to extract")
  expect_null(out0)
  expect_false(dir.exists(dir))

  # Reject traversal and dotfiles (.Rprofile)
  local_mocked_bindings(.list_archive_entries = function(path) c("ok.txt", "../escape.txt"))
  expect_message(out1 <- extract_archive(zip_file, dir), "unsafe paths")
  expect_null(out1)

  local_mocked_bindings(.list_archive_entries = function(path) c("ok.txt", ".Rprofile"))
  expect_message(out2 <- extract_archive(zip_file, dir), "unsafe paths")
  expect_null(out2)

  # Post-extraction symlink check catches symlinks planted in staging
  skip_on_os("windows")
  target_file <- withr::local_tempfile()
  writeLines("secret", target_file)
  local_mocked_bindings(
    .list_archive_entries = function(path) c("link.txt"),
    .extract_with_archive = function(path, d) {
      file.symlink(target_file, file.path(d, "link.txt"))
      TRUE
    }
  )
  expect_message(out3 <- extract_archive(zip_file, dir), "unsafe links")
  expect_null(out3)
  expect_false(dir.exists(dir))
})
