test_that("write_manifest and verify_manifest detect ok, modified, and missing files", {
  dir <- withr::local_tempdir()
  writeLines("alpha", file.path(dir, "a.csv"))
  writeLines("beta", file.path(dir, "b.zip"))
  writeLines("temp", file.path(dir, "c.zip.part"))

  m <- write_manifest(dir, dataset_id = "DDI-TEST")
  expect_equal(m$file, c("a.csv", "b.zip"))
  expect_equal(m$dataset_id, c("DDI-TEST", "DDI-TEST"))
  expect_true(file.exists(file.path(dir, "mospi-manifest.csv")))

  v1 <- verify_manifest(dir)
  expect_equal(v1$status, c("ok", "ok"))

  writeLines("alpha-edited", file.path(dir, "a.csv"))
  unlink(file.path(dir, "b.zip"))
  v2 <- verify_manifest(dir)
  expect_equal(v2$status, c("modified", "missing"))
})

test_that("manifest functions handle missing folder and missing manifest gracefully", {
  expect_message(expect_null(write_manifest(file.path(tempdir(), "does-not-exist-xyz"))), "does not exist")
  expect_message(expect_null(verify_manifest(withr::local_tempdir())), "No manifest")
})
