context("Temporary files of dtas")

test_that("reading framesets leaves no files behind", {
  path <- system.file("extdata", "myproject2.dtas", package = "readstata13")
  before <- list.files(tempdir(), all.files = TRUE, recursive = TRUE)

  # the fixture contains an alias variable, which warns
  suppressWarnings(read.dtas(path))
  get.frames(path)

  expect_equal(list.files(tempdir(), all.files = TRUE, recursive = TRUE), before)
})
