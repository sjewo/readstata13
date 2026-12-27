context("Locale")

test_that("a failing stbcal restores LC_TIME", {
  before <- Sys.getlocale("LC_TIME")
  f <- tempfile()
  writeLines("dateformat ymd", f)

  expect_error(stbcal(f))
  expect_equal(Sys.getlocale("LC_TIME"), before)
})
