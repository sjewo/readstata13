context("Zero observations")

test_that("files without observations have no rows", {
  d <- data.frame(a = integer(0), b = character(0))
  f <- tempfile()

  for (version in c(115, 117, 118)) {
    save.dta13(d, f, version = version)
    expect_equal(dim(read.dta13(f)), c(0L, 2L))
  }
})
