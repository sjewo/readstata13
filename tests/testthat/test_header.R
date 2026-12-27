context("Implausible header values")

test_that("implausible header values raise an error", {
  f <- tempfile()
  g <- tempfile()
  save.dta13(data.frame(a = 1:3), f, version = 115)
  x <- readBin(f, "raw", file.size(f))

  # byteorder, number of variables, number of observations
  for (pos in list(2, 5:6, 7:10)) {
    y <- x
    y[pos] <- as.raw(127)
    writeBin(y, g)
    expect_error(read.dta13(g))
  }
})
