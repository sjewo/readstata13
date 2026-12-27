context("Implausible lengths")

test_that("implausible lengths raise an error", {
  d <- data.frame(f = factor(c("u", "v")))
  attr(d, "expansion.fields") <- list(c("f", "note1", "hello"))
  f <- tempfile()
  g <- tempfile()

  for (version in c(115, 118)) {
    save.dta13(d, f, version = version)
    x <- readBin(f, "raw", file.size(f))

    # the four bytes in front of the characteristic hold its length
    start <- grepRaw("note1", x) - if (version == 115) 33 else 129
    y <- x
    y[start - 4:1] <- as.raw(c(1, 0, 0, 0))
    writeBin(y, g)
    expect_error(read.dta13(g), "characteristic length")
  }
})
