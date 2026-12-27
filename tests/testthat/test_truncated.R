context("Truncated files")

test_that("truncated files raise an error", {
  d <- data.frame(a = 1:3, b = c("x", "y", "z"), f = factor(c("u", "v", "u")))
  f <- tempfile()
  g <- tempfile()

  for (version in c(115, 118)) {
    save.dta13(d, f, version = version)
    x <- readBin(f, "raw", file.size(f))

    for (len in c(0, 1, 10, 100, length(x) %/% 2)) {
      writeBin(x[seq_len(len)], g)
      expect_error(read.dta13(g))
    }
  }
})
