context("Overlong strings")

test_that("overlong strings are truncated and the file stays readable", {
  d <- data.frame(a = strrep("z", 300), b = 1L)
  attr(d, "var.labels") <- c(strrep("L", 400), "ok")
  attr(d, "expansion.fields") <- list(c("a", strrep("n", 200), "x"))
  f <- tempfile()

  for (version in c(115, 117, 118)) {
    suppressWarnings(save.dta13(d, f, version = version))
    dd <- read.dta13(f)
    expect_equal(dd$b, 1L)
    expect_equal(attr(dd, "var.labels")[2], "ok")
  }
})

test_that("long strings in old formats are limited to 80 characters", {
  d <- data.frame(a = strrep("z", 200), b = 1L)
  f <- tempfile()

  for (version in c(108, 110, 112)) {
    expect_warning(save.dta13(d, f, version = version), "too long")
    dd <- read.dta13(f)
    expect_equal(dd$a, strrep("z", 80))
    expect_equal(dd$b, 1L)
  }
})
