context("Rownames of empty data")

test_that("add.rownames keeps its column without observations", {
  d <- data.frame(a = integer(0))
  f <- tempfile()

  for (version in c(115, 118)) {
    save.dta13(d, f, version = version, add.rownames = TRUE)
    expect_equal(names(read.dta13(f)), c("rownames", "a"))
  }
})
