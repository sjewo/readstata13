context("Invalid input for save.dta13")

test_that("invalid input raises an error", {
  f <- tempfile()

  expect_error(save.dta13(data.frame(a = c(1i, 2i)), f), "Unsupported column")

  d <- data.frame(a = 1:2)
  attr(d, "expansion.fields") <- list("a")
  for (version in c(115, 118))
    expect_error(save.dta13(d, f, version = version), "length 3")
})
