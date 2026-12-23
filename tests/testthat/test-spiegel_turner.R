test_that("spiegel_turner is publicly exported", {
  expect_true("spiegel_turner" %in% getNamespaceExports("extraterrestrial"))
})

test_that("spiegel_turner satisfies documented numerical behavior", {
  has <- function(x, target) any(vapply(x, function(y)
    is.numeric(y) && isTRUE(all.equal(as.numeric(y), target, tolerance = 1e-7)),
    logical(1)))
  for (prior in c("uniform", "log_uniform", "inverse_uniform")) {
    x <- spiegel_turner(1, 1, .1, 10, prior = prior, n = 10)
    expect_s3_class(x, "data.frame")
    expect_equal(nrow(x), 10L)
    expect_true(has(x, rep(1, 10)))
    expect_true(has(x, rep(.1, 10)))
    expect_true(has(x, seq_len(10)/10))
  }
  expect_error(spiegel_turner(2, 1, .1, 10, n = 10))
  expect_error(spiegel_turner(1, 2, 10, .1, n = 10))
})
