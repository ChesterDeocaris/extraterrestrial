test_that("lineweaver_davis is publicly exported", {
  expect_true("lineweaver_davis" %in% getNamespaceExports("extraterrestrial"))
})

test_that("lineweaver_davis satisfies documented numerical behavior", {
  has <- function(x, target) any(vapply(x, function(y)
    is.numeric(y) && isTRUE(all.equal(as.numeric(y), target, tolerance = 1e-7)),
    logical(1)))
  x <- lineweaver_davis(1, n = 10)
  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 10L)
  expect_true(has(x, rep(1, 10)))
  expect_true(has(x, rep(.1, 10)))
  expect_true(has(x, seq_len(10)/10))
  y <- lineweaver_davis(3, n = 10)
  q <- (seq_len(10) - .5)/10
  w <- q/(1-(1-q)^3)
  expect_true(has(y, w/sum(w)))
  expect_error(lineweaver_davis(0, n = 10))
})
