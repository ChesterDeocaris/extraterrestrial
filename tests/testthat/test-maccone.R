test_that("maccone is publicly exported", {
  expect_true("maccone" %in% getNamespaceExports("extraterrestrial"))
})

test_that("maccone satisfies documented numerical behavior", {
  has <- function(x, target) any(vapply(x, function(y)
    is.numeric(y) && isTRUE(all.equal(as.numeric(y), target, tolerance = 1e-7)),
    logical(1)))
  lo <- c(1, .5, 2, 1, 1, 1, 10)
  hi <- lo
  hi[1] <- 3
  x <- maccone(lo, hi)
  expect_type(x, "list")
  expect_true(has(x, 20))
  expect_true(has(x, 100/3))
  expect_true(has(x, sqrt(100/3)))
  y <- maccone(lo, lo)
  expect_true(has(y, 10))
  expect_true(has(y, 0))
  expect_error(maccone(lo, hi[-1]))
  expect_error(maccone(hi, lo))
})
