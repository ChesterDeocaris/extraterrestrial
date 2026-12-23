test_that("frank_sullivan is publicly exported", {
  expect_true("frank_sullivan" %in% getNamespaceExports("extraterrestrial"))
})

test_that("frank_sullivan satisfies documented numerical behavior", {
  has <- function(x, target) any(vapply(x, function(y)
    is.numeric(y) && isTRUE(all.equal(as.numeric(y), target, tolerance = 1e-7)),
    logical(1)))
  x <- frank_sullivan(100, .5, 2, c(.1, .2))
  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 2L)
  expect_true(has(x, c(100, 100)))
  expect_true(has(x, c(10, 20)))
  expect_true(has(x, c(.01, .01)))
  expect_error(frank_sullivan(100, 1.1, 2, .1))
  expect_error(frank_sullivan(100, .5, -2, .1))
})
