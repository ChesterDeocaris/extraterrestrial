test_that("carter is publicly exported", {
  expect_true("carter" %in% getNamespaceExports("extraterrestrial"))
})

test_that("carter satisfies documented numerical behavior", {
  has <- function(x, target) any(vapply(x, function(y)
    is.numeric(y) && isTRUE(all.equal(as.numeric(y), target, tolerance = 1e-7)),
    logical(1)))
  x <- carter(3, 2, 8, c(0, 2, 8))
  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 3L)
  expect_true(has(x, c(0, .15625, 1)))
  expect_true(has(x, c(0, .140625, 0)))
  expect_true(has(x, rep(4, 3)))
  expect_error(carter(3, 4, 8, 2))
  expect_error(carter(3, 2, 8, 9))
  expect_error(carter(0, 1, 8, 2))
})
