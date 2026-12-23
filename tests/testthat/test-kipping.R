test_that("kipping is publicly exported", {
  expect_true("kipping" %in% getNamespaceExports("extraterrestrial"))
})

test_that("kipping satisfies documented numerical behavior", {
  has <- function(x, target) any(vapply(x, function(y)
    is.numeric(y) && isTRUE(all.equal(as.numeric(y), target, tolerance = 1e-7)),
    logical(1)))
  x <- kipping(.3, 4, 5, n = 4)
  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 16L)
  expect_true(all(vapply(x, function(y) all(is.finite(y)), logical(1))))
  expect_true(any(vapply(x, function(y) is.numeric(y) && all(y >= 0) &&
    isTRUE(all.equal(sum(y), 1, tolerance = 1e-7)), logical(1))))
  expect_error(kipping(.3, 5, 5, n = 4))
  expect_error(kipping(.3, 4, 5, n = 1))
})
