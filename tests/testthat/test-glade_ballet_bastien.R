test_that("glade_ballet_bastien is publicly exported", {
  expect_true("glade_ballet_bastien" %in% getNamespaceExports("extraterrestrial"))
})

test_that("glade_ballet_bastien satisfies documented numerical behavior", {
  has <- function(x, target) any(vapply(x, function(y)
    is.numeric(y) && isTRUE(all.equal(as.numeric(y), target, tolerance = 1e-7)),
    logical(1)))
  x <- glade_ballet_bastien(2, 1, 1, 1, 1, 1, 5, c(0, 2, 10))
  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 3L)
  expect_true(has(x, c(0, 4, 10)))
  expect_true(has(x, sqrt(c(0, 4, 10))))
  expect_true(has(x, -expm1(-c(0, 4, 10))))
  y <- glade_ballet_bastien(2, 1, 1, 1, 1, 1, 5, c(0, 2, 10), "exponential")
  expect_true(has(y, -10 * expm1(-c(0, 2, 10)/5)))
  expect_error(glade_ballet_bastien(2, 1, 1, 1, 1, 1, 0, 2))
})
