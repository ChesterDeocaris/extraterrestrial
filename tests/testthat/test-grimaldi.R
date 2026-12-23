test_that("grimaldi is publicly exported", {
  expect_true("grimaldi" %in% getNamespaceExports("extraterrestrial"))
})

test_that("grimaldi satisfies documented numerical behavior", {
  has <- function(x, target) any(vapply(x, function(y)
    is.numeric(y) && isTRUE(all.equal(as.numeric(y), target, tolerance = 1e-7)),
    logical(1)))
  x <- grimaldi(c(.2, .3))
  expect_type(x, "list")
  expect_true(has(x, .5))
  expect_true(has(x, .56))
  expect_true(has(x, .44))
  expect_true(has(x, .37))
  y <- grimaldi(.2, N = 3)
  expect_true(has(y, .6))
  expect_true(has(y, .512))
  expect_true(has(y, .488))
  expect_error(grimaldi(1.1))
  expect_error(grimaldi(.2, N = -1))
})
