test_that("westby_conselice is publicly exported", {
  expect_true("westby_conselice" %in% getNamespaceExports("extraterrestrial"))
})

test_that("westby_conselice satisfies documented numerical behavior", {
  x <- westby_conselice(1000, .5, .2, .5, c(0, 10, 100), 100)
  expect_s3_class(x, "data.frame")
  expect_equal(x$kappa, rep(.5, 3))
  expect_equal(x$N, c(0, 5, 50))
  expect_error(westby_conselice(1000, .5, .2, .5, 101, 100))
  expect_error(westby_conselice(1000, .5, .2, .5, 0, 0))
})
