test_that("drake is publicly exported", {
  expect_true("drake" %in% getNamespaceExports("extraterrestrial"))
})

test_that("drake satisfies documented numerical behavior", {
  expect_equal(drake(2, .5, 3, .5, .5, .5, 100), 37.5)
  expect_equal(drake(2, .5, 3, .5, .5, .5, c(0, 100)), c(0, 37.5))
  expect_error(drake(2, 1.1, 3, .5, .5, .5, 100))
  expect_error(drake(-1, .5, 3, .5, .5, .5, 100))
  expect_error(drake(NA_real_, .5, 3, .5, .5, .5, 100))
  expect_error(drake(1:2, .5, 1:3, .5, .5, .5, 100))
})
