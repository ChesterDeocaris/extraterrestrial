test_that("scharf_cronin is publicly exported", {
  expect_true("scharf_cronin" %in% getNamespaceExports("extraterrestrial"))
})

test_that("scharf_cronin satisfies documented numerical behavior", {
  x <- scharf_cronin(100, 10, .5, .2, c(0, 3, 5))
  expect_s3_class(x, "data.frame")
  expect_equal(x$lambda, rep(1, 3))
  expect_equal(x$N_abiogenesis, c(0, 3, 5))
  expect_error(scharf_cronin(100, 0, .5, .2, 3))
  expect_error(scharf_cronin(100, 10, 1.1, .2, 3))
})
