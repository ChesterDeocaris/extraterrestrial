test_that("fhlwb is publicly exported", {
  expect_true("fhlwb" %in% getNamespaceExports("extraterrestrial"))
})

test_that("fhlwb satisfies documented numerical behavior", {
  x <- fhlwb(.5, .5, 1, 1, 1, 1, 4, 1)
  expect_type(x, "list")
  expect_length(x, 3)
  expect_equal(x[[1]], 25)
  expect_equal(x[[2]], 1e9)
  expect_equal(x[[3]], 10)
  z <- fhlwb(0, 1, 1, 1, 1, 1, 4, 1)
  expect_equal(z[[2]], 0)
  expect_equal(z[[3]], Inf)
  expect_error(fhlwb(1.1, 1, 1, 1, 1, 1, 4, 1))
  expect_error(fhlwb(1, 1, 1, 1, 1, 1, 4, 0))
})
