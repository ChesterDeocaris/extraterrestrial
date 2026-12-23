test_that("seager is publicly exported", {
  expect_true("seager" %in% getNamespaceExports("extraterrestrial"))
})

test_that("seager satisfies documented numerical behavior", {
  expect_equal(seager(1000, .5, .2, .5, .4, .5), 10)
  expect_equal(seager(1000, .5, .2, .5, .4, c(0, .5, 1)), c(0, 10, 20))
  expect_equal(seager(1000, 1, 1, 1, 1, 1), 1000)
  expect_error(seager(1000, 1.1, 1, 1, 1, 1))
  expect_error(seager(-1, 1, 1, 1, 1, 1))
})
