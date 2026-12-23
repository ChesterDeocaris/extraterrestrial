test_that("dole is publicly exported", {
  expect_true("dole" %in% getNamespaceExports("extraterrestrial"))
})

test_that("dole computes class probabilities and expected populations", {
  result <- dole(c(100, 200), matrix(c(0.1, 0.2, 0.5, 0.6), nrow = 2))
  expect_named(result, c("by_class", "total"))
  expect_s3_class(result$by_class, "data.frame")
  expect_named(result$by_class, c("N_star", "probability", "expected"))
  expect_equal(result$by_class$N_star, c(100, 200))
  expect_equal(result$by_class$probability, c(0.05, 0.12))
  expect_equal(result$by_class$expected, c(5, 24))
  expect_equal(result$total, 29)
})

test_that("dole handles single classes and single factors", {
  expect_equal(dole(100, matrix(c(0.5, 0.4), nrow = 1))$total, 20)
  expect_equal(dole(c(100, 200), matrix(c(0.5, 0.4), ncol = 1))$total, 130)
  expect_equal(dole(100, matrix(0.5, 1, 1))$total, 50)
})

test_that("dole handles boundary probabilities and zero populations", {
  expect_equal(dole(c(100, 200), matrix(0, 2, 2))$total, 0)
  expect_equal(dole(c(100, 200), matrix(1, 2, 2))$total, 300)
  expect_equal(dole(0, matrix(1, 1, 1))$total, 0)
  result <- dole(c(100, 200), matrix(c(0, 1, 0.5, 0.5), nrow = 2))
  expect_equal(result$by_class$expected, c(0, 100))
})

test_that("dole rejects invalid stellar populations", {
  for (x in list(-1, NA_real_, NaN, Inf, -Inf, "100")) {
    expect_error(dole(x, matrix(0.5, 1, 1)))
  }
  expect_error(dole(numeric(0), matrix(numeric(0), 0, 1)))
})

test_that("dole rejects invalid habitability factors", {
  for (x in list(-0.1, 1.1, NA_real_, NaN, Inf, -Inf, "0.5")) {
    expect_error(dole(100, matrix(x, 1, 1)))
  }
})

test_that("dole rejects invalid factor dimensions and nonmatrix inputs", {
  expect_error(dole(c(100, 200), matrix(0.5, 1, 1)))
  expect_error(dole(100, matrix(numeric(0), 1, 0)))
  expect_error(dole(100, 0.5))
  expect_error(dole(100, data.frame(p = 0.5)))
})

test_that("dole is deterministic and invariant to stellar class order", {
  counts <- c(100, 200, 300)
  factors <- matrix(c(0.2, 0.4, 0.6, 0.5, 0.7, 0.9), nrow = 3)
  result <- dole(counts, factors)
  expect_equal(dole(counts, factors), result)
  idx <- c(3, 1, 2)
  expect_equal(dole(counts[idx], factors[idx, , drop = FALSE])$total, result$total)
  expect_equal(result$total, sum(result$by_class$expected))
})
