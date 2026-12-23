test_that("forgan is publicly exported", {
  expect_true("forgan" %in% getNamespaceExports("extraterrestrial"))
})

test_that("analytic expectations and output structure are correct", {
  x <- forgan(rep(0.1, 100), 0.2, 0.5, 0.1, nsim = 10)
  stages <- c("life", "intelligence", "communication", "surviving")
  expect_named(x, c("simulations", "expected"))
  expect_s3_class(x$simulations, "data.frame")
  expect_named(x$simulations, stages)
  expect_equal(dim(x$simulations), c(10L, 4L))
  expect_equal(x$expected, c(life=10, intelligence=2,
                             communication=1, surviving=0.9))
})

test_that("planet-specific probabilities and scalar recycling work", {
  x <- forgan(c(0.2, 0.8), 0.5, c(0.4, 0.6), c(0, 0.5), 1)
  expect_equal(x$expected, c(life=1, intelligence=0.5,
                             communication=0.28, surviving=0.16))
  expect_equal(dim(x$simulations), c(1L, 4L))
  y <- forgan(1, c(1, 1, 1), 1, 0, 1)
  expect_equal(unname(y$expected), rep(3, 4))
})

test_that("zero and unit probabilities yield deterministic boundaries", {
  cases <- list(c(0,1,1,0), c(1,0,1,0), c(1,1,0,0),
                c(1,1,1,1), c(1,1,1,0))
  targets <- list(c(0,0,0,0), c(5,0,0,0), c(5,5,0,0),
                  c(5,5,5,0), c(5,5,5,5))
  for (i in seq_along(cases)) {
    p <- cases[[i]]
    x <- forgan(rep(p[1], 5), p[2], p[3], p[4], 3)
    expect_equal(unname(x$expected), targets[[i]])
    expect_equal(unname(as.matrix(x$simulations)),
                 matrix(rep(targets[[i]], each=3), nrow=3))
  }
})

test_that("simulated counts are integer, bounded and nested", {
  set.seed(123)
  s <- forgan(rep(0.8, 30), 0.7, 0.6, 0.2, 100)$simulations
  expect_true(all(s >= 0 & s <= 30))
  expect_true(all(as.matrix(s) == floor(as.matrix(s))))
  expect_true(all(s$life >= s$intelligence))
  expect_true(all(s$intelligence >= s$communication))
  expect_true(all(s$communication >= s$surviving))
})

test_that("caller-supplied seeds reproduce simulations", {
  set.seed(456)
  x <- forgan(rep(0.5, 20), 0.5, 0.5, 0.2, 50)
  set.seed(456)
  y <- forgan(rep(0.5, 20), 0.5, 0.5, 0.2, 50)
  expect_identical(x, y)
})

test_that("Monte Carlo means agree with analytic expectations", {
  set.seed(789)
  n <- 40
  B <- 2000
  p <- cumprod(c(0.8, 0.7, 0.6, 0.75))
  x <- forgan(rep(0.8, n), 0.7, 0.6, 0.25, B)
  se <- sqrt(n * p * (1-p) / B)
  expect_true(all(abs(colMeans(x$simulations) - x$expected) <= 6 * se))
})

test_that("invalid probabilities are rejected for every stage", {
  args <- list(p_life=0.5, p_intelligence=0.5,
               p_communication=0.5, p_destroy=0.5, nsim=2)
  for (nm in names(args)[1:4]) {
    for (bad in list(-0.1, 1.1, NA_real_, NaN, Inf, -Inf, "0.5", numeric(0))) {
      a <- args
      a[[nm]] <- bad
      expect_error(do.call(forgan, a))
    }
  }
  expect_error(forgan(c(0.1,0.2), c(0.1,0.2,0.3), 0.5, 0.1, 2))
})

test_that("invalid simulation counts are rejected", {
  for (bad in list(0, -1, 1.5, 100001, NA_real_, Inf, c(1,2), "10", numeric(0))) {
    expect_error(forgan(0.5, 0.5, 0.5, 0.1, bad))
  }
  expect_equal(nrow(forgan(1, 1, 1, 0)$simulations), 100L)
})
