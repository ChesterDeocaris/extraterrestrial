.gow_planets <- function() data.frame(x = c(0, 3, 10), y = 0, z = 0,
                                      formation_time = c(0, 2, 0),
                                      eligible = c(TRUE, TRUE, FALSE))
.gow_events <- function() data.frame(x = numeric(), y = numeric(), z = numeric(),
                                     time = numeric(), radius = numeric())
test_that("gowanlock is publicly exported", {
  expect_true("gowanlock" %in% getNamespaceExports("extraterrestrial"))
})
test_that("empty events preserve formation times and eligibility", {
  p <- .gow_planets()
  a <- gowanlock(p, .gow_events(), 10, 8)
  expect_named(a, c("planets", "n_habitable", "fraction"))
  expect_equal(a$planets$last_reset, c(0, 2, 0))
  expect_equal(a$planets$uninterrupted_time, c(10, 8, 10))
  expect_identical(a$planets$habitable, c(TRUE, TRUE, FALSE))
  expect_equal(a$n_habitable, 2)
  expect_equal(a$fraction, 2/3)
})
test_that("spatial and temporal boundaries are inclusive", {
  e <- data.frame(x = 0, y = 0, z = 0, time = 6, radius = 3)
  a <- gowanlock(.gow_planets(), e, 10, 4)
  expect_equal(a$planets$last_reset, c(6, 6, 0))
  expect_identical(a$planets$habitable, c(TRUE, TRUE, FALSE))
  expect_equal(gowanlock(.gow_planets(), e, 10, 5)$n_habitable, 0)
})
test_that("latest reset wins and event ordering is irrelevant", {
  e <- data.frame(x = 0, y = 0, z = 0, time = c(8, 1, 5, 11), radius = 3)
  a <- gowanlock(.gow_planets(), e, 10, 3)
  expect_equal(a$planets$last_reset, c(8, 8, 0))
  expect_equal(a, gowanlock(.gow_planets(), e[4:1, ], 10, 3))
  expect_equal(a$n_habitable, 0)
})
test_that("events before formation or after evaluation are ignored", {
  e <- data.frame(x = 3, y = 0, z = 0, time = c(1, 11), radius = 0)
  expect_equal(gowanlock(.gow_planets(), e, 10, 0)$planets$last_reset, c(0, 2, 0))
})
test_that("zero radius and zero evolution time work", {
  e <- data.frame(x = 0, y = 0, z = 0, time = 10, radius = 0)
  a <- gowanlock(.gow_planets(), e, 10, 0)
  expect_equal(a$planets$last_reset, c(10, 2, 0))
  expect_equal(a$n_habitable, 2)
})
test_that("distance uses all three spatial coordinates", {
  p <- .gow_planets(); p$y[1] <- 3; p$z[1] <- 4
  e <- data.frame(x = 0, y = 0, z = 0, time = 9, radius = 4)
  expect_equal(gowanlock(p, e, 10, 2)$planets$last_reset, c(0, 9, 0))
})
test_that("invalid catalogs and values are rejected", {
  p <- .gow_planets(); e <- .gow_events()
  expect_error(gowanlock(p[0, ], e, 10, 4))
  expect_error(gowanlock(p[, -1], e, 10, 4))
  expect_error(gowanlock(p, e[, -1], 10, 4))
  expect_error(gowanlock(p, e, -1, 4))
  expect_error(gowanlock(p, e, c(10, 11), 4))
  expect_error(gowanlock(p, e, 10, -1))
  expect_error(gowanlock(p, e, 10, Inf))
  q <- p; q$eligible[1] <- NA; expect_error(gowanlock(q, e, 10, 4))
  q <- p; q$eligible <- as.integer(q$eligible); expect_error(gowanlock(q, e, 10, 4))
  q <- p; q$x[1] <- Inf; expect_error(gowanlock(q, e, 10, 4))
  q <- p; q$formation_time[1] <- 11; expect_error(gowanlock(q, e, 10, 4))
  e <- data.frame(x = 0, y = 0, z = 0, time = 5, radius = -1)
  expect_error(gowanlock(p, e, 10, 4))
  e$radius <- 1; e$time <- -1; expect_error(gowanlock(p, e, 10, 4))
})
