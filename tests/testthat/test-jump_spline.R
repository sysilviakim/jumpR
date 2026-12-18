# The authors' rule can place a jump one observed value early, so locations
# are tested to within one position.
test_that("a jump is recovered", {
  set.seed(1)
  found <- replicate(20, {
    s <- step_series()
    fit <- jump_spline(s$x, s$y, max_jumps = 3)
    c(fit$breaks[1], fit$n_jumps)
  })
  expect_true(all(found[1, ] %in% 69:70))
  expect_gte(mean(found[2, ] == 1), 0.8)
})

test_that("smooth series rarely produce jumps", {
  set.seed(2)
  counts <- replicate(20, {
    s <- step_series(size = 0)
    jump_spline(s$x, s$y, max_jumps = 2)$n_jumps
  })
  expect_gte(mean(counts == 0), 0.8)
})

test_that("a fit with no jumps reports none", {
  set.seed(3)
  s <- step_series(size = 0)
  fit <- jump_spline(s$x, s$y, max_jumps = 0)
  expect_equal(fit$n_jumps, 0)
  expect_equal(nrow(coef(fit)), 0)
  expect_output(print(fit), "Jumps selected by BIC: 0")
})

test_that("missing values are dropped in pairs", {
  set.seed(4)
  s <- step_series()
  clean <- jump_spline(s$x, s$y, max_jumps = 1)
  x <- append(s$x, c(30.5, NA), after = 30)
  y <- append(s$y, c(NA, 5), after = 30)
  expect_equal(jump_spline(x, y, max_jumps = 1)$path, clean$path)
})

test_that("input order does not matter", {
  set.seed(5)
  s <- step_series()
  shuffled <- sample(length(s$x))
  a <- jump_spline(s$x, s$y, max_jumps = 2)
  b <- jump_spline(s$x[shuffled], s$y[shuffled], max_jumps = 2)
  expect_equal(a$path, b$path)
  expect_equal(fitted(a), fitted(b))
})

test_that("breaks keep the class of x", {
  set.seed(6)
  s <- step_series()
  day <- as.Date("2020-01-01") + s$x
  time <- as.POSIXct("2020-01-01", tz = "UTC") + 3600 * s$x
  by_day <- jump_spline(day, s$y, max_jumps = 1)
  by_time <- jump_spline(time, s$y, max_jumps = 1)
  expect_true(coef(by_day)$at %in% day[69:70])
  expect_true(coef(by_time)$at %in% time[69:70])
  expect_s3_class(coef(by_day)$at, "Date")
  expect_s3_class(coef(by_time)$at, "POSIXct")
  expect_s3_class(by_day$path$break_added, "Date")
})

test_that("jumps at the edges and more than ten jumps work", {
  set.seed(7)
  x <- 1:100
  y <- 5 * (x >= 2) + rnorm(100, sd = 0.1)
  fit <- jump_spline(x, y, max_jumps = 12)
  expect_false(1 %in% fit$breaks)
  expect_length(fit$breaks, 12)
  expect_equal(nrow(coef(fit, n_jumps = 12)), 12)
})

test_that("repeated x values are handled", {
  set.seed(8)
  x <- rep(1:60, each = 3)
  y <- 4 * (x >= 40) + rnorm(180, sd = 0.5)
  fit <- jump_spline(x, y, max_jumps = 2)
  expect_true(fit$breaks[1] %in% 39:40)
})

test_that("short series stop early instead of failing", {
  set.seed(9)
  fit <- jump_spline(1:8, rnorm(8), max_jumps = 20)
  expect_lt(max(fit$path$jumps), 8)
  expect_error(jump_spline(1:3, c(1, 5, 2)), "too few")
})

test_that("known jumps are always in the model", {
  set.seed(10)
  s <- step_series()
  fit <- jump_spline(s$x, s$y, known = 70, max_jumps = 2)
  expect_equal(fit$known, 70)
  expect_false(70 %in% fit$breaks)
  expect_equal(coef(fit, n_jumps = 0)$size, 3, tolerance = 0.2)
  free <- jump_spline(s$x, s$y, max_jumps = 1)
  fixed <- jump_spline(s$x, s$y, known = free$breaks, max_jumps = 0)
  expect_equal(fitted(fixed), fitted(free, n_jumps = 1))
  expect_error(jump_spline(s$x, s$y, known = 1), "inside the range")
  expect_error(jump_spline(s$x, s$y, known = c(69.2, 69.7)), "same obs")
})

test_that("equal weights change nothing", {
  set.seed(11)
  s <- step_series()
  a <- jump_spline(s$x, s$y, max_jumps = 1)
  b <- jump_spline(s$x, s$y, max_jumps = 1, weights = rep(1, 120))
  expect_equal(fitted(a), fitted(b))
})

test_that("the engines agree, with weights and known jumps", {
  skip_if_not_installed("gss")
  set.seed(12)
  s <- step_series(n = 80, at = 50)
  w <- runif(80, 0.5, 2)
  args <- list(s$x, s$y, max_jumps = 2, known = 20, weights = w)
  fast <- do.call(jump_spline, args)
  slow <- do.call(jump_spline, c(args, engine = "gss"))
  expect_equal(fast$breaks, slow$breaks)
  expect_equal(fast$path$bic, slow$path$bic, tolerance = 1e-3)
  expect_equal(coef(fast), coef(slow), tolerance = 1e-3)
  at <- c(1, 19.5, 20, 49.9, 50, 80)
  expect_equal(predict(fast, at), predict(slow, at), tolerance = 1e-3)
})

test_that("bad input gives clear errors", {
  x <- 1:20
  y <- c(rep(0, 10), rep(1, 10))
  expect_error(jump_spline(letters, 1:26), "numeric, Date, or POSIXct")
  expect_error(jump_spline(x, y[-1]), "same length")
  expect_error(jump_spline(x, rep(1, 20)), "two distinct")
  expect_error(jump_spline(x, y, max_jumps = 1.5), "max_jumps")
  expect_error(jump_spline(x, y, nbasis = 1), "nbasis")
  expect_error(jump_spline(x, y, id_basis = 0:5), "id_basis")
  expect_error(jump_spline(x, y, weights = rep(-1, 20)), "weights")
  expect_error(jump_spline(x, y, alpha = 1), "Unused")
  expect_error(jump_spline(x, c(Inf, y[-1])), "infinite")
})
