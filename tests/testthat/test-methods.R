set.seed(20)
series <- step_series()
fit <- jump_spline(series$x, series$y, max_jumps = 3, nbasis = 40)

test_that("predict agrees with fitted and breaks at the jump", {
  expect_equal(predict(fit, series$x), fitted(fit), tolerance = 1e-6)
  expect_equal(predict(fit), fitted(fit))
  at <- coef(fit)$at
  gap <- diff(predict(fit, c(at - 1e-6, at)))
  expect_equal(gap, coef(fit)$size, tolerance = 1e-3)
  expect_error(predict(fit, 200), "inside the range")
})

test_that("residuals and n_jumps are consistent", {
  expect_equal(residuals(fit) + fitted(fit), fit$y)
  expect_equal(nrow(coef(fit, n_jumps = 3)), 3)
  expect_error(fitted(fit, n_jumps = 4), "between 0 and 3")
})

test_that("print and summary return the object invisibly", {
  expect_output(out <- withVisible(print(fit)), "Sequential segmentation")
  expect_false(out$visible)
  expect_output(summary(fit), "Models considered")
})

test_that("plots build, with and without comparison panels", {
  p <- plot(fit)
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(plot(fit, compare = c("spline", "level")))
  expect_equal(nrow(built$layout$layout), 3)
  day <- as.Date("2020-01-01") + series$x
  dated <- jump_spline(day, series$y, max_jumps = 1, known = day[20])
  expect_no_error(ggplot2::ggplot_build(plot(dated, compare = "spline")))
})

test_that("knot_stability reports shares", {
  out <- knot_stability(fit, draws = 4)
  expect_equal(sum(out$n_jumps$share), 1)
  expect_equal(sum(out$breaks$share[out$breaks$at %in% 69:70]), 1)
  full <- jump_spline(series$x, series$y, max_jumps = 1)
  expect_error(knot_stability(full), "nothing to redraw")
})
