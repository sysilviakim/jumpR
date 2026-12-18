# gss loses precision on these nearly singular kernels, so its BIC values
# are not a valid target. Breaks and the number of jumps are.
test_that("the Bush analysis selects the published jumps", {
  skip_on_cran()
  polls <- bush_series()
  for (seed in 1:5) {
    g <- gold[[paste0("bush_", seed)]]
    fit <- jump_spline(
      polls$enddate, polls$approve,
      id_basis = g$id_basis
    )
    expect_equal(fit$n_jumps, 2)
    expect_equal(fit$breaks[1:2], as.Date(c("2001-09-12", "2003-03-20")))
  }
})

test_that("the fitted Bush curve stays close to the authors' code", {
  skip_on_cran()
  polls <- bush_series()
  g <- gold$bush_1
  fit <- jump_spline(
    polls$enddate, polls$approve,
    max_jumps = 4, id_basis = g$id_basis
  )
  expect_equal(as.numeric(fit$breaks), g$breaks[1:4])
  expect_lt(max(abs(fitted(fit) - g$fitted)), 0.1)
  # Penalty ratio without jumps. The solver was checked against a
  # quadruple-precision calculation on this series when it was written.
  expect_equal(fit$path$penalty_ratio[1], 123.499, tolerance = 1e-4)
})
