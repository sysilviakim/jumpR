# Gold standard: the authors' code, patched only for the gss >= 3.0 API.
# BIC values are compared with Table 2 of the paper as well.
paper_bic <- list(
  congress = c(23.79, 22.31, 21.58, 23.11, 26.87, 29.74),
  democrat = c(14.92, 14.59, 17.53, 19.87),
  non_democrat = c(20.90, 19.67, 22.79, 25.05)
)
columns <- c(
  congress = "all", democrat = "democrat", non_democrat = "non_democrat"
)

check_series <- function(name, engine, bic_tol, fit_tol) {
  g <- gold[[name]]
  fit <- jump_spline(
    nominate_median$year, nominate_median[[columns[[name]]]],
    max_jumps = g$k - 1, id_basis = g$id_basis, engine = engine
  )
  expect_equal(fit$n_jumps, g$n_jumps)
  expect_equal(fit$breaks, g$breaks[seq_len(g$k - 1)])
  expect_lt(max(abs(fit$path$bic - g$bic)), bic_tol)
  expect_lt(max(abs(fitted(fit) - g$fitted)), fit_tol)
  published <- paper_bic[[name]]
  expect_lt(max(abs(fit$path$bic[seq_along(published)] - published)), 0.021)
}

test_that("the fast engine reproduces Table 2", {
  for (name in names(columns)) {
    check_series(name, "fast", bic_tol = 0.01, fit_tol = 1e-4)
  }
})

test_that("the gss engine reproduces the authors' code", {
  skip_if_not_installed("gss")
  for (name in names(columns)) {
    check_series(name, "gss", bic_tol = 1e-6, fit_tol = 1e-8)
  }
})

test_that("defaults reproduce the published choice for Congress", {
  fit <- jump_spline(nominate_median$year, nominate_median$all)
  expect_equal(fit$breaks[seq_len(fit$n_jumps)], c(1910, 1874))
})

test_that("a position is never selected twice", {
  # The authors' code picks the same Congress twice here, then fails.
  fit <- jump_spline(
    nominate_median$year, nominate_median$non_democrat,
    max_jumps = 8
  )
  expect_length(fit$breaks, 8)
  expect_false(anyDuplicated(fit$breaks) > 0)
})
