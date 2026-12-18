## Both engines solve the same problem. With s = [1, x, jump columns],
## kernel matrix r, and q the kernel among knots, they minimise
##   ||y - s d - r c||^2 + mu c'qc
## and pick mu by generalized maximum likelihood (REML).

# Cubic-spline reproducing kernel on [0, 1], as in gss::mkrk.cubic().
cubic_kernel <- function(u, v) {
  k2 <- function(t) ((t - 0.5)^2 - 1 / 12) / 2
  k4 <- function(t) ((t - 0.5)^4 - (t - 0.5)^2 / 2 + 7 / 240) / 24
  outer(k2(u), k2(v)) - k4(abs(outer(u, v, "-")))
}

# Map x to [0, 1] after widening its range by 5% a side, as gss does.
unit_scale <- function(x, range) {
  pad <- 0.05 * diff(range)
  (x - range[1] + pad) / (diff(range) + 2 * pad)
}

jump_columns <- function(x, breaks) {
  matrix(as.numeric(outer(x, breaks, ">=")), nrow = length(x))
}

# Work shared by every jump step: only the jump columns change between steps.
prepare_fast <- function(x, id_basis) {
  range <- range(x)
  u <- unit_scale(x, range)
  knots <- sort(unique(u[id_basis]))
  q <- cubic_kernel(knots, knots)
  eig <- eigen(q, symmetric = TRUE)
  # The kernel matrix is close to singular when knots are close together.
  # Dropping negligible directions keeps the penalty numerically stable.
  keep <- eig$values > 1e-14 * eig$values[1]
  root <- sweep(
    eig$vectors[, keep, drop = FALSE], 2, sqrt(eig$values[keep]), "/"
  )
  r <- cubic_kernel(u, knots)
  # Centre of the search for the smoothing parameter. gss counts repeated
  # knots here, so this does too.
  copies <- tabulate(match(u[id_basis], knots), length(knots))
  centre <- log10(sum(colSums(r^2) * copies) / sum(diag(q) * copies))
  list(
    range = range, u = u, knots = knots, root = root, rk = r %*% root,
    log_mu0 = centre
  )
}

fit_fast <- function(prep, y, jumps, weights = NULL) {
  w <- if (is.null(weights)) 1 else sqrt(weights)
  s <- cbind(1, prep$u - 0.5, jumps)
  qr_s <- qr(w * s)
  null <- seq_len(ncol(s))
  z <- qr.qty(qr_s, w * y)[-null]
  dec <- svd(qr.qty(qr_s, w * prep$rk)[-null, , drop = FALSE])
  tau <- dec$d^2
  b <- drop(crossprod(dec$u, z))
  df <- length(z)
  total <- sum(z^2)

  # One decomposition above; each evaluation below is O(number of knots).
  sigma2 <- function(log_mu) {
    (total - sum(b^2 * tau / (tau + 10^log_mu))) / df
  }
  log_score <- function(log_mu) {
    log(sigma2(log_mu)) + sum(log1p(tau / 10^log_mu)) / df
  }
  # gss searches the same interval, six powers of ten either side.
  grid <- prep$log_mu0 + seq(-6, 6, by = 0.1)
  best <- which.min(vapply(grid, log_score, numeric(1)))
  if (length(best) == 0) {
    stop("The smoothing parameter search failed.", call. = FALSE)
  }
  window <- grid[c(max(1, best - 1), min(length(grid), best + 1))]
  log_mu <- stats::optimize(log_score, window, tol = 1e-8)$minimum

  mu <- 10^log_mu
  a <- drop(dec$v %*% (dec$d / (tau + mu) * b))
  smooth <- drop(prep$rk %*% a)
  d <- qr.coef(qr_s, w * (y - smooth))
  list(
    fitted = drop(s %*% d) + smooth,
    penalty = mu * sum(a^2),
    sigma2 = sigma2(log_mu),
    log_mu = log_mu,
    null_coef = unname(d[1:2]),
    sizes = unname(d[-(1:2)]),
    spline_coef = drop(prep$root %*% a)
  )
}

predict_fast <- function(prep, fit, x, breaks) {
  u <- unit_scale(x, prep$range)
  drop(
    cbind(1, u - 0.5) %*% fit$null_coef +
      jump_columns(x, breaks) %*% fit$sizes +
      cubic_kernel(u, prep$knots) %*% fit$spline_coef
  )
}

# The authors' engine. `...` reaches gss::ssanova().
fit_gss <- function(x, y, jumps, id_basis, weights = NULL, ...) {
  args <- list(
    formula = y ~ x, id.basis = id_basis, method = "m", ...
  )
  data <- data.frame(y = y, x = x)
  if (ncol(jumps) > 0) {
    colnames(jumps) <- paste0("jump_", seq_len(ncol(jumps)))
    data <- cbind(data, jumps)
    args$partial <- stats::reformulate(colnames(jumps))
  }
  args$data <- data
  if (!is.null(weights)) {
    args$weights <- weights
  }
  fit <- do.call(gss::ssanova, args)
  smry <- summary(fit)
  sizes <- numeric(0)
  if (ncol(jumps) > 0) {
    # gss standardizes the jump columns; undo that to get jump sizes.
    sizes <- unname(fit$d[-(1:2)] / fit$partial$scale)
  }
  list(
    fitted = as.numeric(stats::fitted(fit)),
    penalty = smry$penalty,
    sigma2 = smry$sigma^2,
    log_mu = fit$nlambda - fit$theta,
    sizes = sizes,
    ssanova = fit
  )
}

predict_gss <- function(fit, x, breaks) {
  newdata <- data.frame(x = x)
  if (length(breaks) > 0) {
    jumps <- jump_columns(x, breaks)
    colnames(jumps) <- paste0("jump_", seq_len(ncol(jumps)))
    newdata <- cbind(newdata, jumps)
  }
  as.numeric(stats::predict(fit$ssanova, newdata))
}
