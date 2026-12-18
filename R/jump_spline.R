#' Find jumps in an otherwise smooth curve
#'
#' Fits the sequential segmentation spline of Ratkovic and Eng (2010). The
#' method fits a cubic smoothing spline, finds the most likely break in the
#' residuals, adds that break to the model as an unpenalized jump, and
#' repeats. A modified Bayesian Information Criterion (BIC) then selects the
#' number of jumps.
#'
#' @param x Index of the series: numeric, `Date`, or `POSIXct`. Values may
#'   repeat and need not be sorted.
#' @param y Numeric outcome, the same length as `x`. Pairs with a missing
#'   value in `x` or `y` are dropped.
#' @param max_jumps Largest number of jumps to consider. The model is fitted
#'   with 0, 1, ..., `max_jumps` jumps.
#' @param known Optional values of `x` where a jump is known to occur. These
#'   jumps are in every model and do not count toward `max_jumps`.
#' @param nbasis Number of observations to draw at random as spline knots.
#'   Defaults to `min(n, 200)`. With `nbasis = n` the fit involves no
#'   randomness.
#' @param id_basis Optional positions of the observations to use as knots,
#'   counted after dropping missing pairs and sorting by `x`. Overrides
#'   `nbasis`.
#' @param weights Optional positive observation weights for the spline fit.
#' @param engine `"fast"` (default) uses the package's own solver. `"gss"`
#'   uses [gss::ssanova()], as the authors did, and needs the \pkg{gss}
#'   package.
#' @param ... Further arguments to [gss::ssanova()]; only allowed with
#'   `engine = "gss"`.
#'
#' @details
#' A jump at `b` means the curve shifts between the last observed value of
#' `x` before `b` and `b` itself. Read break locations as accurate to about
#' one position: in simulations, the authors' rule often places a jump one
#' observed value too early, which also pulls its estimated size toward zero.
#' If you know the exact location, pass it as `known`.
#'
#' The knots are a random draw when `nbasis` is below the number of
#' observations. Call [set.seed()] first to make the result reproducible, and
#' see [knot_stability()] to check how much the draw matters.
#'
#' The default of up to 200 knots matches the published analyses. The
#' authors' code defaults to `max(30, ceiling(10 * n^(2 / 9)))`, as \pkg{gss}
#' does. For the Bush approval data that is 52 knots, few enough that the
#' number of jumps selected changes from draw to draw.
#'
#' The smoothing parameter is searched over the same bounded interval as in
#' \pkg{gss}. When the best value lies outside it, which happens for the Bush
#' approval data with no jumps, the BIC depends on that bound.
#'
#' The two engines optimize the same criterion. They can give different BIC
#' values when knots lie very close together, because the kernel matrix is
#' then nearly singular and \pkg{gss} loses precision.
#'
#' Unlike the authors' code, which can select the same position twice and
#' then fail, a position is never selected more than once.
#'
#' @return An object of class `jump_spline`, a list with elements including
#' \describe{
#'   \item{`n_jumps`}{Number of jumps the BIC selects.}
#'   \item{`path`}{Data frame with one row per fitted model: the number of
#'     jumps, the break added at that step, the BIC, the penalty divided by
#'     the residual variance, and the residual variance.}
#'   \item{`breaks`}{Breaks in the order they were selected, up to
#'     `max_jumps`, in the class of `x`.}
#'   \item{`known`}{Known breaks, or `NULL`.}
#'   \item{`x`, `y`}{The data used, sorted by `x`.}
#'   \item{`id_basis`}{Positions of the knots.}
#' }
#' Use [coef()][coef.jump_spline] for jump sizes and [fitted()] for the curve.
#'
#' @references
#' Ratkovic, M. T. and Eng, K. H. (2010). Finding Jumps in Otherwise Smooth
#' Curves: Identifying Critical Events in Political Processes. *Political
#' Analysis*, 18(1), 57--77. \doi{10.1093/pan/mpp032}
#'
#' @examples
#' set.seed(1)
#' x <- 1:150
#' y <- sin(x / 25) + 2 * (x >= 90) + rnorm(150, sd = 0.3)
#' fit <- jump_spline(x, y, max_jumps = 3)
#' fit
#' coef(fit)
#'
#' # The median member of the U.S. House, 1st to 109th Congress
#' house <- jump_spline(
#'   nominate_median$year, nominate_median$all,
#'   nbasis = nrow(nominate_median)
#' )
#' summary(house)
#' @export
jump_spline <- function(x, y, max_jumps = 5, known = NULL, nbasis = NULL,
                        id_basis = NULL, weights = NULL,
                        engine = c("fast", "gss"), ...) {
  engine <- match.arg(engine)
  if (engine == "gss") {
    if (!requireNamespace("gss", quietly = TRUE)) {
      stop("`engine = \"gss\"` needs the gss package.", call. = FALSE)
    }
  } else if (...length() > 0) {
    stop("Unused arguments: `...` is only for `engine = \"gss\"`.",
      call. = FALSE
    )
  }
  if (!is_count(max_jumps, min = 0)) {
    stop("`max_jumps` must be a whole number, 0 or more.", call. = FALSE)
  }
  data <- clean_series(x, y, weights)
  n <- length(data$y)
  index <- as.numeric(data$x)
  values <- unique(index)
  labels <- data$x[match(values, index)]
  id_basis <- choose_knots(n, nbasis, id_basis)

  known_at <- locate_known(known, data$x, values)
  if (length(values) < length(known_at) + 4) {
    stop("`x` has too few distinct values.", call. = FALSE)
  }

  prep <- if (engine == "fast") prepare_fast(index, id_basis)
  fits <- list()
  chosen <- integer(0)
  for (step in seq_len(max_jumps + 1)) {
    jumps <- jump_columns(index, values[c(known_at, chosen)])
    fits[[step]] <- if (engine == "fast") {
      fit_fast(prep, data$y, jumps, data$weights)
    } else {
      fit_gss(index, data$y, jumps, id_basis, data$weights, ...)
    }
    # Stop early if another jump would use up the degrees of freedom.
    if (step > max_jumps ||
      length(values) < length(known_at) + length(chosen) + 5) {
      break
    }
    res <- data$y - fits[[step]]$fitted
    chosen[step] <- find_break(res, index, c(known_at, chosen))
  }

  jumps <- seq_along(fits) - 1
  sigma2 <- vapply(fits, `[[`, numeric(1), "sigma2")
  ratio <- vapply(fits, `[[`, numeric(1), "penalty") / sigma2
  # The authors count models from 1, which only shifts every BIC equally.
  bic <- ratio + (jumps + 1) *
    (log(n) - log(length(id_basis)) / 2 + log(2 * pi) / 2)

  structure(
    list(
      call = match.call(),
      n_jumps = jumps[which.min(bic)],
      path = data.frame(
        jumps = jumps, break_added = labels[c(NA, chosen)], bic = bic,
        penalty_ratio = ratio, sigma2 = sigma2
      ),
      breaks = labels[chosen],
      known = if (length(known_at) > 0) labels[known_at],
      x = data$x, y = data$y, weights = data$weights,
      id_basis = id_basis, engine = engine, prep = prep, fits = fits
    ),
    class = "jump_spline"
  )
}

is_count <- function(x, min) {
  is.numeric(x) && length(x) == 1 && is.finite(x) && x >= min &&
    x == round(x)
}

# Drop incomplete pairs jointly, then sort by x.
clean_series <- function(x, y, weights) {
  if (!(is.numeric(x) || inherits(x, c("Date", "POSIXct")))) {
    stop("`x` must be numeric, Date, or POSIXct.", call. = FALSE)
  }
  if (!is.numeric(y)) {
    stop("`y` must be numeric.", call. = FALSE)
  }
  if (length(x) != length(y)) {
    stop("`x` and `y` must have the same length.", call. = FALSE)
  }
  if (any(is.infinite(as.numeric(x))) || any(is.infinite(y))) {
    stop("`x` and `y` must not contain infinite values.", call. = FALSE)
  }
  if (!is.null(weights)) {
    if (!is.numeric(weights) || length(weights) != length(y) ||
      any(!is.finite(weights)) || any(weights <= 0)) {
      stop("`weights` must be positive, one for each `y`.", call. = FALSE)
    }
  }
  keep <- which(!is.na(x) & !is.na(y))
  keep <- keep[order(x[keep])]
  if (length(unique(y[keep])) < 2) {
    stop("`y` must take at least two distinct values.", call. = FALSE)
  }
  list(x = x[keep], y = as.numeric(y[keep]), weights = weights[keep])
}

choose_knots <- function(n, nbasis, id_basis) {
  if (!is.null(id_basis)) {
    if (!is.numeric(id_basis) || length(id_basis) < 2 ||
      !all(id_basis %in% seq_len(n))) {
      stop("`id_basis` must hold positions between 1 and ", n, ".",
        call. = FALSE
      )
    }
    return(as.integer(id_basis))
  }
  if (is.null(nbasis)) {
    nbasis <- 200
  } else if (!is_count(nbasis, min = 2)) {
    stop("`nbasis` must be a whole number, 2 or more.", call. = FALSE)
  }
  if (nbasis >= n) {
    return(seq_len(n))
  }
  sample(seq_len(n), nbasis)
}

# Positions, among the distinct x values, where the known jumps occur.
locate_known <- function(known, x, values) {
  if (length(known) == 0) {
    return(integer(0))
  }
  if (!identical(class(known)[1], class(x)[1]) &&
    !(is.numeric(known) && is.numeric(x))) {
    stop("`known` must have the same class as `x`.", call. = FALSE)
  }
  known <- as.numeric(known)
  if (anyNA(known) || any(known <= values[1]) ||
    any(known > values[length(values)])) {
    stop("`known` must lie inside the range of `x`.", call. = FALSE)
  }
  at <- vapply(known, function(k) which(values >= k)[1], integer(1))
  if (anyDuplicated(at)) {
    stop("Two `known` jumps fall between the same observations.",
      call. = FALSE
    )
  }
  sort(at)
}

# Adjusted Sen-Srivastava statistic, equation (7) of the paper as
# implemented in the authors' code. `index` is sorted, so tapply() returns
# the mean residuals in index order.
break_statistic <- function(res, index) {
  e <- as.numeric(tapply(res, index, mean))
  i <- seq_along(e)
  left_sum <- cumsum(e)
  right_sum <- cumsum(rev(e))
  contrast <- (left_sum - left_sum / i) - rev(right_sum - right_sum / i)
  spread <- cumsum((e - left_sum / i)^2) / i +
    rev(cumsum((rev(e) - right_sum / i)^2) / i)
  detrended <- stats::lm.fit(cbind(1, unique(index)), contrast)$residuals
  abs(detrended / sqrt(spread))
}

find_break <- function(res, index, taken) {
  stat <- break_statistic(res, index)
  # No jump can precede the first value, and none is selected twice.
  stat[c(1, taken)] <- NA
  which.max(stat)
}
