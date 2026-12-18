check_n_jumps <- function(object, n_jumps) {
  if (is.null(n_jumps)) {
    return(object$n_jumps)
  }
  if (!is_count(n_jumps, min = 0) || n_jumps > max(object$path$jumps)) {
    stop("`n_jumps` must be between 0 and ", max(object$path$jumps), ".",
      call. = FALSE
    )
  }
  n_jumps
}

# Breaks in column order of the fit: known ones first, then selected ones.
model_breaks <- function(object, n_jumps) {
  selected <- object$breaks[seq_len(n_jumps)]
  # c(NULL, <Date>) would drop the class.
  if (is.null(object$known)) selected else c(object$known, selected)
}

#' Methods for `jump_spline` objects
#'
#' @param object,x A `jump_spline` object.
#' @param n_jumps Number of selected jumps in the model to use. Defaults to
#'   the number the BIC selects.
#' @param newdata Values of `x` at which to evaluate the curve, inside the
#'   range of the data. Defaults to the observed values.
#' @param digits Number of significant digits to print.
#' @param ... Ignored.
#'
#' @return
#' `coef()` returns a data frame with one row per jump, ordered by position:
#' the break, the estimated size of the jump, and whether it was known in
#' advance. `fitted()`, `residuals()`, and `predict()` return numeric
#' vectors; the first two follow the sorted data in `object$x`. `print()`
#' and `summary()` return their argument invisibly.
#'
#' @section Uncertainty:
#' No standard errors are reported. The jump locations are chosen from the
#' same data that estimate the sizes, so conventional standard errors would
#' be too small. The authors suggest a parametric bootstrap.
#'
#' @name jump_spline-methods
#' @examples
#' set.seed(1)
#' x <- 1:150
#' y <- sin(x / 25) + 2 * (x >= 90) + rnorm(150, sd = 0.3)
#' fit <- jump_spline(x, y, max_jumps = 3)
#' coef(fit)
#' predict(fit, c(89, 90))
#' # The curve if the BIC choice is overridden
#' head(fitted(fit, n_jumps = 2))
NULL

#' @rdname jump_spline-methods
#' @export
print.jump_spline <- function(x, digits = 3, ...) {
  cat(
    "Sequential segmentation spline: ", length(x$y), " observations, ",
    length(x$id_basis), " knots\n",
    "Jumps selected by BIC: ", x$n_jumps, " (of up to ",
    max(x$path$jumps), ")\n",
    sep = ""
  )
  jumps <- stats::coef(x)
  if (nrow(jumps) > 0) {
    cat("\n")
    print(jumps, digits = digits, row.names = FALSE)
  }
  invisible(x)
}

#' @rdname jump_spline-methods
#' @export
summary.jump_spline <- function(object, digits = 4, ...) {
  print(object)
  cat("\nModels considered (lowest BIC is selected):\n")
  print(object$path, digits = digits, row.names = FALSE)
  invisible(object)
}

#' @rdname jump_spline-methods
#' @export
coef.jump_spline <- function(object, n_jumps = NULL, ...) {
  n_jumps <- check_n_jumps(object, n_jumps)
  at <- model_breaks(object, n_jumps)
  if (length(at) == 0) {
    at <- object$x[0]
  }
  out <- data.frame(
    at = at,
    size = object$fits[[n_jumps + 1]]$sizes,
    known = rep(c(TRUE, FALSE), c(length(object$known), n_jumps))
  )
  out <- out[order(out$at), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' @rdname jump_spline-methods
#' @export
fitted.jump_spline <- function(object, n_jumps = NULL, ...) {
  object$fits[[check_n_jumps(object, n_jumps) + 1]]$fitted
}

#' @rdname jump_spline-methods
#' @export
residuals.jump_spline <- function(object, n_jumps = NULL, ...) {
  object$y - stats::fitted(object, n_jumps = n_jumps)
}

#' @rdname jump_spline-methods
#' @export
predict.jump_spline <- function(object, newdata = NULL, n_jumps = NULL,
                                ...) {
  n_jumps <- check_n_jumps(object, n_jumps)
  if (is.null(newdata)) {
    return(stats::fitted(object, n_jumps = n_jumps))
  }
  at <- as.numeric(newdata)
  limits <- range(as.numeric(object$x))
  if (anyNA(at) || any(at < limits[1]) || any(at > limits[2])) {
    stop("`newdata` must lie inside the range of the data.", call. = FALSE)
  }
  fit <- object$fits[[n_jumps + 1]]
  breaks <- as.numeric(model_breaks(object, n_jumps))
  if (object$engine == "fast") {
    predict_fast(object$prep, fit, at, breaks)
  } else {
    predict_gss(fit, at, breaks)
  }
}

#' Plot a fitted curve with jumps
#'
#' Draws the data, the fitted curve broken at each jump, and a dashed line at
#' each jump. Optionally adds panels for two smoothers without jumps.
#'
#' @param x A `jump_spline` object.
#' @param n_jumps Number of selected jumps to show. Defaults to the number
#'   the BIC selects.
#' @param compare Smoothers to show in extra panels: `"spline"`, a smoothing
#'   spline without selected jumps, and `"level"`, a local level model from
#'   [stats::StructTS()] fitted to the mean of `y` at each value of `x`.
#' @param xlab,ylab Axis labels.
#' @param ... Ignored.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' fit <- jump_spline(
#'   nominate_median$year, nominate_median$all,
#'   nbasis = nrow(nominate_median)
#' )
#' plot(fit, xlab = "Year", ylab = "Median DW-NOMINATE")
#' plot(fit, compare = c("spline", "level"))
#' @importFrom ggplot2 .data
#' @export
plot.jump_spline <- function(x, n_jumps = NULL, compare = NULL,
                             xlab = "x", ylab = "y", ...) {
  n_jumps <- check_n_jumps(x, n_jumps)
  if (!is.null(compare)) {
    compare <- match.arg(compare, c("spline", "level"), several.ok = TRUE)
  }
  breaks <- sort(model_breaks(x, n_jumps))
  panel <- function(label, fit, breaks) {
    data.frame(
      x = x$x, y = x$y, fit = fit, panel = label,
      segment = findInterval(as.numeric(x$x), as.numeric(breaks))
    )
  }
  main <- "Spline with jumps"
  curves <- list(panel(main, stats::fitted(x, n_jumps = n_jumps), breaks))
  if ("spline" %in% compare) {
    curves$spline <- panel(
      "Smoothing spline", stats::fitted(x, n_jumps = 0), x$known
    )
  }
  if ("level" %in% compare) {
    index <- as.numeric(x$x)
    means <- as.numeric(tapply(x$y, index, mean))
    level <- as.numeric(stats::StructTS(means, type = "level")$fitted[, 1])
    curves$level <- panel(
      "Local level model", level[match(index, unique(index))], NULL
    )
  }
  curves <- do.call(rbind, unname(curves))
  curves$panel <- factor(curves$panel, levels = unique(curves$panel))

  out <- ggplot2::ggplot(curves, ggplot2::aes(x = .data$x)) +
    ggplot2::geom_point(ggplot2::aes(y = .data$y),
      colour = "grey65",
      size = 0.8
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = .data$fit, group = .data$segment),
      linewidth = 0.8
    ) +
    ggplot2::labs(x = xlab, y = ylab)
  if (length(breaks) > 0) {
    lines <- data.frame(
      x = breaks, panel = factor(main, levels = levels(curves$panel))
    )
    out <- out + ggplot2::geom_vline(
      data = lines, ggplot2::aes(xintercept = .data$x),
      linetype = "dashed", colour = "grey40"
    )
  }
  if (length(compare) > 0) {
    out <- out + ggplot2::facet_wrap(ggplot2::vars(.data$panel))
  }
  out
}

#' Check whether the random knots affect the result
#'
#' Refits a model over repeated random draws of the knots and reports how
#' often each number of jumps and each break is selected.
#'
#' @param object A `jump_spline` object.
#' @param draws Number of knot draws.
#' @param nbasis Number of knots in each draw. Defaults to the number in
#'   `object`.
#'
#' @return A list with two data frames: `n_jumps` (number of jumps and the
#'   share of draws selecting it) and `breaks` (break and the share of draws
#'   whose selected model includes it).
#'
#' @examples
#' set.seed(1)
#' x <- 1:150
#' y <- sin(x / 25) + 2 * (x >= 90) + rnorm(150, sd = 0.3)
#' fit <- jump_spline(x, y, max_jumps = 3, nbasis = 40)
#' knot_stability(fit, draws = 5)
#' @export
knot_stability <- function(object, draws = 20, nbasis = NULL) {
  if (!inherits(object, "jump_spline")) {
    stop("`object` must come from jump_spline().", call. = FALSE)
  }
  if (!is_count(draws, min = 1)) {
    stop("`draws` must be a whole number, 1 or more.", call. = FALSE)
  }
  if (object$engine != "fast") {
    stop("knot_stability() needs a fit with `engine = \"fast\"`.",
      call. = FALSE
    )
  }
  if (is.null(nbasis)) {
    nbasis <- length(object$id_basis)
  }
  if (nbasis >= length(object$y)) {
    stop("Every observation is a knot, so there is nothing to redraw.",
      call. = FALSE
    )
  }
  refits <- lapply(seq_len(draws), function(i) {
    jump_spline(
      object$x, object$y,
      max_jumps = max(object$path$jumps), known = object$known,
      nbasis = nbasis, weights = object$weights
    )
  })
  counts <- vapply(refits, `[[`, numeric(1), "n_jumps")
  n_jumps <- sort(unique(counts))
  index <- as.numeric(object$x)
  selected <- unlist(lapply(refits, function(fit) {
    match(as.numeric(fit$breaks[seq_len(fit$n_jumps)]), index)
  }))
  at <- sort(unique(selected))
  list(
    n_jumps = data.frame(
      n_jumps = n_jumps,
      share = tabulate(match(counts, n_jumps), length(n_jumps)) / draws
    ),
    breaks = data.frame(
      at = object$x[at],
      share = tabulate(match(selected, at), length(at)) / draws
    )
  )
}
