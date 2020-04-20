#' Run Sequential Segmentation Spline Method
#'
#' This algorithm selects the break point through
#' repeated application of Sen and Srivastava's algorithm.
#'
#' This function is a slightly modified version of `Mixpen_PA.R`
#' available at the replication data and code of
#' Ratkovic and Eng (2009) Finding Jumps in Otherwise Smooth Curvse
#' (https://doi.org/10.1093/pan/mpp032), which is available at
#' https://doi.org/10.7910/DVN/23151.
#' The original dataset and code were created on Oct 31, 2013.
#' The modifications applied are mostly cosmetic for better readability,
#' and the function name was changed from `mix.pen` to `mix_pen`.
#' In line 45, a default weight was initialized if not given.
#' The ellipsis argument is supplied to `gss::ssanova`.
#' Otherwise, the function is no different than the original function.
#'
#' @importFrom rlang ":="
#' @importFrom purrr map
#' @importFrom dplyr "%>%"
#' @importFrom dplyr bind_cols
#' @importFrom dplyr select
#' @importFrom dplyr starts_with
#' @importFrom gss ssanova
#' @importFrom gss predict1
#' @importFrom stats lm
#' @importFrom tibble tibble
#'
#' @param index A vector of indices upon which `y` values are observed,
#' that is to be used in the `ssanova` formula.
#' @param y A vector of observed time-series data that is to be used in the
#' `ssanova` formula.
#' @param k Number of jumps to search for.
#' @param a
#' Parameter modifying GCV or Mallows' CL.
#' This is used in `ssanova`'s `alpha`.
#' Larger absolute values yield smoother fits;
#' negative value invokes a stable and more accurate GCV/CL evaluation
#' algorithm but may take two to five times as long.
#' Ignored when method = "m".
#' See `gss` package document for details.
#' @param monitor Whether to print the test statistics result.
#' Defaults to TRUE
#' @param nbasis
#' Number of "knots" to be selected. Ignored when id.basis is supplied.
#' This is used in `ssanova`'s `nbasis`.
#' See `gss` package document for details.
#' @param cont.scale Whether breaks are on continuous scale.
#' Defaults to FALSE.
#' @param weights
#' Optional vector of weights to be used in the fitting process.
#' This is used in `ssanova`'s `weights`.
#' See package `gss` document for details.
#' @param type
#' List specifying the type of spline for each variable.
#' This is used in `ssanova`'s `type`.
#' See `gss` package document for details.
#' @param random
#' Input for parametric random effects in nonparametric mixed-effect models.
#' This is used in `ssanova`'s `random`.
#' See `gss` package document for details.
#' @param method
#' Method for smoothing parameter selection.
#' Supported are method="v" for GCV,
#' method="m" for GML (REML), and method="u" for Mallows' CL.
#' This is used in `ssanova`'s `method`.
#' See `gss` package document for details.
#' @param ... Any other parameters to call for `gss::ssanova`.
#'
#' @return A list of outputs from the sequential segmentation spline method.
#'
#' @export

mix_pen <- function(index,
                    y,
                    k = 6,
                    a = 1.4,
                    monitor = TRUE,
                    nbasis = NULL,
                    cont.scale = FALSE,
                    weights = NULL,
                    type = NULL,
                    random = NULL,
                    method = "m",
                    ...) {

  # Format the variables
  y <- y[!is.na(y)]             ## Get rid of NA values.
  index <- index[!is.na(y)]     ## Within the non-NA values, get the index
  index.orig <- index           ## Copy it to somewhere else
  y <- as.vector(as.numeric(y)) ## Turn y to a numeric vector
  index <- as.numeric(index)    ## Turn index to a numeric vector (is Date)

  # Initialize
  # Note that ss.fit, breaks, lambda.i were defined in the original function
  # but were not used in the end.
  ss.fit <- final.fit <- breaks <- partial.use <- breaks.orig <-
    BIC.i <- which.date <- lambda.i <- fitted <- equation.curr <- NULL

  # If nbasis or weights is not provided, initialize (Rationale in Gu 2002)
  # Sample from nbasis the length of y. Note that length(y) > basis required
  if (is.null(nbasis)) {
    nbasis <- max(30, ceiling(10 * length(y)^(2 / 9)))
  }
  id.basis <- sample(seq(length(y)), nbasis)
  if (is.null(weights)) {
    weights <- 0 * y + 1
  }

  # Start the loop here

  ss_storage <- list()

  for (i in seq(k)) {

    # Do the spline step:
    # "Fit smoothing spline ANOVA models in Gaussian regression"

    if (i == 1) {

      ## id.basis: Index designating selected "knots"
      ## partial : Optional symbolic description of parametric terms
      ##           in partial spline models (by i == 1, this is NULL)
      ## weights : Optional vector of weights to be used in the fitting process
      ## method  : Method for smoothing parameter selection.
      ##           Supported are "v" for GCV, "m" for GML (REML),
      ##           and "u" or Mallows CL
      ## *NOTE* that this sometimes fails during optimization,
      ## and ssanova0 is faster esp. when using full basis.
      ## However, I am yet to write predict1.ssanova0 so will stick to ssanova

      ss1 <- ssanova(
        y ~ index, id.basis = id.basis, partial = partial.use,
        weights = weights, method = method, ...
      )
      ss_storage[[paste0("ss1_", i)]] <- ss1
      ss_storage[[paste0("partial_", i)]] <- partial.use
    }

    if (i > 1) {
      ## args 'partial' changes
      ss1 <- ssanova(
        y ~ index, id.basis = id.basis, partial = equation.curr,
        weights = weights, method = method, ...
      )
      ss_storage[[paste0("ss1_", i)]] <- ss1
      ss_storage[[paste0("partial_", i)]] <- equation.curr
    }

    final.fit <- cbind(final.fit, fitted(ss1))

    ## Create residuals (same as y - fitted(ss1))
    ss1.res <- tapply(y - fitted(ss1), index, FUN = mean)
    n.res <- length(ss1.res) # Length of residuals

    ## Test statistics (Equation (7))
    t1 <- (cumsum(ss1.res) - cumsum(ss1.res) / (1:n.res)) -
      rev((cumsum(rev(ss1.res)) - cumsum(rev(ss1.res)) / (1:n.res)))
    var1 <- cumsum((ss1.res - cumsum(ss1.res) / 1:n.res)^2) / 1:n.res +
      rev(cumsum((rev(ss1.res) - cumsum(rev(ss1.res)) / 1:n.res)^2) / 1:n.res)
    t2 <- lm(t1 ~ unique(index))$res / var1^.5
    test.stat <- which(abs(t2) == max(abs(t2)))

    # Do the BIC and format the partial splines step (Equation (8))

    ## Number of randomly selected knots, aka n* in equation
    n.BIC <- nbasis
    BIC.i[i] <- summary(ss1)$penalty / summary(ss1)$sigma^2 +
      log(length(y)) * (i) - .5 * log(n.BIC) * (i) + .5 * i * log(2 * pi)

    if (monitor == TRUE) {
      message(
        paste0(
          "Before adding date ",
          as.Date(as.numeric(names(test.stat)), origin = "1970-01-01"), ",\n",
          "BIC statistic is ", BIC.i[i]
        )
      )
    }

    ## Store test statistics
    which.date[i] <- test.stat
    break.date <- unique(index)[which.date[i] - 1]
    ## Vector of 0s and 1s (day of break and after)
    partial.next <- (index > break.date) * 1

    # Guards against linearly dependent partial splines. Otherwise
    # "gss error in ssanova: unpenalized terms are linearly dependent"
    # if (unique(which.date) == length(which.date))

    ## partial.use becomes a matrix once both are vectors (i.e., neither NULL)
    partial.use <- cbind(partial.use, partial.next)
    colnames(partial.use) <- paste0("V", seq(ncol(partial.use)))
    equation.curr <- "~ V1"
    partial.use <- data.frame(partial.use)

    if (i > 1) {
      for (i.name in 2:ncol(partial.use)) {
        ## So this becomes ~ V1, then ~ V1 + V2, ...
        equation.curr <- paste(equation.curr, "+", names(partial.use)[i.name])
      }

      ## This is where all the msg noise is coming from
      ## detach(partial.use)
    }
    ## Per good practice guideline in '?attach' must change later
    ## See Google Style Guide
    ## attach(partial.use)
  }

  fitted <- final.fit[, which(min(BIC.i) == BIC.i)]

  ## Calculate the magnitude of the jump, if any
  jumps <- list()

  if (which(min(BIC.i) == BIC.i) > 1) {

    ## Correct ss
    ss1 <- ss_storage[[paste0("ss1_", which(min(BIC.i) == BIC.i))]]

    ## "V1", "V2", ...
    for (var in as.vector(attr(ss1$partial$mt, "term.labels"))) {

      ## Where is the jump?
      jumps[[paste0("jump", as.numeric(substr(var, 2, 2)), "_ind")]] <-
        min(which(ss1$mf[[var]] == 1))

      ## What is the magnitude of the jump?
      jumps[[paste0("jump", as.numeric(substr(var, 2, 2)), "_size")]] <-
        predict1(
          ss1,
          new = list(
            tibble(!!as.name(var) := 1),
            tibble(!!as.name(var) := 0)
          ),
          inc = var
        )
    }
  }

  ## Adjusted smoothing splines?
  y_adjusted <- fitted
  breaks.num <- sort(BIC.i, index.return = TRUE)$ix[1] - 1

  if (breaks.num > 0) {
    for (i in 1:(breaks.num)) {
      y_adjusted[
        (jumps[[paste0("jump", i, "_ind")]]):length(y)
      ] <-
        y_adjusted[
          (jumps[[paste0("jump", i, "_ind")]]):length(y)
        ] -
        as.numeric(jumps[[paste0("jump", i, "_size")]]$fit)
    }
  }

  # Format the output
  output <- list(
    index = index,
    y = fitted,
    ss1 = ss1,
    BIC = BIC.i,
    weights = weights,
    breaks = unique(index.orig)[which.date],
    min.BIC = sort(BIC.i, index.return = TRUE)$ix[1],
    breaks.num = breaks.num,
    jump_size = jumps,
    y_adjusted = y_adjusted,
    nbasis = nbasis
  )

  output$breaks_selected <-
    as.Date(output$breaks, origin = "1970-01-01")[seq(output$breaks.num)]

  if (cont.scale) {
    output$breaks <- unique(index.orig)[which.date] * .5 +
      unique(index.orig)[which.date - 1] * .5
  }
  invisible(output)
}
