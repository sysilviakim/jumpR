# Authors' Mixpen_PA.R (2009), patched ONLY for gss >= 3.0 API changes:
#  (P1) partial: matrix -> formula + data.frame (gss now calls
#       model.frame(partial, data)).
#  (P2) summary.ssanova is no longer exported -> summary(ss1).
# Everything else is verbatim, including the NA-ordering bug.
library(gss)

mix.pen <- function(index, y, k = 6, a = 1.4, monitor = TRUE, nbasis = NULL,
                    cont.scale = FALSE, weights = NULL, type = NULL,
                    random = NULL, method = "m", ...) {
  y <- y[!is.na(y)]
  index <- index[!is.na(y)]
  index.orig <- index
  y <- as.vector(as.numeric(y))
  index <- as.numeric(index)
  breaks <- partial.use <- BIC.i <- which.date <- lambda.i <- fitted <- NULL
  ss.fit <- final.fit <- NULL
  if (is.null(nbasis)) nbasis <- max(30, ceiling(10 * length(y)^(2 / 9)))
  id.basis <- sample(1:length(y), nbasis)

  for (i in 1:k) {
    # (P1)
    if (is.null(partial.use)) {
      pdat <- list()
      pform <- NULL
    } else {
      pdat <- as.data.frame(partial.use)
      names(pdat) <- paste0("V", seq_len(ncol(pdat)))
      pform <- stats::as.formula(paste("~", paste(names(pdat), collapse = "+")))
    }
    ss1 <- ssanova(y ~ index,
      data = pdat, id.basis = id.basis,
      partial = pform, alpha = a, weights = weights, type = type,
      random = random, method = method
    )
    final.fit <- cbind(final.fit, fitted(ss1))
    ss1.res <- tapply(y - fitted(ss1), index, FUN = mean)
    n.res <- length(ss1.res)
    t1 <- (cumsum(ss1.res) - cumsum(ss1.res) / (1:n.res)) -
      rev((cumsum(rev(ss1.res)) - cumsum(rev(ss1.res)) / (1:n.res)))
    var1 <- cumsum((ss1.res - cumsum(ss1.res) / 1:n.res)^2) / 1:n.res +
      rev(cumsum((rev(ss1.res) - cumsum(rev(ss1.res)) / 1:n.res)^2) / 1:n.res)
    t2 <- lm(t1 ~ unique(index))$res / var1^.5
    test.stat <- which(abs(t2) == max(abs(t2)))

    n.BIC <- nbasis
    # (P2)
    sm <- summary(ss1)
    BIC.i[i] <- sm$pen / sm$sigma^2 + log(length(y)) * (i) -
      .5 * log(n.BIC) * (i) + .5 * i * log(2 * pi)
    if (monitor == TRUE) print(c(BIC.i[i], test.stat))
    which.date[i] <- test.stat
    break.date <- unique(index)[which.date[i] - 1]
    partial.next <- (index > break.date) * 1
    partial.use <- cbind(partial.use, partial.next)
  }
  fitted <- final.fit[, which(min(BIC.i) == BIC.i)]
  y <- fitted
  output <- list(
    y = fitted, BIC = BIC.i, breaks = unique(index.orig)[which.date],
    min.BIC = sort(BIC.i, index.return = TRUE)$ix[1],
    breaks.num = sort(BIC.i, index.return = TRUE)$ix[1] - 1
  )
  if (cont.scale) {
    output$breaks <- unique(index.orig)[which.date] * .5 +
      unique(index.orig)[which.date - 1] * .5
  }
  invisible(output)
}
