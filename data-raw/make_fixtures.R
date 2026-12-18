## Gold-standard fixtures from the authors' algorithm, patched only for the
## gss >= 3.0 API (see mixpen_orig_patched.R). Run from the package root.
source("data-raw/mixpen_orig_patched.R")
load("data/bush_poll.rda")
load("data/nominate_median.rda")

gold <- function(x, y, k, nbasis, seed) {
  keep <- !is.na(y)
  x <- x[keep]
  y <- y[keep]
  set.seed(seed)
  id_basis <- sample(1:length(y), nbasis) # the draw mix.pen() makes
  set.seed(seed)
  fit <- mix.pen(x, y, k = k, nbasis = nbasis, monitor = FALSE)
  list(
    k = k, id_basis = id_basis, bic = fit$BIC,
    breaks = as.numeric(fit$breaks), n_jumps = fit$breaks.num,
    fitted = as.numeric(fit$y)
  )
}

nm <- nominate_median
n_obs <- function(v) sum(!is.na(v))
fixtures <- list(
  congress = gold(nm$year, nm$all, 6, n_obs(nm$all), 1),
  democrat = gold(nm$year, nm$democrat, 6, n_obs(nm$democrat), 1),
  ## k = 4: the original selects 1852 twice and crashes at k = 5
  non_democrat = gold(nm$year, nm$non_democrat, 4, n_obs(nm$non_democrat), 1)
)

b <- bush_poll[!is.na(bush_poll$approve), ]
b <- b[order(as.Date(b$enddate)), ]
for (s in 1:5) {
  fixtures[[paste0("bush_", s)]] <-
    gold(as.numeric(as.Date(b$enddate)), as.numeric(b$approve), 5, 200, s)
}
attr(fixtures, "versions") <- c(
  R = as.character(getRversion()), gss = as.character(packageVersion("gss"))
)
saveRDS(fixtures, "tests/testthat/fixtures/gold.rds", version = 2)
for (nme in names(fixtures)) {
  f <- fixtures[[nme]]
  cat(
    nme, "| BIC", round(f$bic, 2), "| jumps", f$n_jumps, "| breaks",
    f$breaks, "\n"
  )
}
