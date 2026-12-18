gold <- readRDS(test_path("fixtures", "gold.rds"))

bush_series <- function() {
  polls <- bush_poll[!is.na(bush_poll$approve), ]
  polls[order(polls$enddate), c("enddate", "approve")]
}

step_series <- function(n = 120, at = 70, size = 3, sd = 0.3) {
  x <- seq_len(n)
  list(x = x, y = sin(x / 20) + size * (x >= at) + stats::rnorm(n, sd = sd))
}
