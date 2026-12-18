# jumpR

jumpR finds jumps in an otherwise smooth series by implementing the sequential segmentation spline method from Ratkovic, Marc T., and Kevin H. Eng. 2010. “Finding Jumps in Otherwise Smooth Curves: Identifying Critical Events in Political Processes.” Political Analysis 18(1): 57–77. doi:[10.1093/pan/mpp032](https://doi.org/10.1093/pan/mpp032).

## Installation

```r
# install.packages("remotes")
remotes::install_github("sysilviakim/jumpR")
```

## Example

George W. Bush's approval ratings jump after September 11, 2001 and again at the start of the Iraq War.

```r
library(jumpR)

polls <- subset(bush_poll, !is.na(approve))
set.seed(1)
fit <- jump_spline(polls$enddate, polls$approve)
fit
summary(fit)
plot(fit, compare = c("spline", "level"), xlab = "Date", ylab = "Approval (%)")
```

Add a break you already know about with `known`:

```r
jump_spline(polls$enddate, polls$approve, known = as.Date("2001-09-12"))
```

For more, see `vignette("jumpR")` and `vignette("replication", package = "jumpR")`.

## Random knots

With more than 200 observations, the spline uses a random subset of them as knots. Set a seed, and check that the draw does not drive the result:

```r
knot_stability(fit, draws = 20)
```

## Notes

This package differs from the original authors' code, but replicates the key results in the paper.

- **Congress (Table 2 of the paper):** the BIC values match within 0.02, and the selected breaks are the same.
- **Bush (Table 1):** the selected breaks are the same, September 12, 2001 and March 20, 2003. The BIC values differ from the printed ones. The authors' code does not reproduce the printed values on the current version of gss either. The choice of two jumps is a close call. The BIC slightly prefers a third, on September 20, 2001, when every poll is a knot, and usually does when the smoothing parameter may go below the limit gss sets.

The default solver, `engine = "fast"`, is the package's own. On the Bush data it takes about 1 second instead of 33, and it computes the smoothing criterion more accurately than gss when knots lie very close together. `engine = "gss"` follows the authors' code, which calls `gss::ssanova()`; use it to match that code exactly. The two can disagree on the Bush data: in one of five knot draws, gss chose three jumps and the default chose two.

## Credit

Marc T. Ratkovic and Kevin H. Eng developed the method and wrote the original R code. jumpR is a separate implementation, and any errors in this package are mine and not theirs. The two data sets come from their [replication archive](https://doi.org/10.7910/DVN/23151), which they released under CC0 1.0. If you use jumpR in published work, please cite their paper.
