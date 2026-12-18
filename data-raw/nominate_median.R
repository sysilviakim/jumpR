## Builds `nominate_median` from NOMINATE_house.txt in the authors' Dataverse
## deposit (doi:10.7910/DVN/23151, CC0 1.0). The raw file is 3 MB and is not
## kept in this repository; pass its path as the first argument.
## Definitions follow NOMINATE1_PA.R.
raw_path <- commandArgs(trailingOnly = TRUE)[1]
raw <- read.table(raw_path)
is_dem <- raw$V5 %in% 100:199
is_nondem <- raw$V5 %in% c(200:299, 29)

median_by <- function(keep) {
  m <- tapply(raw$V7[keep], raw$V1[keep], median)
  as.numeric(m[match(1:109, as.integer(names(m)))])
}
nominate_median <- data.frame(
  congress = 1:109,
  year = seq(1790L, 2006L, by = 2L),
  all = median_by(rep(TRUE, nrow(raw))),
  democrat = median_by(is_dem),
  non_democrat = median_by(is_nondem)
)
stopifnot(!anyNA(nominate_median$all))
save(nominate_median, file = "data/nominate_median.rda", compress = "xz")
