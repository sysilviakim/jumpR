## Builds `bush_poll` from allpolls.dta in the authors' Dataverse deposit
## (doi:10.7910/DVN/23151, CC0 1.0). Run from the package root.
raw <- foreign::read.dta("data-raw/original/allpolls.dta")
bush_poll <- as.data.frame(lapply(raw, identity), stringsAsFactors = FALSE)
## Four sample sizes hold only a Latin-1 non-breaking space: no value.
blank <- vapply(
  bush_poll$n, function(v) identical(charToRaw(v), as.raw(0xa0)), logical(1)
)
bush_poll$n[blank] <- ""
is_text <- vapply(bush_poll, is.character, logical(1))
stopifnot(!any(grepl("[^ -~]", unlist(bush_poll[is_text]), useBytes = TRUE)))
save(bush_poll, file = "data/bush_poll.rda", compress = "xz")
