# jumpR 0.1.0

* First release.
* `jump_spline()` implements the sequential segmentation spline of Ratkovic and Eng (2010), with support for known breaks, observation weights, and numeric, `Date`, or `POSIXct` indices.
* `engine = "fast"` is a new solver. `engine = "gss"` follows the authors' original code.
* `knot_stability()` checks whether the random knot draw affects the result.
* Data sets: `bush_poll` and `nominate_median`.
* Vignettes: "Getting started with jumpR" and "Replicating Ratkovic and Eng (2010)".
