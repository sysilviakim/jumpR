#' Approval polls for George W. Bush
#'
#' Job approval polls by pollsters in the United States, with end dates from
#' January 25, 2001 to October 24, 2007. This is the file `allpolls.dta` from
#' the replication archive of Ratkovic and Eng (2010). One poll has no
#' approval figure; the paper uses the other 1,533.
#'
#' @format A data frame with 1,534 rows and 59 variables. Descriptions follow
#' the labels in the original file, which leaves some variables unlabelled.
#' \describe{
#'   \item{`pollname`, `pollshortname`, `pollcode`}{Pollster: name, short
#'     name, and numeric code.}
#'   \item{`dates`}{Field dates as text.}
#'   \item{`approve`, `disapprove`}{Percent approving and disapproving.}
#'   \item{`dk`}{Percent with no opinion, as text.}
#'   \item{`n`}{Sample size, as text; blank if not recorded.}
#'   \item{`pop`}{Population sampled, as coded in the source: `"A"`, `"RV"`,
#'     `"LV"`, `"."`, or blank.}
#'   \item{`c9`, `baddate`, `tbdate`, `tedate`}{Unlabelled working variables
#'     from the source file. `c9` is entirely missing.}
#'   \item{`begmm`, `begdd`, `begyy`, `endmm`, `enddd`, `endyy`}{Month, day,
#'     and year on which the poll began and ended.}
#'   \item{`begdate`, `enddate`}{First and last day of the poll, as `Date`.
#'     The paper uses `enddate`.}
#'   \item{`quarter`}{Calendar quarter.}
#'   \item{`time`}{Time relative to September 11, 2001, which is 1.}
#'   \item{`post911`, `timepost`}{Indicator for polls after September 11,
#'     2001, and its interaction with time.}
#'   \item{`postiraq`, `timeiraq`}{Indicator for polls after the start of the
#'     Iraq War, and time after the start.}
#'   \item{`qtype1`}{1 if the answers run from excellent to poor, 0 if they
#'     are approve or disapprove.}
#'   \item{`qtype2`}{1 if the question says "in general" or "overall".}
#'   \item{`qtype3`}{1 if the question uses the honorific "President".}
#'   \item{`qtype4`}{1 if the question uses a "not familiar" screen.}
#'   \item{`qtype5`}{1 if the question asks about the job he is doing as
#'     president, 0 if about how he is handling his job.}
#'   \item{`qtype6`}{1 if respondents are pushed to choose.}
#'   \item{`abc`, `bloomberg`, `cbsnyt`, `cnntime`, `fox`, `gallup`,
#'     `harris`, `ibdcsm`, `lat`, `nbcwsj`, `npr`, `newsweek`, `pew`,
#'     `zogby`, `ipsos`, `annenberg`}{Pollster indicators.}
#'   \item{`poll17`, `poll18`, `poll19`, `poll20`, `poll21`, `poll22`,
#'     `poll23`, `poll24`, `poll25`, `poll26`}{Indicators for `pollcode` 17
#'     to 26.}
#' }
#' @source Ratkovic, M. and Eng, K. Replication data for: Finding Jumps in
#' Otherwise Smooth Curves. Harvard Dataverse, \doi{10.7910/DVN/23151}.
#' Released under CC0 1.0.
"bush_poll"

#' Median DW-NOMINATE scores in the U.S. House
#'
#' Median first-dimension DW-NOMINATE score in each Congress, for the whole
#' House and by party, computed from the replication archive of Ratkovic and
#' Eng (2010). Higher scores are more conservative.
#'
#' @format A data frame with 109 rows and 5 variables:
#' \describe{
#'   \item{`congress`}{Number of the Congress, 1 to 109.}
#'   \item{`year`}{Year label the authors use for the whole House: 1790 for
#'     the 1st Congress, 2006 for the 109th.}
#'   \item{`all`}{Median over all members.}
#'   \item{`democrat`}{Median over Democrats (party codes 100 to 199).
#'     Missing in Congresses without any.}
#'   \item{`non_democrat`}{Median over the non-Democratic group used in the
#'     paper (party codes 200 to 299, and 29). Missing in Congresses without
#'     any.}
#' }
#' @details
#' In the party series of the paper's Table 2, breaks are labelled two years
#' earlier than `year` here. The Democratic break at the 72nd Congress is
#' 1932 in this data set and 1930--1932 in the table.
#' @source Ratkovic, M. and Eng, K. Replication data for: Finding Jumps in
#' Otherwise Smooth Curves. Harvard Dataverse, \doi{10.7910/DVN/23151}.
#' Released under CC0 1.0.
"nominate_median"
