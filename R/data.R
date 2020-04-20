#' Data File Descriptions
#'
#' State-level Geographic Indicators
#'
#' George W. Bush’s approval ratings across multiple pollsters
#' between January 25, 2001, and October 24, 2007.
#' This is the Rda version of `allpolls.dta` supplied in the replication data,
#' with encoding of `n` variable fixed to UTF-8 via.
#' `bush_poll$n <- stringi::stri_encode(bush_poll$n, "", "UTF-8")`
#'
#' @format A dataframe with 1,534 rows and 59 variables:
#' \describe{
#'   \item{pollname}{}
#'   \item{pollcode}{}
#'   \item{dates}{}
#'   \item{approve}{}
#'   \item{disapprove}{}
#'   \item{dk}{}
#'   \item{n}{}
#'   \item{pop}{}
#'   \item{c9}{}
#'   \item{baddate}{}
#'   \item{tbdate}{}
#'   \item{tedate}{}
#'   \item{begmm}{}
#'   \item{begdd}{}
#'   \item{begyy}{}
#'   \item{endmm}{}
#'   \item{enddd}{}
#'   \item{endyy}{}
#'   \item{begdate}{}
#'   \item{enddate}{}
#'   \item{quarter}{}
#'   \item{time}{}
#'   \item{post911}{}
#'   \item{timepost}{}
#'   \item{postiraq}{}
#'   \item{timeiraq}{}
#'   \item{qtype1}{}
#'   \item{qtype2}{}
#'   \item{qtype3}{}
#'   \item{qtype4}{}
#'   \item{qtype5}{}
#'   \item{qtype6}{}
#'   \item{abc}{}
#'   \item{bloomberg}{}
#'   \item{cbsnyt}{}
#'   \item{cnntime}{}
#'   \item{fox}{}
#'   \item{gallup}{}
#'   \item{harris}{}
#'   \item{ibdcsm}{}
#'   \item{lat}{}
#'   \item{nbcwsj}{}
#'   \item{npr}{}
#'   \item{newsweek}{}
#'   \item{pew}{}
#'   \item{zogby}{}
#'   \item{ipsos}{}
#'   \item{annenberg}{}
#'   \item{poll17}{}
#'   \item{poll18}{}
#'   \item{poll19}{}
#'   \item{poll20}{}
#'   \item{poll21}{}
#'   \item{poll22}{}
#'   \item{poll23}{}
#'   \item{poll24}{}
#'   \item{poll25}{}
#'   \item{poll26}{}
#'   \item{pollshortname}{}
#' }
"bush_poll"

#' FEC Candidate Committee IDs for Presidential Candidates 2020
#'
#' This is a list of FEC candidate committee IDs for all major
#' presidential candidates of 2020 cycle.
#'
#' @format A dataframe with 30 rows and 2 variables:
#' \describe{
#'   \item{last_name}{Last name of the candidate.}
#'   \item{FEC_ID_cmte}{Principal campaign committee ID of the candidate.}
#' }
"cand_pres_2020"

