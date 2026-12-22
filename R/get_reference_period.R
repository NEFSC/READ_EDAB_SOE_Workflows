#' Reference period for commercial dollar values
#'
#' Returns the reference year and month used to express commercial revenue in
#' constant dollars. Uses the same rule as [get_commercial_data()]: the end
#' year is the current year, or the previous year when run January-April, and
#' the reference period is January of the year before the end year.
#'
#' If the rule in [get_commercial_data()] changes, change it here too.
#'
#' @param date Date (or something `as.Date()` accepts). Default `Sys.Date()`.
#'
#' @return list
#' \item{ref_year}{numeric. Reference year}
#' \item{ref_month}{numeric. Reference month (1)}
#'
#' @examples
#' get_reference_period(as.Date("2026-12-07")) # ref_year 2025
#' get_reference_period(as.Date("2027-03-01")) # ref_year 2025
#'
#' @export
#'

get_reference_period <- function(date = Sys.Date()) {
  date <- as.Date(date)
  end_year <- as.numeric(format(date, "%Y"))
  if (as.numeric(format(date, "%m")) <= 4) {
    end_year <- end_year - 1
  }

  return(list(ref_year = end_year - 1, ref_month = 1))
}
