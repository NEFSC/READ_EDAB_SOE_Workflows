#' Check and clean a commercial data pull
#'
#' Runs integrity checks on the output of [get_commercial_data()] and, when
#' recent landings have missing value, fills them with [adjusted_revenue()].
#' The adjustment runs only when [missing_revenue_check()] says it is needed,
#' so it stops running on its own once the source data are fixed.
#'
#' [get_commercial_data()] itself is unchanged, so legacy workflows are not affected.
#'
#' @param commercial_data List. Output of [get_commercial_data()], with
#'   elements `comdat` and `bennet`, each holding a `comland` data frame.
#' @param channel An object inherited from DBIConnection-class (needed only
#'   when the revenue adjustment runs).
#' @param ref_year Numeric. Reference year for dollar values; use
#'   [get_reference_period()] so it matches the pull.
#' @param ref_month Numeric. Reference month (default 1).
#' @param threshold Numeric. Share of recent landings with missing value above
#'   which the adjustment runs (default 0.01). Passed to [missing_revenue_check()].
#' @param n_years Integer. Number of most recent years checked (default 5).
#'
#' @return list. `commercial_data`, with `comdat` and `bennet` adjusted if
#'   needed, plus:
#' \item{cleaning}{list: `years` (range of the pull), `check_years` (years
#'   checked for missing value), `missing_share` (share of recent landings with
#'   missing value), `revenue_adjusted` (logical), `adjustment` (summary from
#'   [adjusted_revenue()], or `NULL`)}
#'
#' @examples
#' \dontrun{
#' channel <- dbutils::connect_to_database("server", "user")
#' ref <- get_reference_period()
#' raw <- get_commercial_data(channel)
#' cleaned <- clean_commercial_data(raw, channel, ref$ref_year, ref$ref_month)
#' cleaned$cleaning
#' }
#'
#' @export
#'

clean_commercial_data <- function(
  commercial_data,
  channel,
  ref_year,
  ref_month = 1,
  threshold = 0.01,
  n_years = 5
) {
  # 1. Integrity checks ----
  for (nm in c("comdat", "bennet")) {
    cl <- commercial_data[[nm]]$comland
    if (is.null(cl) || nrow(cl) == 0) {
      stop("Pull returned no rows for '", nm, "'")
    }
  }
  years <- range(as.numeric(commercial_data$comdat$comland$YEAR), na.rm = TRUE)

  # 2. Missing revenue check ----
  chk <- missing_revenue_check(
    commercial_data$comdat,
    n_years = n_years,
    threshold = threshold
  )

  # 3. Adjust if needed ----
  adjustment <- NULL
  if (chk$needed) {
    # get_commercial_data() returns bennet as a copy of comdat; adjust once if so
    same <- identical(
      commercial_data$comdat$comland,
      commercial_data$bennet$comland
    )
    commercial_data$comdat <- adjusted_revenue(
      commercial_data$comdat,
      channel,
      ref_year = ref_year,
      ref_month = ref_month
    )
    if (same) {
      commercial_data$bennet <- commercial_data$comdat
    } else {
      commercial_data$bennet <- adjusted_revenue(
        commercial_data$bennet,
        channel,
        ref_year = ref_year,
        ref_month = ref_month
      )
    }
    adjustment <- commercial_data$comdat$revenue_adjustment
  }

  # 4. Return ----
  commercial_data$cleaning <- list(
    years = years,
    check_years = chk$years,
    missing_share = chk$share,
    revenue_adjusted = chk$needed,
    adjustment = adjustment
  )

  return(commercial_data)
}
