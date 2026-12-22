#' Check an indicator data frame
#'
#' Checks that an indicator has the standard ecodata structure. Stops with an
#' error if it does not.
#'
#' @param df Data frame. The indicator (e.g. `comdat`, `bennet`).
#' @param name Character string. Name used in messages.
#' @param required Character vector. Required columns.
#'
#' @return Invisibly, a list
#' \item{rows}{number of rows}
#' \item{n_vars}{number of distinct `Var` values}
#' \item{years}{first and last `Time`}
#'
#' @examples
#' \dontrun{
#' check_indicator(readRDS("path/to/comdat.rds"), "comdat")
#' }
#'
#' @export
#'

check_indicator <- function(
  df,
  name = "indicator",
  required = c("Time", "Var", "Value", "EPU", "Units")
) {
  if (!is.data.frame(df) || nrow(df) == 0) {
    stop(name, " is empty or not a data frame")
  }
  missing_cols <- setdiff(required, names(df))
  if (length(missing_cols) > 0) {
    stop(name, " is missing columns: ", paste(missing_cols, collapse = ", "))
  }
  if (all(is.na(df$Value))) {
    stop(name, " has no non-missing values")
  }

  return(invisible(list(
    rows = nrow(df),
    n_vars = length(unique(df$Var)),
    years = range(as.numeric(df$Time), na.rm = TRUE)
  )))
}
