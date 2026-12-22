#' Read and validate menhaden landings data
#'
#' Validates long-format menhaden landings (one row per year and EPU), as
#' returned by [get_menhaden_data()] or saved from it (e.g. `menhaden.rds`).
#' Used by [create_comdat_automated()].
#'
#' @param menhaden Either a path to an `.rds` file or a data frame, with
#'   columns `year`, `EPU`, `metric_tons` and `dollars` (and optionally `species`).
#'
#' @return tibble. The validated data, with numeric `year`, sorted by `EPU` and `year`.
#'   Stops with an error if any check fails.
#'
#' @section Checks:
#' * required columns present; `year`, `metric_tons` and `dollars` numeric
#' * EPU values are exactly `MAB` and `GOM`
#' * one species only (if a `species` column is present)
#' * no duplicate year x EPU rows
#' * no missing or negative `metric_tons` or `dollars`
#'
#' @examples
#' \dontrun{
#' mh <- clean_menhaden_data("path/to/menhaden.rds")
#' mh <- clean_menhaden_data(get_menhaden_data(
#'   input_path_foss = "...", input_path_foss_nc = "...", input_path_accsp = "..."
#' ))
#' }
#'
#' @importFrom dplyr arrange mutate
#' @importFrom tibble as_tibble
#'
#' @export
#'

clean_menhaden_data <- function(menhaden) {
  # 1. Read ----
  if (is.character(menhaden)) {
    if (length(menhaden) != 1 || !file.exists(menhaden)) {
      stop("Menhaden file not found: ", menhaden)
    }
    mh <- readRDS(menhaden)
  } else {
    mh <- menhaden
  }
  if (!is.data.frame(mh)) {
    stop("Menhaden data must be a data frame")
  }

  # 2. Validate ----
  req <- c("year", "EPU", "metric_tons", "dollars")
  miss <- setdiff(req, names(mh))
  if (length(miss) > 0) {
    stop("Menhaden data are missing columns: ", paste(miss, collapse = ", "))
  }
  if (
    !is.numeric(mh$year) ||
      !is.numeric(mh$metric_tons) ||
      !is.numeric(mh$dollars)
  ) {
    stop("Menhaden 'year', 'metric_tons' and 'dollars' must be numeric")
  }
  if (!all(c("MAB", "GOM") %in% mh$EPU)) {
    stop("Menhaden data must contain EPU values 'MAB' and 'GOM'")
  }
  extra_epu <- setdiff(unique(mh$EPU), c("MAB", "GOM"))
  if (length(extra_epu) > 0) {
    stop("Unexpected menhaden EPU values: ", paste(extra_epu, collapse = ", "))
  }
  if ("species" %in% names(mh) && length(unique(mh$species)) > 1) {
    stop(
      "Menhaden data contain more than one species: ",
      paste(unique(mh$species), collapse = ", ")
    )
  }
  if (anyDuplicated(as.data.frame(mh)[, c("year", "EPU")]) > 0) {
    stop("Menhaden data have duplicate year x EPU rows")
  }
  for (v in c("metric_tons", "dollars")) {
    if (any(is.na(mh[[v]]))) {
      stop("Menhaden data have missing ", v, " values")
    }
    if (any(mh[[v]] < 0)) {
      stop("Menhaden data have negative ", v, " values")
    }
  }

  # 3. Return ----
  out <- mh |>
    tibble::as_tibble() |>
    dplyr::mutate(year = as.numeric(year)) |>
    dplyr::arrange(EPU, year)

  return(out)
}
