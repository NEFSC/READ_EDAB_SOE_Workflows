#' Create comdat with updated menhaden landings and value
#'
#' Wraps [create_comdat()] for the automated workflow. Menhaden landings come
#' from long-format menhaden data (see [clean_menhaden_data()]) instead of the
#' wide `menhadenEOF.rds` file, and menhaden value, which [create_comdat()] sets
#' to 0, is added to comdat revenue after converting it from nominal dollars to
#' the pull's reference-year dollars.
#'
#' [create_comdat()] itself is unchanged, so legacy workflows are not affected.
#'
#' @details
#' * Menhaden years outside the commercial pull's years are dropped, so comdat
#'   gets no menhaden-only rows.
#' * Menhaden value is added only in year x EPU cells where the pull has
#'   revenue (comland value data begin in 1982), to `Revenue`,
#'   `<guild> Revenue` and `<guild> <council> managed species - Revenue`, with
#'   guild and council looked up for NESPP3 221 in the species list, and to the
#'   menhaden rows of `comdat_species`.
#' * Deflation uses comlandr's deflator series (`extdata/fred/fred.rds`):
#'   value * deflator(ref_year, ref_month) / mean deflator of the menhaden year.
#'
#' @param input_path_comdat Character string. Path to the commercial pull
#'   (`commercial_comdat_data_*.rds`).
#' @param input_path_species Character string. Path to `SOE_species_list_24.rds`.
#' @param menhaden Path or data frame of long-format menhaden data; passed to
#'   [clean_menhaden_data()].
#' @param ref_year Numeric. Reference year of the pull's dollar values; use
#'   [get_reference_period()].
#' @param ref_month Numeric. Reference month (default 1).
#'
#' @return list
#' \item{comdat}{`ecodata::comdat` data frame}
#' \item{comdat_species}{species data used to create the `comdat` indicator}
#' \item{menhaden}{list for logging: `years` (menhaden years used),
#'   `revenue_vars`, `value_nominal`, `value_real` (dollars added), `cells`
#'   (year x EPU cells with value added), `partial_deflator_years`}
#'
#' @examples
#' \dontrun{
#' ref <- get_reference_period()
#' out <- create_comdat_automated(
#'   input_path_comdat = "path/to/commercial_comdat_data.rds",
#'   input_path_species = "path/to/SOE_species_list_24.rds",
#'   menhaden = "path/to/menhaden.rds",
#'   ref_year = ref$ref_year
#' )
#' }
#'
#' @export
#'

create_comdat_automated <- function(
  input_path_comdat,
  input_path_species,
  menhaden,
  ref_year,
  ref_month = 1
) {
  # 1. Check inputs ----
  if (!(file.exists(input_path_comdat) && file.exists(input_path_species))) {
    stop(
      "One or more of the input files are not present in the location specified"
    )
  }
  menhaden <- clean_menhaden_data(menhaden)
  years <- range(
    as.numeric(readRDS(input_path_comdat)$comland$YEAR),
    na.rm = TRUE
  )

  # 2. Landings: menhaden in the wide layout create_comdat() expects ----
  menhaden_wide <- tidy_menhaden(menhaden, years)
  tmp <- tempfile("menhaden_tidy_", fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(menhaden_wide, tmp)

  comdat <- create_comdat(
    input_path_comdat = input_path_comdat,
    input_path_species = input_path_species,
    input_path_menhaden = tmp
  )

  # 3. Revenue: add deflated menhaden value ----
  res <- add_menhaden_value(
    comdat,
    menhaden,
    input_path_species,
    years = years,
    ref_year = ref_year,
    ref_month = ref_month
  )

  # 4. Return ----
  return(list(
    comdat = res$comdat,
    comdat_species = res$comdat_species,
    menhaden = c(list(years = range(menhaden_wide$year)), res$info)
  ))
}
