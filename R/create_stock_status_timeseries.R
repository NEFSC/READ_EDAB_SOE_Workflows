#' Function to create B/Bmsy and F/Fmsy time series from `stocksmart`
#'
#'
#' @param input_path_present_key Character string. Full path to a key indicating which stocks have matching units for the most recent assessment data
#' @param input_path_historic_key Character string. Full path to a key indicating which assessments to drop from the historic time series due to unit mismatches
#'
#' @note
#' The input keys are used to filter the `StockSmart` data based on unit matching between the MSY value and the timeseries unit.
#' Input keys are created with:
#' \dontrun{
#' create_msy_present(type = "for_review")
#' create_msy_historic(type = "for_review")
#' }
#' and then edited by hand to add columns `units_match` and `can_be_converted`.
#'
#'
#' @examples
#' \dontrun{
#' # create the ecodata::stock_status_timeseries indicator
#' create_stock_status_timeseries(input_path_present_key <- "path/to/input.csv",
#'                          input_path_historic_key <- "path/to/input.csv")
#'
#' }
#'
#'
#' @return ecodata::stock_status_timeseries data frame
#'
#' @export

create_stock_status_timeseries <- function(
  input_path_present_key = # "\\\\nefscdata\\EDAB_Resources\\static_workflow_inputs\\msy_conversions_present_reviewed.csv"
  here::here("data-raw/msy_conversions_present_reviewed.csv"),
  input_path_historic_key = # "\\\\nefscdata\\EDAB_Resources\\static_workflow_inputs\\msy_conversions_historic_reviewed.csv"
  here::here("data-raw/msy_conversions_historic_reviewed.csv")
) {
  ### read in keys ----
  units_check_present <- read.csv(input_path_present_key) |>
    dplyr::select(
      common_name,
      stock_area,
      metric,
      units_match,
      can_be_converted
    )

  units_check_historic <- read.csv(input_path_historic_key)

  ### "kobe plot over time" ----
  ## simplest time series -- pull b/bmsy and f/fmsy directly

  kobe_output <- stocksmart::stock_assessment_summary |>
    dplyr::filter(
      jurisdiction %in% c("NEFMC", "MAFMC", "NEFMC / MAFMC"),
      review_result == "Full acceptance"
    ) |>
    dplyr::select(
      common_name,
      stock_area,
      jurisdiction,
      assessment_year,
      f_over_fmsy,
      b_over_bmsy
    ) |>
    tidyr::pivot_longer(
      cols = c(f_over_fmsy, b_over_bmsy),
      names_to = "metric",
      values_to = "value"
    ) |>
    dplyr::mutate(
      metric = dplyr::case_when(
        metric == "f_over_fmsy" ~ "f_fmsy",
        metric == "b_over_bmsy" ~ "b_bmsy"
      )
    ) |>
    dplyr::rename(year = assessment_year)

  ### easy time series -- most recent interpretation of msys time series ----

  present_output <- create_msy_present(type = "for_analysis") |>
    # filter out stocks where units don't match
    dplyr::left_join(units_check_present) |>
    ## none of the stocks with unit mismatches can be fixed with a thousand mt conversion
    ## but the can_be_converted column is there in case that changes
    dplyr::filter(units_match == TRUE | can_be_converted) |>
    # calculate msy
    dplyr::mutate(over_msy = ts_value / msy_value) |>
    dplyr::select(
      common_name,
      stock_area,
      jurisdiction,
      metric,
      year,
      over_msy
    ) |>
    dplyr::mutate(
      metric = dplyr::case_when(
        metric == "Fmort" ~ "f_fmsy",
        metric == "Abundance" ~ "b_bmsy"
      )
    ) |>
    dplyr::rename(value = over_msy)

  ### hard time series -- stitch together to understand near-real-time perception ----

  historic_output <- create_msy_historic(type = "for_analysis") |>
    dplyr::filter(!is.na(ts_value), msy_value != "NA") |>
    ## adjust units if in thousands
    ## this won't fix all unit mismatches
    ## but it will fix some
    dplyr::mutate(
      msy_value = dplyr::case_when(
        stringr::str_detect(msy_units, "housand") ~
          (as.numeric(msy_value) * 1000),
        TRUE ~ as.numeric(msy_value)
      ),
      ts_value = dplyr::case_when(
        stringr::str_detect(ts_units, "housand") ~ ts_value * 1000,
        TRUE ~ ts_value
      )
    ) |>
    # filter out stocks where units don't match
    dplyr::left_join(
      units_check_historic |>
        dplyr::select(
          assessment_id,
          metric,
          units_match,
          # some of the unit mismatches can be converted
          can_be_converted
        )
    ) |>
    dplyr::filter(
      units_match == TRUE |
        can_be_converted
    ) |>
    # calculate ratios
    dplyr::mutate(over_msy = ts_value / as.numeric(msy_value)) |>
    dplyr::select(
      common_name,
      stock_area,
      jurisdiction,
      metric,
      year,
      over_msy
    ) |>
    dplyr::mutate(
      metric = dplyr::case_when(
        metric == "Fmort" ~ "f_fmsy",
        metric == "Abundance" ~ "b_bmsy"
      )
    ) |>
    dplyr::rename(value = over_msy)

  ### wrangle data together ----

  stock_status_timeseries <- dplyr::bind_rows(
    kobe_output |>
      dplyr::mutate(
        Var_Group = "kobe_plot_timeseries",
        Var_Stock = paste(common_name, stock_area)
      ),

    present_output |>
      dplyr::mutate(
        Var_Group = "present_perception",
        Var_Stock = paste(common_name, stock_area)
      ),

    historic_output |>
      dplyr::mutate(
        Var_Group = "historic_perception",
        Var_Stock = paste(common_name, stock_area)
      )
  ) |>
    dplyr::rename(
      Var = metric,
      Time = year,
      Value = value,
      Jurisdiction = jurisdiction
    ) |>
    dplyr::select(-common_name, -stock_area)

  return(stock_status_timeseries)
}
