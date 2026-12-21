#' Calculates exp_n data set (expected number of species) for automated workflow
#'
#' This uses the survdat data pull from the survey package.
#' It is formatted exactly like the ecodata data object
#'
#' @param input_path_crew_survey Character string. Full path to the raw crew_survey response xlsx file.
#' @param input_crew_survey_key Character string. Full path to the crew survey index key from ecodata (/inst/exdata/crew_survey_key.csv)
#' @param output_path_indicators Character string. Path to folder where data pull should be saved
#'
#' @example
#' \dontrun{
#' # create the ecodata::exp_n indicator
#' workflow_exp_n(input_path_bigelow = "path/to/crew_survey_raw.xlsx",
#'                       input_path_albatros = "path/to/crew_survey_key.csv",
#'                       output_path_indicators = "path/to/output/folder")
#'
#' }
#'
#'
#' @return ecodata::crew_survey data frame
#'
#' @section Dependencies:
#'
#' This assumes that the survey data has been pulled and resides in the path `input_path_crew_survey` and that `input_crew_survey_key` has been updated
#'
#' @export

workflow_crew_survey <- function(
  input_path_crew_survey,
  input_crew_survey_key,
  output_path_indicators = NULL
) {
  # Add check to skip running workflow if data not present
  tryCatch(
    {
      if (
        !all(
          !is.null(output_path_indicators),
          file.exists(input_path_crew_survey),
          file.exists(input_crew_survey_key)
        )
      ) {
        stop("Incorrect file path or file missing")
      }

      # calculate indicator
      indicatorData <- SOEworkflows::crew_survey(
        input_path_crew_survey = input_path_crew_survey,
        input_crew_survey_key = input_crew_survey_key
      )
      # write data to file
      saveRDS(
        indicatorData,
        paste0(output_path_indicators, "/crew_survey.rds")
      )
      return(indicatorData)
    },
    error = function(e) {
      message("An error occurred: ", conditionMessage(e))
      return(NULL)
    }
  )
}
