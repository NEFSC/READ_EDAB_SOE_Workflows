#' Pulls FRED data from federal reserve bank
#'
#' Consumer Price Index for All Urban Consumers: All Items in U.S. City Average
#' https://fred.stlouisfed.org/series/CPIAUCSL
#' This is a required deflator for the fuel price indicator

get_fred_CPIAUCSL <- function() {
  # The name of the environmental variable as defined by the github action
  # API_KEY is the env variable that holds the GitHub secret
  FRED_key <- Sys.getenv("API_KEY")
  fredr::fredr_set_key(FRED_key)

  ## parameters
  start_year <- 1970
  end_year <- lubridate::year(Sys.Date())
  # Set the absolute end date for API queries
  end_date <- as.Date(paste0(end_year, "-12-31"))
  start_date <- as.Date(paste0(start_year, "-01-01"))

  message("Fetching CPI Deflator data (CPIAUCSL)...")
  cpi_deflator <- fredr::fredr(
    series_id = "CPIAUCSL",
    observation_start = start_date,
    observation_end = end_date,
    frequency = "m"
  ) |>
    dplyr::transmute(
      YEAR = lubridate::year(.data$date),
      MONTH = lubridate::month(.data$date),
      CPI = .data$value
    )

  return(cpi_deflator)
}
