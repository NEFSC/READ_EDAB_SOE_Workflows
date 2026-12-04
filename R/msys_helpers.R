## create time series of msys ----

### easy time series -- most recent interpretation of msys time series ----

## create msy "present" time series
## two options, one to output the units for comparison to manually assess which species need to be dropped
## or return the data for analysis (used in workflow)

create_msy_present <- function(type = c("for_review", "for_analysis")) {
  fb_timeseries <- stocksmart::stock_assessment_data |>
    dplyr::filter(
      jurisdiction %in% c("NEFMC", "MAFMC", "NEFMC / MAFMC"),
      metric %in% c("Fmort", "Abundance")
    ) |>
    dplyr::select(
      stock_name,
      year,
      assessment_id,
      value,
      metric,
      description,
      units,
      assessment_year
    ) |>
    dplyr::rename(timeseries_units = units) |>
    dplyr::group_by(stock_name) |>
    dplyr::mutate(last_assessment = max(assessment_year)) |>
    dplyr::ungroup() |>
    dplyr::filter(assessment_year == last_assessment) |>
    dplyr::select(-c(assessment_year, last_assessment))

  msys <- stocksmart::stock_assessment_summary |>
    dplyr::filter(science_center == "NEFSC") |>
    dplyr::select(
      stock_name,
      common_name,
      stock_area,
      jurisdiction,
      assessment_year,
      assessment_id,
      review_result,
      fmsy,
      f_unit,
      bmsy,
      b_unit
    ) |>
    # remove rejected assessments
    dplyr::filter(review_result == "Full acceptance") |>
    dplyr::select(-review_result)

  bmsys <- msys |>
    dplyr::filter(!is.na(bmsy)) |>
    dplyr::select(-fmsy, -f_unit) |>
    dplyr::mutate(metric = "Abundance") |>
    dplyr::rename(msy = bmsy, unit = b_unit)

  fmsys <- msys |>
    dplyr::filter(!is.na(fmsy)) |>
    dplyr::select(-bmsy, -b_unit) |>
    dplyr::mutate(metric = "Fmort") |>
    dplyr::rename(msy = fmsy, unit = f_unit)

  joined_dat <- fb_timeseries |>
    dplyr::left_join(
      dplyr::bind_rows(bmsys, fmsys)
    ) |>
    dplyr::select(-assessment_id, -stock_name) |>
    # na's have no msy value
    tidyr::drop_na(common_name) |>
    ## rename columns for interpretability
    dplyr::rename(
      ts_value = value,
      ts_units = timeseries_units,
      msy_value = msy,
      msy_units = unit,
      ts_description = description
    )

  if (type == "for_review") {
    conversion_table <- joined_dat |>
      dplyr::select(
        metric,
        assessment_year,
        common_name,
        stock_area,
        jurisdiction,
        ts_description,
        ts_units,
        msy_units
      ) |>
      dplyr::distinct()
    fname <- here::here("data-raw/msy_conversions_present.csv")
    write.csv(
      conversion_table,
      fname
    )
    message("data saved to: ", fname)
  } else if (type == "for_analysis") {
    return(joined_dat)
  }
}


### hard time series -- stitch together to understand near-real-time perception ----

#### all of the time series data ----

create_msy_historic <- function(type = c("for_review", "for_analysis")) {
  fb_timeseries_all <- stocksmart::stock_assessment_data |>
    dplyr::filter(
      jurisdiction %in% c("NEFMC", "MAFMC", "NEFMC / MAFMC"),
      metric %in% c("Fmort", "Abundance")
    ) |>
    dplyr::select(
      stock_name,
      year,
      assessment_id,
      value,
      metric,
      description,
      units,
      assessment_year
    ) |>
    dplyr::rename(timeseries_units = units)

  ####  pull msys ----
  msys <- stocksmart::stock_assessment_summary |>
    dplyr::filter(science_center == "NEFSC") |>
    dplyr::select(
      stock_name,
      common_name,
      stock_area,
      jurisdiction,
      assessment_year,
      assessment_id,
      last_data_year,
      review_result,
      fmsy,
      f_unit,
      bmsy,
      b_unit
    ) |>
    # remove rejected assessments
    dplyr::filter(review_result == "Full acceptance") |>
    dplyr::select(-review_result) |>
    # make NA's real values to propagate in gap filling
    dplyr::mutate(
      fmsy = ifelse(is.na(fmsy), "NA", fmsy),
      bmsy = ifelse(is.na(bmsy), "NA", bmsy)
    )

  ### pad out to full time series
  filled_msys <- msys |>
    dplyr::mutate(year = assessment_year) |>
    # Group by stock-level metadata to keep them associated with the stock
    dplyr::group_by(
      stock_name,
      common_name,
      stock_area,
      jurisdiction,
    ) |>
    # Generate a continuous sequence of years for each stock up to end_year
    tidyr::complete(year = min(fb_timeseries_all$year):2025) |>
    # backward-fill assessment metrics within each group
    tidyr::fill(
      fmsy,
      f_unit,
      bmsy,
      b_unit,
      assessment_year,
      assessment_id,
      last_data_year,
      .direction = "up"
    ) |>
    # dplyr::ungroup() |>
    # when assessment metrics should be filled based on last_data_year, not the assessment_year
    dplyr::mutate(
      assessment_year = dplyr::case_when(
        last_data_year < year ~ NA,
        TRUE ~ assessment_year
      ),
      assessment_id = dplyr::case_when(
        last_data_year < year ~ NA,
        TRUE ~ assessment_id
      ),
      fmsy = dplyr::case_when(last_data_year < year ~ NA, TRUE ~ fmsy),
      f_unit = dplyr::case_when(
        last_data_year < year ~ NA,
        TRUE ~ f_unit
      ),
      bmsy = dplyr::case_when(last_data_year < year ~ NA, TRUE ~ bmsy),
      b_unit = dplyr::case_when(
        last_data_year < year ~ NA,
        TRUE ~ b_unit
      )
    ) |>
    # back fill from the next assessment
    tidyr::fill(
      fmsy,
      f_unit,
      bmsy,
      b_unit,
      assessment_year,
      assessment_id,
      .direction = "up"
    ) |>
    dplyr::ungroup() |>
    dplyr::select(-last_data_year)

  #### join data ----

  bmsys <- filled_msys |>
    dplyr::filter(!is.na(bmsy)) |>
    dplyr::select(-fmsy, -f_unit) |>
    dplyr::mutate(metric = "Abundance") |>
    dplyr::rename(msy = bmsy, unit = b_unit)

  fmsys <- filled_msys |>
    dplyr::filter(!is.na(fmsy)) |>
    dplyr::select(-bmsy, -b_unit) |>
    dplyr::mutate(metric = "Fmort") |>
    dplyr::rename(msy = fmsy, unit = f_unit)

  new_msys <- dplyr::bind_rows(bmsys, fmsys)

  # join into msys because those have the right assessment ID for each year

  joined_dat <- new_msys |>
    dplyr::left_join(
      fb_timeseries_all
    ) |>
    dplyr::select(-stock_name) |>
    # na's have no msy value
    tidyr::drop_na(value) |>
    dplyr::rename(
      ts_value = value,
      ts_units = timeseries_units,
      msy_value = msy,
      msy_units = unit,
      ts_description = description
    )

  if (type == "for_review") {
    conversion_table <- joined_dat |>
      dplyr::select(
        metric,
        assessment_year,
        assessment_id,
        common_name,
        stock_area,
        jurisdiction,
        ts_description,
        ts_units,
        msy_units
      ) |>
      dplyr::distinct()

    fname <- here::here("data-raw/msy_conversions_historic.csv")
    write.csv(
      conversion_table,
      fname
    )
    message("data saved to: ", fname)
  } else if (type == "for_analysis") {
    return(joined_dat)
  }
}
