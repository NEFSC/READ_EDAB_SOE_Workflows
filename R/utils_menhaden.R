# Internal helpers for create_comdat_automated(); not exported.

#' Annual deflator and reference value from comlandr's deflator series
#'
#' @param ref_year,ref_month Reference period.
#' @return list: `base` (deflator at the reference period) and `annual`
#'   (tibble of YEAR, defl = mean of that year's values, n_quarters).
#'
#' @importFrom dplyr filter group_by mutate n pull summarise
#' @importFrom tibble as_tibble
#' @noRd

get_deflator <- function(ref_year, ref_month) {
  fred_path <- system.file("extdata/fred/fred.rds", package = "comlandr")
  if (fred_path == "") {
    stop("comlandr deflator data (extdata/fred/fred.rds) not found")
  }
  fred <- readRDS(fred_path) |> tibble::as_tibble()
  if (!all(c("YEAR", "MONTH", "value") %in% names(fred))) {
    stop("comlandr deflator data missing YEAR/MONTH/value columns")
  }
  fred <- fred |>
    dplyr::mutate(YEAR = as.numeric(YEAR), MONTH = as.numeric(MONTH)) |>
    dplyr::filter(!is.na(value))

  base <- fred |>
    dplyr::filter(YEAR == ref_year, MONTH == ref_month) |>
    dplyr::pull(value)
  if (length(base) != 1) {
    stop(
      "No deflator value for reference year/month ",
      ref_year,
      "/",
      ref_month
    )
  }
  annual <- fred |>
    dplyr::group_by(YEAR) |>
    dplyr::summarise(
      defl = mean(value),
      n_quarters = dplyr::n(),
      .groups = "drop"
    )

  return(list(base = base, annual = annual))
}

#' Reshape long menhaden data to the wide layout create_comdat() expects
#'
#' @param mh Validated long-format menhaden data.
#' @param years First and last year of the commercial pull.
#' @return data.frame: year, NEUScatch, MABcatch, GOMcatch, units.
#'
#' @importFrom dplyr arrange filter mutate select
#' @importFrom tidyr pivot_wider
#' @importFrom tibble as_tibble
#' @noRd

tidy_menhaden <- function(mh, years) {
  out <- mh |>
    tibble::as_tibble() |>
    dplyr::filter(year >= years[1], year <= years[2]) |>
    dplyr::mutate(year = as.numeric(year), col = paste0(EPU, "catch")) |>
    dplyr::select(year, col, metric_tons) |>
    tidyr::pivot_wider(
      names_from = col,
      values_from = metric_tons,
      values_fill = 0
    ) |>
    dplyr::mutate(NEUScatch = MABcatch + GOMcatch, units = "metric tons") |>
    dplyr::select(year, NEUScatch, MABcatch, GOMcatch, units) |>
    dplyr::arrange(year) |>
    as.data.frame()

  if (nrow(out) == 0) {
    stop(
      "No menhaden data within the commercial pull years ",
      years[1],
      "-",
      years[2]
    )
  }
  return(out)
}

#' Add deflated menhaden value to comdat revenue and comdat_species
#'
#' @param comdat_list Output of create_comdat().
#' @param mh Validated long-format menhaden data.
#' @param species_path Path to the species list.
#' @param years First and last year of the commercial pull.
#' @param ref_year,ref_month Reference period of the pull's dollar values.
#' @return list: `comdat`, `comdat_species`, `info` (revenue_vars,
#'   value_nominal, value_real, cells, partial_deflator_years).
#'
#' @importFrom dplyr arrange coalesce distinct filter full_join group_by if_else left_join mutate select semi_join summarise transmute
#' @importFrom tidyr crossing
#' @importFrom tibble as_tibble
#' @noRd

add_menhaden_value <- function(
  comdat_list,
  mh,
  species_path,
  years,
  ref_year,
  ref_month
) {
  # 1. Guild and council for menhaden, looked up as in create_comdat() ----
  sp221 <- readRDS(species_path) |>
    tibble::as_tibble() |>
    dplyr::distinct(NESPP3, .keep_all = TRUE) |>
    dplyr::mutate(NESPP3 = as.numeric(NESPP3)) |>
    dplyr::filter(NESPP3 == 221)
  guild <- if (nrow(sp221) == 0 || is.na(sp221$SOE.24[1])) {
    "Other"
  } else {
    sp221$SOE.24[1]
  }
  fed <- if (nrow(sp221) == 0 || is.na(sp221$Fed.Managed[1])) {
    "Other"
  } else {
    sp221$Fed.Managed[1]
  }

  # 2. Menhaden value by year and EPU, only where the pull has revenue ----
  has_rev <- comdat_list$comdat |>
    dplyr::filter(Var == "Revenue", Value > 0) |>
    dplyr::transmute(Time = as.numeric(Time), EPU)

  val <- mh |>
    tibble::as_tibble() |>
    dplyr::filter(year >= years[1], year <= years[2]) |>
    dplyr::group_by(Time = as.numeric(year), EPU) |>
    dplyr::summarise(add = sum(dollars, na.rm = TRUE), .groups = "drop") |>
    dplyr::semi_join(has_rev, by = c("Time", "EPU"))
  if (nrow(val) == 0) {
    stop("No years with commercial revenue to add menhaden value to")
  }

  # 3. Deflate nominal dollars to the reference period ----
  deflator <- get_deflator(ref_year, ref_month)
  base_defl <- deflator$base
  val <- val |> dplyr::left_join(deflator$annual, by = c("Time" = "YEAR"))
  if (any(is.na(val$defl))) {
    stop(
      "No deflator value for menhaden year(s): ",
      paste(sort(unique(val$Time[is.na(val$defl)])), collapse = ", ")
    )
  }
  partial <- sort(unique(val$Time[val$n_quarters < 4]))
  nominal_total <- sum(val$add)
  val <- val |>
    dplyr::mutate(add = round(add * base_defl / defl)) |>
    dplyr::select(Time, EPU, add)

  # 4. Add to the three revenue series ----
  rev_vars <- c(
    "Revenue",
    paste(guild, "Revenue"),
    paste(guild, fed, "managed species - Revenue")
  )
  adds <- tidyr::crossing(val, Var = rev_vars) |>
    dplyr::mutate(Units = "US dollars")

  cd <- comdat_list$comdat
  if (is.integer(cd$Time)) {
    adds$Time <- as.integer(adds$Time)
  }
  out <- cd |>
    dplyr::full_join(adds, by = c("Time", "Var", "EPU", "Units")) |>
    dplyr::mutate(
      Value = dplyr::coalesce(Value, 0) + dplyr::coalesce(add, 0)
    ) |>
    dplyr::select(Time, Var, Value, EPU, Units) |>
    dplyr::arrange(Var, Time)
  if (anyDuplicated(out[, c("Time", "Var", "EPU", "Units")]) > 0) {
    stop("Adding menhaden value created duplicate comdat rows")
  }

  # 5. comdat_species: replace the zero SPPVALUE on menhaden rows ----
  spc <- comdat_list$comdat_species
  mv <- val |> dplyr::transmute(YEAR = Time, EPU, NESPP3 = 221, mh_value = add)
  if (is.integer(spc$YEAR)) {
    mv$YEAR <- as.integer(mv$YEAR)
  }
  spc <- spc |>
    dplyr::left_join(mv, by = c("YEAR", "EPU", "NESPP3")) |>
    dplyr::mutate(
      SPPVALUE = dplyr::if_else(is.na(mh_value), SPPVALUE, mh_value)
    ) |>
    dplyr::select(-mh_value)

  return(list(
    comdat = out,
    comdat_species = spc,
    info = list(
      revenue_vars = rev_vars,
      value_nominal = nominal_total,
      value_real = sum(val$add),
      cells = nrow(val),
      partial_deflator_years = partial
    )
  ))
}
