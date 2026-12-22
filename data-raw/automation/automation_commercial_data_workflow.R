#!/usr/bin/env Rscript

# Headless Script: Pull Commercial Data, then build comdat and bennet
#
# Usage (run from the repo root so the project .Renviron is read):
#   Rscript data-raw/automation/automation_commercial_data_workflow.R Input_Folder Output_Folder Supplement_Folder
#   Input_Folder      : where the raw commercial pull is saved (e.g. EDAB_Datasets)
#   Output_Folder     : where indicators are saved (e.g. EDAB_Indicators)
#   Supplement_Folder : holds SOE_species_list_24.rds
#
# If no arguments are given, folders fall back to environment variables
# (SOE_INPUT_PATH, SOE_OUTPUT_PATH, SOE_SUPPLEMENT_PATH).
# Database credentials come from DB_SERVER, DB_USER, DB_PASS.
# The menhaden file comes from SOE_MENHADEN_FILE.
#
# All data processing is done by SOEworkflows functions; this script only
# validates inputs, runs steps conditionally, logs, and saves outputs:
#   get_reference_period()     dollar reference year/month (same rule as get_commercial_data())
#   clean_menhaden_data()      read and validate the long-format menhaden file
#   get_commercial_data()      raw comlandr pull (unchanged)
#   clean_commercial_data()    pull integrity checks; fills missing revenue with
#                              adjusted_revenue() when missing_revenue_check() says it is needed
#   create_comdat_automated()  create_comdat() plus new menhaden landings and deflated menhaden value
#   create_bennet()            unchanged
#   check_indicator()          structure checks on an indicator data frame
#
# Order: (0) input checks -> (1) pull + clean -> (2) comdat, (3) bennet.
# Steps 2-3 only run if the pull succeeds. Each indicator runs independently;
# the script exits with status 1 if the pull or either indicator fails.
#
# Outputs (date = YYYY-MM-DD):
#   Input_Folder : commercial_comdat_data_<date>.rds, commercial_bennet_data_<date>.rds
#                  (commercial_*_data_revadj_<date>.rds when missing revenue was filled)
#   Output_Folder: comdat_<date>.rds, comdat_species_<date>.rds, bennet_<date>.rds

library(SOEworkflows)

# ---- logging -----------------------------------------------------------------
ts <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")
log_msg <- function(...) message("[", ts(), "] ", ...)

# exit non-zero in Rscript; stop() when run interactively so RStudio isn't closed
fail <- function(msg) {
  message("[", ts(), "] ERROR: ", msg)
  if (interactive()) stop(msg, call. = FALSE) else quit(save = "no", status = 1)
}

log_indicator <- function(name, chk) {
  log_msg(
    name,
    ": ",
    chk$rows,
    " rows, ",
    chk$n_vars,
    " variables, years ",
    chk$years[1],
    "-",
    chk$years[2]
  )
}

dollars <- function(x) format(round(x), big.mark = ",")

# ---- arguments ---------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 3) {
  input_folder <- args[1]
  output_folder <- args[2]
  supplemental_folder <- args[3]
  log_msg("Using command line arguments")
} else if (length(args) == 0) {
  input_folder <- Sys.getenv("SOE_INPUT_PATH")
  output_folder <- Sys.getenv("SOE_OUTPUT_PATH")
  supplemental_folder <- Sys.getenv("SOE_SUPPLEMENT_PATH")
  log_msg("Using environment variables for folders")
} else {
  fail("Expected 3 arguments: Input_Folder Output_Folder Supplement_Folder")
}

if (any(c(input_folder, output_folder, supplemental_folder) == "")) {
  fail(
    "Input, output, or supplement folder not set (arguments or SOE_*_PATH env vars)."
  )
}

menhaden_file <- Sys.getenv("SOE_MENHADEN_FILE")
if (menhaden_file == "") {
  fail("SOE_MENHADEN_FILE not set (path to menhaden.rds).")
}

log_msg("input_folder: ", input_folder)
log_msg("output_folder: ", output_folder)
log_msg("supplemental_folder: ", supplemental_folder)
log_msg("menhaden_file: ", menhaden_file)

for (d in c(input_folder, output_folder)) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}
if (!dir.exists(supplemental_folder)) {
  fail(paste0("Supplement directory does not exist: ", supplemental_folder))
}

run_date <- format(Sys.Date(), "%Y-%m-%d")
ref <- SOEworkflows::get_reference_period()
log_msg(
  "Dollar reference period: ",
  ref$ref_year,
  "-",
  sprintf("%02d", ref$ref_month)
)

# ---- (0) input checks: before the long pull ----------------------------------
input_path_species <- file.path(supplemental_folder, "SOE_species_list_24.rds")
if (!file.exists(input_path_species)) {
  fail(paste0("Supplemental file missing: ", input_path_species))
}

menhaden <- tryCatch(
  SOEworkflows::clean_menhaden_data(menhaden_file),
  error = function(e) {
    fail(paste0("Menhaden file failed checks: ", conditionMessage(e)))
  }
)
log_msg(
  "Menhaden file OK: ",
  nrow(menhaden),
  " rows, years ",
  min(menhaden$year),
  "-",
  max(menhaden$year)
)

# ---- (1) pull and clean commercial data --------------------------------------
comdat_file <- file.path(
  input_folder,
  paste0("commercial_comdat_data_", run_date, ".rds")
)
bennet_file <- file.path(
  input_folder,
  paste0("commercial_bennet_data_", run_date, ".rds")
)

channel <- NULL
pull_ok <- tryCatch(
  {
    db_server <- Sys.getenv("DB_SERVER")
    db_user <- Sys.getenv("DB_USER")
    db_pass <- Sys.getenv("DB_PASS")
    if (any(c(db_server, db_user, db_pass) == "")) {
      stop("Missing database credentials. Set DB_SERVER, DB_USER, and DB_PASS.")
    }

    log_msg("Connecting to database: ", db_server, " as user: ", db_user)
    channel <- ROracle::dbConnect(
      ROracle::Oracle(),
      dbname = db_server,
      username = db_user,
      password = db_pass
    )
    log_msg("Connected. Pulling commercial data...")
    raw <- SOEworkflows::get_commercial_data(channel)

    log_msg("Checking pull and missing revenue...")
    commercial_data <- SOEworkflows::clean_commercial_data(
      raw,
      channel,
      ref_year = ref$ref_year,
      ref_month = ref$ref_month
    )
    info <- commercial_data$cleaning

    log_msg("Pull returned comland years ", info$years[1], "-", info$years[2])
    log_msg(
      "Landings with missing value in ",
      info$check_years[1],
      "-",
      info$check_years[2],
      ": ",
      sprintf("%.2f%%", 100 * info$missing_share)
    )
    if (info$revenue_adjusted) {
      adj <- info$adjustment
      log_msg("Missing revenue detected: adjusted_revenue() was run")
      log_msg(
        "Filled ",
        adj$records_filled,
        " of ",
        adj$records_missing,
        " records ($",
        dollars(adj$value_filled),
        " in ",
        ref$ref_year,
        " dollars); ",
        dollars(adj$mt_unpriced),
        " mt still have no price"
      )
      comdat_file <- sub("_data_", "_data_revadj_", comdat_file, fixed = TRUE)
      bennet_file <- sub("_data_", "_data_revadj_", bennet_file, fixed = TRUE)
    } else {
      log_msg(
        "No missing revenue detected: adjusted_revenue() not run; using raw pulled values"
      )
    }

    saveRDS(commercial_data$comdat, comdat_file)
    log_msg("Saved: ", comdat_file)
    saveRDS(commercial_data$bennet, bennet_file)
    log_msg("Saved: ", bennet_file)
    TRUE
  },
  error = function(e) {
    message("[", ts(), "] ERROR in commercial data pull: ", conditionMessage(e))
    FALSE
  },
  finally = {
    if (!is.null(channel)) try(DBI::dbDisconnect(channel), silent = TRUE)
  }
)

if (!pull_ok) {
  fail("Commercial data pull failed; comdat and bennet were not run.")
}

# ---- (2) comdat --------------------------------------------------------------
comdat_ok <- tryCatch(
  {
    log_msg("Calculating comdat...")
    comdat <- SOEworkflows::create_comdat_automated(
      input_path_comdat = comdat_file,
      input_path_species = input_path_species,
      menhaden = menhaden,
      ref_year = ref$ref_year,
      ref_month = ref$ref_month
    )
    mi <- comdat$menhaden

    if (mi$years[2] < info$years[2]) {
      log_msg(
        "WARNING: menhaden data end in ",
        mi$years[2],
        " but the commercial pull ends in ",
        info$years[2],
        "; comdat has no menhaden landings after ",
        mi$years[2]
      )
    }
    log_msg("Menhaden landings used for ", mi$years[1], "-", mi$years[2])
    log_msg(
      "Menhaden value added to ",
      paste(mi$revenue_vars, collapse = "; "),
      ": nominal $",
      dollars(mi$value_nominal),
      " -> $",
      dollars(mi$value_real),
      " in ",
      ref$ref_year,
      " dollars (",
      mi$cells,
      " year x EPU cells)"
    )

    log_indicator(
      "comdat",
      SOEworkflows::check_indicator(comdat$comdat, "comdat")
    )
    if (NROW(comdat$comdat_species) == 0) {
      stop("comdat_species is empty")
    }

    f1 <- file.path(output_folder, paste0("comdat_", run_date, ".rds"))
    f2 <- file.path(output_folder, paste0("comdat_species_", run_date, ".rds"))
    saveRDS(comdat$comdat, f1)
    saveRDS(comdat$comdat_species, f2)
    log_msg("Saved: ", f1)
    log_msg("Saved: ", f2)
    TRUE
  },
  error = function(e) {
    message("[", ts(), "] ERROR in comdat: ", conditionMessage(e))
    FALSE
  }
)

# ---- (3) bennet --------------------------------------------------------------
bennet_ok <- tryCatch(
  {
    log_msg("Calculating bennet...")
    bennet <- SOEworkflows::create_bennet(
      input_path_bennet = bennet_file,
      input_path_species = input_path_species
    )
    log_indicator("bennet", SOEworkflows::check_indicator(bennet, "bennet"))

    f3 <- file.path(output_folder, paste0("bennet_", run_date, ".rds"))
    saveRDS(bennet, f3)
    log_msg("Saved: ", f3)
    TRUE
  },
  error = function(e) {
    message("[", ts(), "] ERROR in bennet: ", conditionMessage(e))
    FALSE
  }
)

# ---- summary -----------------------------------------------------------------
log_msg(
  "Summary: pull = OK, revenue adjusted = ",
  if (info$revenue_adjusted) "yes" else "no",
  ", comdat = ",
  if (comdat_ok) "OK" else "FAILED",
  ", bennet = ",
  if (bennet_ok) "OK" else "FAILED"
)

if (!(comdat_ok && bennet_ok)) {
  fail("One or more indicators failed.")
}
log_msg("Done: commercial pull, comdat, bennet")
