# ==============================================================================
# 01. VALIDATE INPUTS
# Project: ancNC-selectivity-length-paper
# Description: Validate input files, data structure and dependencies.
# ==============================================================================

local({
  
  # 1. DIRECTORIES ------------------------------------------------------------
  
  cin       <- "input"
  cout      <- "output"
  cout_boot <- file.path(cout, "boot")
  
  stopifnot(dir.exists(cin), dir.exists("R"))
  
  dir.create(cout, recursive = TRUE, showWarnings = FALSE)
  dir.create(cout_boot, recursive = TRUE, showWarnings = FALSE)
  
  
  # 2. PACKAGE DEPENDENCIES ----------------------------------------------------
  
  pkgs <- c(
    "readxl", "writexl", "readr",
    "tidyverse", "dplyr", "tidyr", "purrr",
    "stringr", "tibble", "lubridate",
    "reshape2", "ggplot2", "cowplot",
    "patchwork", "scales", "ggh4x",
    "TropFishR", "popeProjection",
    "nloptr", "numDeriv", "strucchange",
    "broom", "car", "lmtest", "sandwich", "nlme"
  )
  
  missing_pkgs <- pkgs[
    !vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(missing_pkgs) > 0) {
    stop(
      "Missing packages: ",
      paste(missing_pkgs, collapse = ", ")
    )
  }
  
  
  # 3. REQUIRED INPUT FILES ---------------------------------------------------
  
  input_files <- c(
    "survey_length.csv",
    "catch_length.csv",
    "survey_projection.csv",
    "survey_fishery_match.xlsx",
    "fishing_seasons.csv",
    "fleet_spatial_indicators.csv"
  )
  
  missing_files <- input_files[
    !file.exists(file.path(cin, input_files))
  ]
  
  if (length(missing_files) > 0) {
    stop(
      "Missing input files: ",
      paste(missing_files, collapse = ", ")
    )
  }
  
  if (!file.exists("R/functions.R")) {
    stop("Missing auxiliary functions: R/functions.R")
  }
  
  
  # 4. READ INPUT DATA --------------------------------------------------------
  
  survey <- read.csv(
    file.path(cin, "survey_length.csv"),
    encoding = "latin1",
    check.names = FALSE
  )
  
  catch <- read.csv(
    file.path(cin, "catch_length.csv"),
    check.names = FALSE
  )
  
  projection <- read.csv(
    file.path(cin, "survey_projection.csv")
  )
  
  matching <- readxl::read_excel(
    file.path(cin, "survey_fishery_match.xlsx")
  )
  
  seasons <- read.csv(
    file.path(cin, "fishing_seasons.csv")
  )
  
  fleet <- read.csv(
    file.path(cin, "fleet_spatial_indicators.csv"),
    check.names = FALSE
  )
  
  
  # 5. VALIDATE DATA STRUCTURE ------------------------------------------------
  
  check_columns <- function(data, required, filename) {
    
    missing <- setdiff(required, names(data))
    
    if (length(missing) > 0) {
      stop(
        filename, ": missing columns: ",
        paste(missing, collapse = ", ")
      )
    }
    
    if (nrow(data) == 0) {
      stop(filename, ": empty dataset.")
    }
    
    invisible(TRUE)
  }
  
  survey_sizes <- paste0("N", seq(2, 20, by = 0.5))
  catch_sizes  <- as.character(seq(5, 20, by = 0.5))
  
  check_columns(
    survey,
    c("name", "uniqName", "filter", survey_sizes),
    "survey_length.csv"
  )
  
  check_columns(
    catch,
    c("calDate", "MONTH", "YEAR", "Catch", catch_sizes),
    "catch_length.csv"
  )
  
  check_columns(
    projection,
    c("FECHA", "CRUCERO", "PROYECCION"),
    "survey_projection.csv"
  )
  
  check_columns(
    matching,
    c("SAMPLE", "SURVEY", "TEMP", "YEAR", "MONTH", "filtro"),
    "survey_fishery_match.xlsx"
  )
  
  check_columns(
    seasons,
    c("Anho", "temp_1_i", "temp_1_f", "temp_2_i", "temp_2_f"),
    "fishing_seasons.csv"
  )
  
  check_columns(
    fleet,
    c("temp", "DC"),
    "fleet_spatial_indicators.csv"
  )
  
  
  # 6. VALIDATE LENGTH COMPOSITIONS -------------------------------------------
  
  check_abundance <- function(data, columns, filename) {
    
    if (!all(vapply(data[columns], is.numeric, logical(1)))) {
      stop(filename, ": non-numeric length composition.")
    }
    
    x <- as.matrix(data[, columns, drop = FALSE])
    
    if (any(!is.finite(x))) {
      stop(filename, ": missing or non-finite abundance values.")
    }
    
    if (any(x < 0)) {
      stop(filename, ": negative abundance values.")
    }
    
    invisible(TRUE)
  }
  
  # Only surveys selected in the original database are validated.
  
  survey_valid <- survey[
    !is.na(survey$filter) & survey$filter == 1,
    ,
    drop = FALSE
  ]
  
  if (nrow(survey_valid) == 0) {
    stop("No valid surveys found.")
  }
  
  check_abundance(survey_valid, survey_sizes, "survey_length.csv")
  check_abundance(catch, catch_sizes, "catch_length.csv")
  
  if (any(!is.finite(projection$PROYECCION)) ||
      any(projection$PROYECCION < 0) ||
      any(projection$PROYECCION %% 1 != 0)) {
    
    stop("Invalid survey projection intervals.")
  }
  
  
  # 7. VALIDATE HISTORICAL REFERENCE ------------------------------------------
  
  file_reference <- file.path(
    cout, "07_selectivity_estimates.xlsx"
  )
  
  if (!file.exists(file_reference)) {
    stop(
      "Missing historical reference estimates: ",
      file_reference
    )
  }
  
  reference <- readxl::read_excel(file_reference)
  
  check_columns(
    reference,
    c("Temp_label", "L50", "SR", "fit_comment"),
    "07_selectivity_estimates.xlsx"
  )
  
  reference_valid <- reference[
    !is.na(reference$fit_comment) &
      reference$fit_comment == "OK",
    ,
    drop = FALSE
  ]
  
  if (nrow(reference_valid) == 0) {
    stop("No valid historical reference estimates.")
  }
  
  if (anyDuplicated(reference_valid$Temp_label)) {
    stop("Duplicated seasons in historical reference estimates.")
  }
  
  if (any(!is.finite(reference_valid$L50)) ||
      any(!is.finite(reference_valid$SR)) ||
      any(reference_valid$L50 <= 0) ||
      any(reference_valid$SR <= 0)) {
    
    stop("Invalid historical selectivity parameters.")
  }
  
  
  # 8. VALIDATION SUMMARY -----------------------------------------------------
  
  qc_summary <- data.frame(
    Dataset = c(
      "Survey length",
      "Valid surveys",
      "Catch length",
      "Survey projection",
      "Survey-fishery matching",
      "Fishing seasons",
      "Fleet spatial indicators",
      "Historical reference estimates"
    ),
    Records = c(
      nrow(survey),
      nrow(survey_valid),
      nrow(catch),
      nrow(projection),
      nrow(matching),
      nrow(seasons),
      nrow(fleet),
      nrow(reference_valid)
    ),
    Status = "OK"
  )
  
  write.csv(
    qc_summary,
    file.path(cout, "01_QC_input_validation.csv"),
    row.names = FALSE
  )
  
  print(qc_summary, row.names = FALSE)
  
  message("\nInput validation completed successfully.")
  
})