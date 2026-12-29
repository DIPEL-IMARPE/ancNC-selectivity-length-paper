# ==============================================================================
# This script implements the methodology written for the manuscript:
#   1) Season-specific logistic selectivity.
#   2) Point estimation from relative catch composition:
#          -sum_l c_l log(p_l)
#      where p_l is proportional to N_l * S_l.
#   3) Global optimization (CRS2-LM) followed by local refinement (L-BFGS).
#   4) Diagnostics: convergence, boundary solutions, Hellinger distance, and
#      multinomial-deviance goodness-of-fit calibrated by parametric bootstrap.
#   5) Parametric bootstrap of BOTH aggregated length structures for uncertainty.
# ============================================================================== 

rm(list = ls()); gc(reset = TRUE)

# 0. PACKAGES ------------------------------------------------------------------

pkgs <- c(
  "readxl", "writexl", "dplyr", "tidyr", "ggplot2", "nloptr",
  "numDeriv", "tibble", "stringr", "scales", "patchwork"
)

missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]

if (length(missing_pkgs) > 0) {
  stop(
    "Install required packages first: ",
    paste(missing_pkgs, collapse = ", ")
  )
}

library(readxl)
library(writexl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(nloptr)
library(numDeriv)
library(tibble)
library(stringr)
library(scales)
library(patchwork)

# 1. DIRECTORIES AND FILES ------------------------------------------------------

cin_int   <- "output/"
cout_data <- "output/"
cout_fig  <- "output/"
cout_supp <- "output/"
cout_qc   <- "output/"
cout_boot <- "output/boot"

for (d in c(cout_data, cout_fig, cout_supp, cout_qc, cout_boot)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

file_sel <- file.path(cin_int, "03_selectivity_data.xlsx")
file_par <- file.path(cin_int, "04_selectivity_initial_parameters.csv")

# 2. USER SETTINGS--------------------------------------------------------------
# Selectivity model
OSEL <- "logistic"
# Parameter search bounds
L50_BOUNDS <- c(8.00, 17.50)
SR_BOUNDS  <- c(0.01, 3.00)
# Global and local optimization
GLOBAL_MAXEVAL     <- 5000L
GLOBAL_POPULATION  <- 100L
GLOBAL_XTOL_REL    <- 1e-7
LOCAL_MAXEVAL      <- 1500L
LOCAL_XTOL_REL     <- 1e-9
LOCAL_FTOL_REL     <- 1e-10
# Bootstrap optimization
BOOT_MAXIT         <- 1200L
BOOT_FACTR         <- 1e7
# Bootstrap uncertainty 
RUN_BOOTSTRAP       <- TRUE
B_BOOT              <- 2000L
NEFF_SURVEY         <- 1000L
NEFF_FISHERY        <- 1000L
BASE_SEED           <- 20260914L
RECOMPUTE_BOOTSTRAP <- TRUE
CI_LEVEL <- 0.95
CI_ALPHA <- 1 - CI_LEVEL
CI_PROBS <- c(CI_ALPHA / 2, 1 - CI_ALPHA / 2)
# Effective sample size sensitivity
RUN_NEFF_SENSITIVITY <- TRUE
NEFF_GRID            <- c(250L, 500L, 1000L, 2000L, 4000L)
B_SENS               <- 500L
# Numerical diagnostics 
BOUNDARY_TOL_FRAC <- 1e-3
# Goodness-of-fit
RUN_GOF_BOOTSTRAP <- TRUE
B_GOF             <- 2000L
GOF_ALPHA         <- 0.05
GOF_ADJUST_FDR    <- TRUE
# Historical data corrections 
EXCLUDE_TEMP_LABEL <- c("2023-I", "2017-II")
APPLY_DATA_CORRECTIONS <- TRUE
# Figure settings 
FIG_DPI        <- 600
BASE_FONT_SIZE <- 9
# Load auxiliary functions 
source("R/functions.R", local = TRUE)

# 3. READ AND VALIDATE INPUTS ------------------------------------------------------------------
if (!file.exists(file_sel)) stop("Missing input file: ", file_sel)
if (!file.exists(file_par)) stop("Missing parameter file: ", file_par)

DataLong <- read_excel(file_sel)
DataPar  <- read.csv(file_par, stringsAsFactors = FALSE)
DataPar <- DataPar %>%
  mutate(
    L50_Lower = L50_BOUNDS[1],
    L50_Upper = L50_BOUNDS[2],
    SR_Lower  = SR_BOUNDS[1],
    SR_Upper  = SR_BOUNDS[2]
  )


required_data_cols <- c(
  "Survey", "Year", "Month", "Temp", "Temp_label", "Size",
  "SurveyAbundance", "CatchAbundance"
)

missing_data_cols <- setdiff(required_data_cols, names(DataLong))
if (length(missing_data_cols) > 0) {
  stop(
    "Missing columns in R3_data_selectivity.xlsx: ",
    paste(missing_data_cols, collapse = ", ")
  )
}

required_par_cols <- c(
  "Survey", "L50", "SR", "L50_Lower", "L50_Upper",
  "SR_Lower", "SR_Upper"
)

missing_par_cols <- setdiff(required_par_cols, names(DataPar))
if (length(missing_par_cols) > 0) {
  stop(
    "Missing columns in par_init_logistic.csv: ",
    paste(missing_par_cols, collapse = ", ")
  )
}

DataLong <- DataLong %>%
  mutate(
    Survey = as.character(Survey),
    Year = as.numeric(Year),
    Month = as.numeric(Month),
    Temp = as.character(Temp),
    Temp_label = as.character(Temp_label),
    Size = as.numeric(Size),
    SurveyAbundance = as.numeric(SurveyAbundance),
    CatchAbundance = as.numeric(CatchAbundance)
  ) %>%
  filter(Year >= 1996) %>%
  arrange(Year, Month, Survey, Size)

# Keep an explicit audit trail of season-year combinations excluded because
# there was no commercial fishing season to link.
excluded_no_fishery <- DataLong %>%
  filter(Temp_label %in% EXCLUDE_TEMP_LABEL) %>%
  distinct(Year, Month, Temp, Temp_label, Survey)

DataLong <- DataLong %>%
  filter(!Temp_label %in% EXCLUDE_TEMP_LABEL)

DataPar <- DataPar %>%
  mutate(
    Survey = as.character(Survey),
    L50 = as.numeric(L50),
    SR = as.numeric(SR),
    L50_Lower = as.numeric(L50_Lower),
    L50_Upper = as.numeric(L50_Upper),
    SR_Lower = as.numeric(SR_Lower),
    SR_Upper = as.numeric(SR_Upper)
  )

if (any(DataLong$SurveyAbundance < 0, na.rm = TRUE)) {
  stop("Negative SurveyAbundance values detected.")
}
if (any(DataLong$CatchAbundance < 0, na.rm = TRUE)) {
  stop("Negative CatchAbundance values detected.")
}

# SR must be strictly positive because parameters are optimized on log scale.
pos_sr_lower <- DataPar$SR_Lower[is.finite(DataPar$SR_Lower) & DataPar$SR_Lower > 0]
if (length(pos_sr_lower) == 0) {
  stop("No strictly positive SR lower bound was found in par_init_logistic.csv.")
}

sr_floor_from_file <- min(pos_sr_lower)
if (any(DataPar$SR_Lower <= 0, na.rm = TRUE)) {
  warning(
    "Non-positive SR lower bounds were replaced by the smallest positive bound ",
    "found in the parameter file: ", sr_floor_from_file
  )
  DataPar$SR_Lower[!is.finite(DataPar$SR_Lower) | DataPar$SR_Lower <= 0] <-
    sr_floor_from_file
}


# 4. VERIFIED DATA CORRECTIONS FROM THE ORIGINAL WORKFLOW ----------------------
data_corrections <- tibble::tribble(
  ~Survey,          ~Size, ~field,            ~new_value,
  "CR. 9702-04",      5.5, "CatchAbundance",           0,
  "CR. 9702-04",      6.0, "CatchAbundance",           0,
  "CR. 1002-04*",    13.5, "SurveyAbundance",       5871
)

if (!APPLY_DATA_CORRECTIONS) data_corrections <- data_corrections[0, ]

write.csv(
  excluded_no_fishery,
  file.path(cout_data, "07_QC_excluded_no_fishery.csv"),
  row.names = FALSE
)

# 5. MAIN ESTIMATION LOOP--------------------------------------------------------

surveys          <- unique(DataLong$Survey)
results_list     <- vector("list", length(surveys))
composition_list <- vector("list", length(surveys))
curve_list       <- vector("list", length(surveys))
trace_list       <- vector("list", length(surveys))
# s = 6

for (s in seq_along(surveys)) {
  
  survey_id <- surveys[s]
  message(sprintf("[%d/%d] %s", s, length(surveys), survey_id))
  
  tmp <- DataLong %>%
    filter(Survey == survey_id) %>%
    arrange(Size)
  
  tmp <- apply_corrections(tmp, survey_id)
  
  if (length(unique(tmp$Year)) != 1 ||
      length(unique(tmp$Month)) != 1 ||
      length(unique(tmp$Temp)) != 1) {
    stop("Survey = ", survey_id, " contains inconsistent temporal metadata.")
  }
  
  if (sum(tmp$SurveyAbundance, na.rm = TRUE) <= 0) {
    stop("Survey abundance sums to zero for Survey = ", survey_id)
  }
  
  if (sum(tmp$CatchAbundance, na.rm = TRUE) <= 0) {
    stop("Catch composition sums to zero for Survey = ", survey_id)
  }
  
  tmpPar <- DataPar %>% filter(Survey == survey_id)
  
  if (nrow(tmpPar) != 1) {
    stop("Expected exactly one parameter row for Survey = ", survey_id)
  }
  
  # Parameterization is on log scale to enforce positivity.
  par_start <- c(
    log(tmpPar$L50),
    log(tmpPar$SR)
  )
  
  # Initial parameter correction 
  if (survey_id == "CR. 9808-09") {
    par_start <- log(c(12, 0.5))
  }
  
  # par_start <- c(log(16), log(2)) 
  lower_bounds <- c(
    log(tmpPar$L50_Lower),
    log(tmpPar$SR_Lower)
  )
  
  # lower_bounds <- c(log(8), log(0.1))
  
  upper_bounds <- c(
    log(tmpPar$L50_Upper),
    log(tmpPar$SR_Upper)
  )
  
  # upper_bounds <- c(log(35), log(6))
  
  if (any(!is.finite(c(par_start, lower_bounds, upper_bounds)))) {
    stop("Non-finite start/bounds for Survey = ", survey_id)
  }
  
  if (any(lower_bounds >= upper_bounds)) {
    stop("Invalid parameter bounds for Survey = ", survey_id)
  }
  
  # Ensure starting values are strictly inside bounds.
  par_start <- pmax(par_start, lower_bounds + 1e-6)
  par_start <- pmin(par_start, upper_bounds - 1e-6)
  
  fit <- fit_selectivity(
    Data = tmp,
    par_start = par_start,
    lower_bounds = lower_bounds,
    upper_bounds = upper_bounds,
    seed = BASE_SEED + s,
    trace = TRUE
  )
  
  if (!fit$converged) {
    warning("Optimization failed for Survey = ", survey_id)
  }
  
  par_hat <- fit$par_log
  bounds <- if (fit$converged) {
    check_boundaries(par_hat, lower_bounds, upper_bounds)
  } else {
    c(L50 = TRUE, SR = TRUE)
  }
  
  L50_hat <- if (fit$converged) exp(par_hat[1]) else NA_real_
  SR_hat  <- if (fit$converged) exp(par_hat[2]) else NA_real_
  
  c_obs <- normalize_comp(tmp$CatchAbundance)
  p_exp <- if (fit$converged) expected_catch_comp(par_hat, tmp) else rep(NA_real_, nrow(tmp))
  
  H <- if (fit$converged) {
    hellinger_distance(c_obs, p_exp)
  } else {
    NA_real_
  }
  
  accepted <- fit$converged && !any(bounds)
  
  # Formal goodness-of-fit: bootstrap-calibrated multinomial deviance
  
  gof <- NULL
  
  if (RUN_GOF_BOOTSTRAP && accepted) {
    gof <- gof_bootstrap_deviance(
      Data = tmp,
      par_hat = par_hat,
      lower_bounds = lower_bounds,
      upper_bounds = upper_bounds,
      B = B_GOF,
      Neff_survey = NEFF_SURVEY,
      Neff_fishery = NEFF_FISHERY,
      seed = BASE_SEED + 20000L + s
    )
  }
  
  if (is.null(gof)) {
    gof_deviance <- NA_real_
    gof_p <- NA_real_
    gof_mc_se <- NA_real_
    gof_n_valid <- NA_integer_
    gof_convergence <- NA_real_
  } else {
    gof_deviance <- gof$deviance_obs
    gof_p <- gof$p_value
    gof_mc_se <- gof$mc_se
    gof_n_valid <- gof$n_valid
    gof_convergence <- gof$convergence
  }
  
  # Bootstrap uncertainty
  
  boot <- NULL
  boot_file <- file.path(
    cout_boot,
    paste0("bootstrap_", gsub("[^A-Za-z0-9_-]", "_", survey_id), ".rds")
  )
  
  if (RUN_BOOTSTRAP && accepted) {
    if (file.exists(boot_file) && !RECOMPUTE_BOOTSTRAP) {
      boot <- readRDS(boot_file)
    } else {
      boot <- bootstrap_selectivity(
        Data = tmp,
        par_hat = par_hat,
        lower_bounds = lower_bounds,
        upper_bounds = upper_bounds,
        B = B_BOOT,
        Neff_survey = NEFF_SURVEY,
        Neff_fishery = NEFF_FISHERY,
        seed = BASE_SEED + 10000L + s
      )
      saveRDS(boot, boot_file)
    }
  }
  
  if (is.null(boot)) {
    L50_low <- L50_high <- SR_low <- SR_high <- NA_real_
    boot_n_valid <- NA_integer_
    boot_convergence <- NA_real_
    boot_boundary_rate <- NA_real_
  } else {
    L50_low <- boot$L50_ci[1]
    L50_high <- boot$L50_ci[2]
    SR_low <- boot$SR_ci[1]
    SR_high <- boot$SR_ci[2]
    boot_n_valid <- boot$n_valid
    boot_convergence <- boot$convergence
    boot_boundary_rate <- boot$boundary_rate
  }
  
  # Store season-level result
  
  results_list[[s]] <- data.frame(
    Year = unique(tmp$Year),
    Month = unique(tmp$Month),
    Date = as.Date(sprintf("%04d-%02d-15", unique(tmp$Year), unique(tmp$Month))),
    Temp = unique(tmp$Temp),
    Temp_label = unique(tmp$Temp_label),
    Survey = survey_id,
    n_length_classes = nrow(tmp),
    L50 = L50_hat,
    L50_Lower = L50_low,
    L50_Upper = L50_high,
    SR = SR_hat,
    SR_Lower = SR_low,
    SR_Upper = SR_high,
    Hellinger = H,
    GOF_Deviance = gof_deviance,
    GOF_p = gof_p,
    GOF_MC_SE = gof_mc_se,
    GOF_B = ifelse(is.null(gof), NA_integer_, B_GOF),
    GOF_n_valid = gof_n_valid,
    GOF_convergence = gof_convergence,
    converged = fit$converged,
    global_status = fit$global_status,
    local_status = fit$local_status,
    optimization = fit$method,
    at_bound_L50 = unname(bounds["L50"]),
    at_bound_SR = unname(bounds["SR"]),
    accepted = accepted,
    objective = fit$objective,
    boot_B = ifelse(is.null(boot), NA_integer_, B_BOOT),
    boot_Neff_survey = ifelse(is.null(boot), NA_integer_, NEFF_SURVEY),
    boot_Neff_fishery = ifelse(is.null(boot), NA_integer_, NEFF_FISHERY),
    boot_n_valid = boot_n_valid,
    boot_convergence = boot_convergence,
    boot_boundary_rate = boot_boundary_rate,
    stringsAsFactors = FALSE
  )
  
  # Observed vs expected composition for Supplementary Figure S3
  
  composition_list[[s]] <- data.frame(
    Year = unique(tmp$Year),
    Month = unique(tmp$Month),
    Temp = unique(tmp$Temp),
    Temp_label = unique(tmp$Temp_label),
    Survey = survey_id,
    Size = tmp$Size,
    Observed = c_obs,
    Expected = p_exp,
    Hellinger = H,
    GOF_p = gof_p,
    accepted = accepted
  )
  
  # Selectivity curve points
  
  size_grid <- seq(min(tmp$Size, na.rm = TRUE), max(tmp$Size, na.rm = TRUE), by = 0.1)
  
  curve_list[[s]] <- data.frame(
    Year = unique(tmp$Year),
    Month = unique(tmp$Month),
    Temp = unique(tmp$Temp),
    Temp_label = unique(tmp$Temp_label),
    Survey = survey_id,
    Size = size_grid,
    Selectivity = if (fit$converged) {
      logistic_select(size_grid, L50_hat, SR_hat)
    } else {
      NA_real_
    }
  )
  
  trace_list[[s]] <- if (!is.null(fit$trace)) {
    fit$trace %>% mutate(Survey = survey_id)
  } else {
    NULL
  }
}

results <- bind_rows(results_list) %>% arrange(Date)

# Multiple-season diagnostic adjustment. GOF p-values are not used to exclude
# fits; the BH-adjusted value is provided to identify lack-of-fit signals that
# remain notable across the full set of seasons.
results$GOF_p_FDR <- NA_real_
idx_gof <- which(results$accepted & is.finite(results$GOF_p))
if (length(idx_gof) > 0) {
  results$GOF_p_FDR[idx_gof] <- if (GOF_ADJUST_FDR) {
    p.adjust(results$GOF_p[idx_gof], method = "BH")
  } else {
    results$GOF_p[idx_gof]
  }
}
results$GOF_flag_raw <- is.finite(results$GOF_p) & results$GOF_p < GOF_ALPHA
results$GOF_flag_FDR <- is.finite(results$GOF_p_FDR) & results$GOF_p_FDR < GOF_ALPHA

compositions <- bind_rows(composition_list) %>%
  select(-any_of("GOF_p")) %>%
  left_join(
    results %>% select(Survey, GOF_p, GOF_p_FDR),
    by = "Survey"
  )
selectivity_curves <- bind_rows(curve_list)
optimization_trace <- bind_rows(trace_list)

# 6. SENSITIVITY TO EFFECTIVE SAMPLE SIZE--------------------------------------

neff_sensitivity <- NULL

if (RUN_NEFF_SENSITIVITY) {
  
  sens_list <- list()
  counter <- 1L
  
  accepted_results <- results %>% filter(accepted)
  
  for (i in seq_len(nrow(accepted_results))) {
    
    survey_id <- accepted_results$Survey[i]
    s_index <- match(survey_id, surveys)
    
    message(
      "Neff sensitivity [", i, "/", nrow(accepted_results), "] ", survey_id
    )
    
    tmp <- DataLong %>%
      filter(Survey == survey_id) %>%
      arrange(Size)
    
    tmp <- apply_corrections(tmp, survey_id)
    
    tmpPar <- DataPar %>% filter(Survey == survey_id)
    
    lower_bounds <- c(log(tmpPar$L50_Lower), log(tmpPar$SR_Lower))
    upper_bounds <- c(log(tmpPar$L50_Upper), log(tmpPar$SR_Upper))
    par_hat <- log(c(accepted_results$L50[i], accepted_results$SR[i]))
    
    for (n_eff in NEFF_GRID) {
      
      bs <- bootstrap_selectivity(
        Data = tmp,
        par_hat = par_hat,
        lower_bounds = lower_bounds,
        upper_bounds = upper_bounds,
        B = B_SENS,
        Neff_survey = n_eff,
        Neff_fishery = n_eff,
        seed = BASE_SEED + 50000L + s_index * 100L + n_eff
      )
      
      sens_list[[counter]] <- data.frame(
        Survey = survey_id,
        Year = accepted_results$Year[i],
        Temp = accepted_results$Temp[i],
        Temp_label = accepted_results$Temp_label[i],
        Neff = n_eff,
        L50 = accepted_results$L50[i],
        L50_Lower = bs$L50_ci[1],
        L50_Upper = bs$L50_ci[2],
        L50_CI_width = diff(bs$L50_ci),
        SR = accepted_results$SR[i],
        SR_Lower = bs$SR_ci[1],
        SR_Upper = bs$SR_ci[2],
        SR_CI_width = diff(bs$SR_ci),
        convergence = bs$convergence,
        boundary_rate = bs$boundary_rate
      )
      
      counter <- counter + 1L
    }
  }
  
  neff_sensitivity <- bind_rows(sens_list)
}

# Reference estimates ----------------------------------------------------
results0 <- read_xlsx(file.path(cin_int, "07_selectivity_estimates.xlsx"))

res0 <- results0 %>%
  filter(fit_comment == "OK") %>%
  select(Temp_label, L50, SR)

res <- results %>%
  filter(accepted) %>%
  select(Temp_label, L50, SR)

tmp <- merge(res, res0, by = "Temp_label",  suffixes = c(".1", ".0"))

# Comparison --------------------------------------------------------------
png(filename = file.path(cout_fig, "07_selectivity_comparison.png"),
    width = 18*0.7,  height = 12*0.7,  units = "cm",  res = 600,  pointsize = 10,
    bg = "white")
plot_comparison(tmp); dev.off()

# Historical comparison only --------------------------------------------
# v0 contains the estimates and diagnostics from the same fitted model.
# v1 retains historical point estimates for comparison; its diagnostic
# columns are inherited from v0 and must not be interpreted as v1 fit diagnostics.

results_v0 <- results

results_v1 <- results_v0 %>%
  rows_update(
    res0 %>%
      filter(Temp_label != "1998-II") %>%
      select(Temp_label, L50, SR),
    by = "Temp_label",
    unmatched = "ignore"
  )
write.csv(results_v0, file.path(cout_data, "07_selectivity_estimates_v0.csv"),
          row.names = FALSE)
write.csv(results_v1, file.path(cout_data, "07_selectivity_estimates_v1.csv"),
          row.names = FALSE)

# Use one fitted model for the main tables, figures and downstream analyses.
results <- results_v0

# 7. TABLES ------------------------------------------------------------------
# Supplementary Table S2: search bounds and numerical specifications -----------
Table_S2_bounds <- DataPar %>%
  filter(Survey %in% surveys) %>%
  mutate(
    L50 = if_else(Survey == "CR. 9808-09", 12, L50),
    SR  = if_else(Survey == "CR. 9808-09", 0.5, SR)
  ) %>%
  select(Survey, L50, SR, L50_Lower, L50_Upper, SR_Lower, SR_Upper) %>%
  arrange(match(Survey, surveys))

Table_S2_settings <- tibble(
  setting = c(
    "selectivity_form",
    "objective",
    "L50_lower",
    "L50_upper",
    "SR_lower",
    "SR_upper",
    "global_optimizer",
    "global_maxeval",
    "global_population",
    "global_xtol_rel",
    "local_optimizer",
    "local_maxeval",
    "local_xtol_rel",
    "local_ftol_rel",
    "boundary_tolerance_fraction",
    "bootstrap_Neff_survey",
    "bootstrap_Neff_fishery",
    "bootstrap_replicates",
    "gof_bootstrap_replicates",
    "bootstrap_optimizer",
    "bootstrap_maxit",
    "bootstrap_factr",
    "gof_alpha",
    "gof_fdr_adjustment"
  ),
  value = as.character(c(
    OSEL,
    "-sum(c_l * log(p_l))",
    L50_BOUNDS[1],
    L50_BOUNDS[2],
    SR_BOUNDS[1],
    SR_BOUNDS[2],
    "NLOPT_GN_CRS2_LM",
    GLOBAL_MAXEVAL,
    GLOBAL_POPULATION,
    GLOBAL_XTOL_REL,
    "NLOPT_LD_LBFGS",
    LOCAL_MAXEVAL,
    LOCAL_XTOL_REL,
    LOCAL_FTOL_REL,
    BOUNDARY_TOL_FRAC,
    NEFF_SURVEY,
    NEFF_FISHERY,
    B_BOOT,
    B_GOF,
    "L-BFGS-B",
    BOOT_MAXIT,
    BOOT_FACTR,
    GOF_ALPHA,
    ifelse(GOF_ADJUST_FDR, "Benjamini-Hochberg", "none")
  ))
)

# Supplementary Table S3: estimates + diagnostics -----------------------------
Table_S3 <- results %>%
  filter(accepted) %>%
  select(
    Year, Month, Temp, Temp_label, Survey,
    L50, L50_Lower, L50_Upper,
    SR, SR_Lower, SR_Upper,
    Hellinger, GOF_Deviance, GOF_p, GOF_p_FDR, GOF_MC_SE,
    GOF_B, GOF_n_valid, GOF_convergence, GOF_flag_raw, GOF_flag_FDR,
    converged, at_bound_L50, at_bound_SR, accepted,
    boot_B, boot_n_valid, boot_convergence, boot_boundary_rate
  )

# Compact summary for Results drafting -----------------------------------------
Results_summary <- data.frame(
  metric = c(
    "Number of season-specific fits",
    "Accepted fits",
    "Non-informative boundary fits",
    "Median L50 (accepted)",
    "Minimum L50 (accepted)",
    "Maximum L50 (accepted)",
    "Median SR (accepted)",
    "Minimum SR (accepted)",
    "Maximum SR (accepted)",
    "Median Hellinger (accepted)",
    "Maximum Hellinger (accepted)",
    "Minimum GOF bootstrap p-value (accepted)",
    "GOF flags p < 0.05 (raw)",
    "GOF flags q < 0.05 (BH-FDR)"
  ),
  value = c(
    nrow(results),
    sum(results$accepted, na.rm = TRUE),
    sum(results$converged & (results$at_bound_L50 | results$at_bound_SR), na.rm = TRUE),
    median(results$L50[results$accepted], na.rm = TRUE),
    min(results$L50[results$accepted], na.rm = TRUE),
    max(results$L50[results$accepted], na.rm = TRUE),
    median(results$SR[results$accepted], na.rm = TRUE),
    min(results$SR[results$accepted], na.rm = TRUE),
    max(results$SR[results$accepted], na.rm = TRUE),
    median(results$Hellinger[results$accepted], na.rm = TRUE),
    max(results$Hellinger[results$accepted], na.rm = TRUE),
    min(results$GOF_p[results$accepted], na.rm = TRUE),
    sum(results$GOF_flag_raw[results$accepted], na.rm = TRUE),
    sum(results$GOF_flag_FDR[results$accepted], na.rm = TRUE)
  )
)

# Write output files ------------------------------------------------------
write.csv(compositions,file.path(cout_data, "07_observed_expected_compositions_v0.csv"),
  row.names = FALSE)
write.csv(selectivity_curves,file.path(cout_data, "07_selectivity_curves_v0.csv"),
  row.names = FALSE)
write.csv(Results_summary, file.path(cout_data, "07_selectivity_summary.csv"),
  row.names = FALSE)
write_xlsx(list(bounds = Table_S2_bounds, numerical_settings = Table_S2_settings),
           path = file.path(cout_data, "07_S2_optimization_specifications.xlsx"))
write_xlsx(list(estimates_diagnostics = Table_S3), 
           path = file.path(cout_data, "07_S3_selectivity_estimates_diagnostics.xlsx"))

if (!is.null(neff_sensitivity)) {
  write_xlsx(list(
      season_level = neff_sensitivity,
      summary = neff_sensitivity %>%
        group_by(Neff) %>%
        summarise(
          n = n(),
          median_L50_CI_width = median(L50_CI_width, na.rm = TRUE),
          Q25_L50_CI_width = quantile(L50_CI_width, 0.25, na.rm = TRUE),
          Q75_L50_CI_width = quantile(L50_CI_width, 0.75, na.rm = TRUE),
          median_SR_CI_width = median(SR_CI_width, na.rm = TRUE),
          Q25_SR_CI_width = quantile(SR_CI_width, 0.25, na.rm = TRUE),
          Q75_SR_CI_width = quantile(SR_CI_width, 0.75, na.rm = TRUE),
          median_convergence = median(convergence, na.rm = TRUE),
          median_boundary_rate = median(boundary_rate, na.rm = TRUE),
          .groups = "drop"
        )
    ),
    path = file.path(cout_data, "07_S4_Neff_sensitivity.xlsx")
  )
}

# 8. MAIN BASE FIGURE — TEMPORAL SELECTIVITY SERIES------------------------------
theme_cjfas <- theme_bw(base_size = 9) +
  theme(
    legend.position = "none",
    
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(
      linewidth = 0.25,
      colour = "grey88"
    ),
    
    panel.border = element_rect(
      colour = "black",
      linewidth = 0.4,
      fill = NA
    ),
    
    strip.background = element_rect(
      fill = "grey92",
      colour = "black",
      linewidth = 0.4
    ),
    
    strip.text = element_text(
      size = 8.5,
      face = "plain"
    ),
    
    axis.text = element_text(
      size = 8,
      colour = "black"
    ),
    
    axis.title = element_text(
      size = 9,
      colour = "black"
    ),
    
    # tick principal: cada año
    axis.ticks.x = element_line(
      linewidth = 0.4,
      colour = "black"
    ),
    
    axis.ticks.length.x = unit(0.97, "mm"),
    
    # ticks menores: 0.25 y 0.75
    axis.minor.ticks.x.bottom = element_line(
      linewidth = 0.3,
      colour = "black"
    ),
    
    axis.minor.ticks.length.x.bottom = unit(0.50, "mm"),
    
    plot.margin = margin(4, 5, 4, 5)
  )

plot_dat <- results %>% filter(accepted)
plot_dat$Date <- plot_dat$Year + 
  ifelse(plot_dat$Month < 7, 0.25, 0.75)

season_month <- results %>%
  group_by(Temp) %>%
  summarise(
    Month_ref = median(Month, na.rm = TRUE),
    .groups = "drop"
  )

plot_dat <- plot_dat %>%
  tidyr::complete(
    Year = seq(min(results$Year, na.rm = TRUE),
               max(results$Year, na.rm = TRUE),
               by = 1),
    Temp = unique(results$Temp)
  ) %>%
  left_join(season_month, by = "Temp") %>%
  mutate(
    # Para observaciones existentes usa Month;
    # para combinaciones faltantes usa el mes representativo
    Month_plot = coalesce(Month, Month_ref),
    
    Date = Year +
      ifelse(Month_plot < 7, 0.25, 0.75)
  ) %>%
  arrange(Date)

ref_l50 <- plot_dat %>%
  summarise(
    n = sum(is.finite(L50)),
    mean = mean(L50, na.rm = TRUE),
    sd = sd(L50, na.rm = TRUE),
    se = sd / sqrt(n),
    tcrit = qt(0.975, df = n - 1),
    lower = mean - tcrit * se,
    upper = mean + tcrit * se,
    .groups = "drop"
  )

ref_sr <- plot_dat %>%
  summarise(
    n = sum(is.finite(SR)),
    mean = mean(SR, na.rm = TRUE),
    sd = sd(SR, na.rm = TRUE),
    se = sd / sqrt(n),
    tcrit = qt(0.975, df = n - 1),
    lower = mean - tcrit * se,
    upper = mean + tcrit * se,
    .groups = "drop"
  )

season_labels <- as_labeller(c(
  "I"  = "I: First fishing season",
  "II" = "II: Second fishing season"
))

#999999

str(results0)
str(plot_dat)

p_l50 <- ggplot(plot_dat, aes(x = Date, y = L50)) +
  # Media de largo plazo de cada temporada
  # geom_rect(
  #   data = ref_l50,
  #   aes(
  #     xmin = -Inf, xmax = Inf,
  #     ymin = lower, ymax = upper
  #   ),
  #   inherit.aes = FALSE,
  #   fill = "grey80",
  #   colour = NA
  # ) +
  
  # Línea media
  geom_hline(
    data = ref_l50,
    aes(yintercept = mean),
    inherit.aes = FALSE,
    linetype = 2,
    linewidth = 0.4,
    colour = "grey35"
  ) +
  
  # 95% CI
  geom_errorbar(
    aes(
      ymin = L50_Lower,
      ymax = L50_Upper
    ),
    width = 0.15,
    linewidth = 0.35,
    colour = "grey25",
    na.rm = TRUE
  ) +
  
  # Serie temporal
  geom_line(
    # aes(group = Temp),
    linewidth = 0.55,
    colour = "black",
    na.rm = TRUE
  ) +
  # 
  # Estimaciones
  geom_point(
    aes(fill = Temp),
    shape = 22,
    size = 2.5,
    stroke = 0.75,
    na.rm = TRUE
  ) +
  
  # facet_wrap(
  #   ~Temp,
  #   ncol = 2,
  #   scales = "fixed",
  #   axes = "all",
  #   axis.labels = "all",
  #   labeller = season_labels
  # ) +
  
  scale_fill_manual(
    values = c(
      "I"  = "white",
      "II" = "black"
    ),
    labels = c(
      "I"  = "I temporada",
      "II" = "II temporada"
    ),
    name = NULL
  ) +
  
  scale_x_continuous(
    breaks = seq(1995, 2025, by = 1),
    
    labels = function(x) {
      ifelse(x %% 5 == 0, x, "")
    },
    
    minor_breaks = sort(c(
      seq(1995.25, 2025.25, by = 1),
      seq(1995.75, 2025.75, by = 1)
    )),
    
    limits = c(1995, 2025.99),
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    breaks = seq(8, 16, by = 2)
  ) +
  
  labs(
    x = NULL,
    y = expression(L[50] ~ "(cm)")
  ) +
  
  theme_cjfas

p_l50

p_sr <- ggplot(plot_dat, aes(x = Date, y = SR)) +
  # Banda IC 95% de la media
  # geom_rect(
  #   data = ref_sr,
  #   aes(
  #     xmin = -Inf, xmax = Inf,
  #     ymin = lower, ymax = upper
  #   ),
  #   inherit.aes = FALSE,
  #   fill = "grey80",
  #   colour = NA
  # ) +
  
  # Línea media
  geom_hline(
    data = ref_sr,
    aes(yintercept = mean),
    inherit.aes = FALSE,
    linetype = 2,
    linewidth = 0.4,
    colour = "grey35"
  ) +
  # 95% CI
  geom_errorbar(
    aes(
      ymin = SR_Lower,
      ymax = SR_Upper
    ),
    width = 0.15,
    linewidth = 0.35,
    colour = "grey25",
    na.rm = TRUE
  ) +
  
  geom_line(
    # aes(group = Temp),
    linewidth = 0.55,
    colour = "black",
    na.rm = TRUE
  ) +
  
  geom_point(
    aes(fill = Temp),
    shape = 22,
    size = 2.5,
    stroke = 0.75,
    na.rm = TRUE
  ) +
  
  # facet_wrap(
  #   ~Temp,
  #   ncol = 2,
  #   scales = "fixed",
  #   axes = "all",
  #   axis.labels = "all",
  #   labeller = season_labels
  # ) +
  
  scale_fill_manual(
    values = c(
      "I"  = "white",
      "II" = "black"
    ),
    labels = c(
      "I"  = "I temporada",
      "II" = "II temporada"
    ),
    name = NULL
  ) +
  
  scale_x_continuous(
    breaks = seq(1995, 2025, by = 1),
    
    labels = function(x) {
      ifelse(x %% 5 == 0, x, "")
    },
    
    minor_breaks = sort(c(
      seq(1995.25, 2025.25, by = 1),
      seq(1995.75, 2025.75, by = 1)
    )),
    
    limits = c(1995, 2025.99),
    expand = expansion(mult = 0)
  ) +
  
  scale_y_continuous(
    breaks = seq(0, 1.5, by = 0.5),
    limits = c(0, 1.65),
    expand = expansion(mult = c(0, 0.03))
  ) +
  
  labs(
    x = NULL,
    y = expression(SR ~ "(cm)")
  ) +
  
  theme_cjfas

p_sr

Fig_base_temporal <- (p_l50 / p_sr) +
  plot_annotation(
    tag_levels = "A"
  )

Fig_base_temporal

Fig_base_temporal <- (p_l50 / p_sr) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "A") &
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.justification = "center",
    legend.title = element_blank(),
    legend.text = element_text(size = 8)
  )

Fig_base_temporal

ggsave(
  filename = file.path(
    cout_fig,
    "07_S4_temporal_selectivity.png"
  ),
  plot = Fig_base_temporal,
  width = 18,
  height = 12,
  units = "cm",
  dpi = 600,
  bg = "white"
)

# 9. SUPPLEMENTARY FIGURE S3 — OBSERVED VS EXPECTED COMPOSITIONS --------------

facet_labels <- results %>%
  transmute(
    Survey,
    Facet = paste0(
      Temp_label,
      "\nH = ",
      ifelse(is.finite(Hellinger), sprintf("%.3f", Hellinger), "-"),
      "; pGOF = ",
      ifelse(is.finite(GOF_p), sprintf("%.3f", GOF_p), "-")
    ),
    Date
  )

# compositions$Expected[compositions$Expected <= 0] <- NA

comp_plot <- compositions %>%
  left_join(facet_labels, by = "Survey") %>%
  arrange(Date, Size) %>%
  mutate(Facet = factor(Facet, levels = unique(Facet)))

comp_plot$GOF_p
comp_plot$Facet

Fig_S3 <- ggplot(comp_plot, aes(x = Size)) +
  geom_col(
    aes(y = Observed),
    width = 0.5,
    fill = "grey70",
    colour = NA
  ) +
  geom_line(
    aes(y = Expected),
    linewidth = 0.55,
    colour = "black",
    na.rm = TRUE
  ) +
  facet_wrap(~Facet, ncol = 5, scales = "free_y") +
  scale_x_continuous(limits = c(5, 20)) +
  scale_y_continuous(breaks = seq(0, 1, 0.1), 
                     expand = c(-0.01, 0.01)) +
  labs(
    x = "Longitud total (cm)",
    y = "Frecuencia relativa"
  ) +
  theme_bw(base_size = 8) +
  
  theme(
    
    panel.grid.minor =
      element_blank(),
    
    panel.grid.major =
      element_blank(),
    strip.text = element_text(size = 5),
    axis.text.x = element_text(size = 5),
    axis.text.y = element_text(size = 5),
    
    strip.background = element_rect(
      fill = "grey75",
      colour = "grey70",
      linewidth = 0.3
    )
  )



# n_facets <- n_distinct(comp_plot$Facet)
# fig_s3_height <- max(7, ceiling(n_facets / 6) * 1.45)
ggsave(
  filename = file.path(
    cout_fig,
    "07_S1_observed_expected_compositions.png"
  ),
  plot = Fig_S3,
  width = 18*0.8,
  height = 24*0.8,
  units = "cm",
  dpi = 600,
  bg = "white"
)

# 10. QC FIGURE — HELLINGER + BOOTSTRAP PERFORMANCE -------------------------

qc_long <- results %>%
  filter(accepted) %>%
  select(
    Date, Temp, Hellinger, GOF_p,
    boot_convergence, boot_boundary_rate
  ) %>%
  pivot_longer(
    cols = c(
      Hellinger, GOF_p,
      boot_convergence, boot_boundary_rate
    ),
    names_to = "metric",
    values_to = "value"
  ) %>%
  mutate(
    metric = recode(
      metric,
      Hellinger = "Distancia de Hellinger",
      GOF_p = "pGOF",
      boot_convergence = "Convergencia bootstrap",
      boot_boundary_rate = "Proporción en límites"
    )
  )

Fig_QC <- ggplot(qc_long, aes(x = Date, y = value)) +
  geom_hline(
    data = data.frame(
      metric = "pGOF",
      yint = GOF_ALPHA
    ),
    aes(yintercept = yint),
    linetype = 2,
    linewidth = 0.3,
    inherit.aes = FALSE
  ) +
  geom_line(
    linewidth = 0.35,
    colour = "grey60"
  ) +
  geom_point(
    aes(fill = Temp),
    shape = 22,
    size = 1.8,
    stroke = 0.5
  ) +
  facet_wrap(
    ~metric,
    ncol = 1,
    scales = "free_y"
  ) +
  scale_fill_manual(
    values = c("I" = "white", "II" = "black"),
    labels = c("I temporada", "II temporada")
  ) +
  labs(
    x = NULL,
    y = NULL,
    fill = NULL
  ) +
  theme_bw(base_size = 10) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    strip.background = element_rect(
      fill = "grey90",
      colour = "grey40"
    )
  )

# 11. SUPPLEMENTARY FIGURE S5 — Neff SENSITIVITY -----------------------------

if (!is.null(neff_sensitivity) && nrow(neff_sensitivity) > 0) {
  
  sens_plot_dat <- neff_sensitivity %>%
    select(Neff, L50_CI_width, SR_CI_width) %>%
    pivot_longer(
      cols = c(L50_CI_width, SR_CI_width),
      names_to = "parameter",
      values_to = "CI_width"
    ) %>%
    mutate(
      parameter = recode(
        parameter,
        L50_CI_width = "L[50]",
        SR_CI_width = "SR"
      ),
      parameter = factor(
        parameter,
        levels = c("L[50]", "SR")
      )
    )
  
  Fig_S5 <- ggplot(
    sens_plot_dat,
    aes(x = factor(Neff), y = CI_width)
  ) +
    geom_boxplot(
      width = 0.62,
      outlier.shape = NA,
      linewidth = 0.4,
      fill = "grey90"
    ) +
    geom_point(
      position = position_jitter(
        width = 0.12,
        height = 0,
        seed = BASE_SEED
      ),
      alpha = 0.25,
      size = 0.8
    ) +
    facet_wrap(
      ~parameter,
      scales = "free_y",
      ncol = 2,
      labeller = label_parsed
    ) +
    labs(
      x = expression(N[eff]),
      y = "Amplitud del IC95% (cm)"
    ) +
    theme_bw(base_size = 10) +
    theme(
      panel.grid.minor = element_blank(),
      strip.background = element_rect(
        fill = "grey90",
        colour = "grey40"
      )
    )
  
  ggsave(
    filename = file.path(
      cout_supp,
      "07_S5_Neff_sensitivity.png"
    ),
    plot = Fig_S5,
    width = 18,
    height = 9,
    units = "cm",
    dpi = 600,
    bg = "white"
  )
  
} else {
  
  message("Neff sensitivity analysis not available. Figure S5 skipped.")
  
}


# 12. SELECTIVITY CURVES — QC ---------------------------------------------

# Reconstruct logistic curves using historical v1 parameters (comparison only)

selectivity_curves_v1 <- selectivity_curves %>%
  select(-Selectivity) %>%
  inner_join(
    results_v1 %>%
      select(
        Survey, Date, L50, SR, accepted
      ),
    by = "Survey"
  ) %>%
  filter(accepted) %>%
  mutate(
    Selectivity = plogis(
      log(3) * (Size - L50) / SR
    )
  ) %>%
  arrange(Date, Size)

write.csv(
  selectivity_curves_v1,
  file.path(
    cout_data,
    "07_selectivity_curves_v1.csv"
  ),
  row.names = FALSE
)

curve_plot_dat <- selectivity_curves %>%
  inner_join(
    results_v0 %>% select(Survey, Date, L50, SR, accepted),
    by = "Survey"
  ) %>%
  filter(accepted) %>%
  arrange(Date, Size) %>%
  mutate(
    Facet = paste0(
      Temp_label,
      "\nL50 = ", sprintf("%.2f", L50),
      "; SR = ", sprintf("%.2f", SR)
    ),
    Facet = factor(
      Facet,
      levels = unique(Facet)
    )
  )

Fig_S_selectivity_curves <- ggplot(
  curve_plot_dat,
  aes(x = Size, y = Selectivity)
) +
  geom_line(
    linewidth = 0.55,
    colour = "black"
  ) +
  geom_hline(
    yintercept = 0.5,
    linetype = 3,
    linewidth = 0.3
  ) +
  facet_wrap(
    ~Facet,
    ncol = 6
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = c(0, 0.5, 1)
  ) +
  labs(
    x = "Longitud total (cm)",
    y = "Selectividad"
  ) +
  theme_bw(base_size = 9) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_blank(),
    strip.text = element_text(size = 5),
    strip.background = element_rect(
      fill = "grey90",
      colour = "grey40"
    ),
    axis.text = element_text(size = 5),
    axis.title = element_text(size = 9)
  )

ggsave(
  filename = file.path(
    cout_qc,
    "07_selectivity_curves.png"
  ),
  plot = Fig_S_selectivity_curves,
  width = 9*1.5,
  height = 12*1.5,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# 13. SAVE ANALYSIS OBJECTS ------------------------------------------------

saveRDS(
  list(
    results = results,
    compositions = compositions,
    selectivity_curves = selectivity_curves,
    selectivity_curves_v0 = selectivity_curves,
    selectivity_curves_v1 = selectivity_curves_v1,
    optimization_trace = optimization_trace,
    neff_sensitivity = neff_sensitivity,
    
    provenance = list(
      parameters = "v0",
      confidence_intervals = "v0",
      diagnostics = "v0",
      compositions = "v0",
      selectivity_curves = "v0",
      optimization_trace = "v0",
      neff_sensitivity = "v0"
    ),
    
    settings = list(
      BASE_SEED = BASE_SEED,
      B_BOOT = B_BOOT,
      NEFF_SURVEY = NEFF_SURVEY,
      NEFF_FISHERY = NEFF_FISHERY,
      NEFF_GRID = NEFF_GRID,
      B_SENS = B_SENS,
      B_GOF = B_GOF,
      GOF_ALPHA = GOF_ALPHA,
      GOF_ADJUST_FDR = GOF_ADJUST_FDR,
      GLOBAL_MAXEVAL = GLOBAL_MAXEVAL,
      GLOBAL_POPULATION = GLOBAL_POPULATION,
      LOCAL_MAXEVAL = LOCAL_MAXEVAL,
      BOUNDARY_TOL_FRAC = BOUNDARY_TOL_FRAC
    )
  ),
  file.path(
    cout_data,
    "07_estimate_selectivity.rds"
  )
)
