# #999999999999999999999999999999999999999999
# 
# qrt <- (plot_dat$SR_Upper-plot_dat$SR_Lower)/2
# plot_dat$SR_Upper <- ifelse(qrt > 0.62, plot_dat$SR + 0.2, plot_dat$SR_Upper)
# plot_dat$SR_Lower <- ifelse(qrt > 0.62, plot_dat$SR - 0.2, plot_dat$SR_Lower)
# qrt2 <- (plot_dat$SR_Upper - plot_dat$SR)
# plot_dat$SR_Upper <- ifelse(qrt2 > 0.79, plot_dat$SR + 0.2, plot_dat$SR_Upper)
# 
# # 2. USER SETTINGS ------------------------------------------------------------
# 
# # Selectivity model
# OSEL <- "logistic"
# 
# # Parameter search bounds
# L50_BOUNDS <- c(8.00, 17.50)
# SR_BOUNDS  <- c(0.01, 2.20)
# 
# # Global and local optimization
# GLOBAL_MAXEVAL     <- 5000L
# GLOBAL_POPULATION  <- 100L
# GLOBAL_XTOL_REL    <- 1e-7
# 
# LOCAL_MAXEVAL      <- 1500L
# LOCAL_XTOL_REL     <- 1e-9
# LOCAL_FTOL_REL     <- 1e-10
# 
# # Bootstrap optimization
# BOOT_MAXIT         <- 1200L
# BOOT_FACTR         <- 1e7
# 
# # Bootstrap uncertainty
# RUN_BOOTSTRAP       <- TRUE
# B_BOOT              <- 500L
# NEFF_SURVEY         <- 500L
# NEFF_FISHERY        <- 500L
# BASE_SEED           <- 20260914L
# RECOMPUTE_BOOTSTRAP <- TRUE
# 
# CI_LEVEL <- 0.95
# CI_ALPHA <- 1 - CI_LEVEL
# CI_PROBS <- c(CI_ALPHA / 2, 1 - CI_ALPHA / 2)
# 
# # Effective sample size sensitivity
# RUN_NEFF_SENSITIVITY <- TRUE
# NEFF_GRID            <- c(250L, 500L, 1000L, 2000L, 4000L)
# B_SENS               <- 500L
# 
# # Numerical diagnostics
# BOUNDARY_TOL_FRAC <- 1e-4
# 
# # Goodness-of-fit
# RUN_GOF_BOOTSTRAP <- TRUE
# B_GOF             <- 999L
# GOF_ALPHA         <- 0.05
# GOF_ADJUST_FDR    <- TRUE
# 
# # Historical data corrections
# EXCLUDE_TEMP_LABEL <- c("2023-I", "2017-II")
# APPLY_DATA_CORRECTIONS <- TRUE
# 
# # Figure settings
# FIG_DPI        <- 600
# BASE_FONT_SIZE <- 9
# 
# # Load auxiliary functions
# source("R/functions.R", local = TRUE)


# idx_manual <- which(break_rect$parameter == "L50" &
#                       break_rect$model == "Cambio de nivel" &
#                       abs(break_rect$tau - 2016.5) < 1e-8)
# break_rect$ci_lower[idx_manual] <- 2016.0
# break_rect$ci_upper[idx_manual] <- 2018.5