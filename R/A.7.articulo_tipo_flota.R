#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #
# Description: Codigo para estimar par L50 & SR (general)#
# por tipo de flota                                      #
# PENDING TASKS:                                         #
#   - function (file1, file2, file3, global, sel)        #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)

# Dependencies ----------------------------------------------------------------
library(readxl); library(nloptr); library(numDeriv)
library(ggplot2); library(dplyr); library(cowplot)
library(viridis); library(tidyr); library(stringr)
library(writexl); library(patchwork)

source("R/functions.R")
# Directory -------------------------------------------------------------------
cin         <- "Articulo/cin/"
cout        <- "Articulo/cout/"
file_sel    <- "Data_flota.xlsx"
marks_s     <- seq(2, 20, 0.5)
marks_c     <- seq(5, 20, 0.5)

dir.create("Articulo/cout/R5_nloptr", showWarnings = FALSE, recursive = TRUE)

# -------------------------------------------------------------------------

# Parametros iniciales --------------------------------------------------------
paramIni     <- list(par1 = log(11.57), par2 = log(0.84))
lower_bounds <- c(par1 = log(8),  par2 = log(0.01))
upper_bounds <- c(par1 = log(16), par2 = log(4))
set.seed(09062025)

# Data ------------------------------------------------------------------------
DataLong <- read_excel(file.path(cin, file_sel)) %>%
  transmute(
    Survey,
    length           = SIZE,
    abundance_boot   = Survey_abundance,
    abundance_Acero  = ifelse(is.na(Acero),  0, Acero),
    abundance_Madera = ifelse(is.na(Madera), 0, Madera)
  )
DataLong <- DataLong[DataLong$Survey != "CR.2502-04",]
DataLong <- DataLong[DataLong$Survey != "CR.2509-10",]

# =============================================================================
# FUNCIONES
# =============================================================================

# 1. Verosimilitud CONJUNTA (joint NLL sobre todos los surveys) ---------------
#    Cada survey aporta su propia multinomial; se suman los NLL parciales.
CalcLogLikeLogistic_joint <- function(par, DataLong, catch_col) {
  par_exp   <- exp(par)
  epsilon   <- 1e-10
  surveys   <- unique(DataLong$Survey)
  total_NLL <- 0
  
  for (srv in surveys) {
    d <- DataLong %>% filter(Survey == srv)
    
    # Omitir survey sin captura para este arte
    if (sum(d[[catch_col]], na.rm = TRUE) == 0) next
    
    sel <- 1 / (1 + exp((par_exp[1] * log(3) / par_exp[2]) -
                          (d$length * log(3) / par_exp[2])))
    
    Pred  <- sel * d$abundance_boot
    Probs <- (Pred + epsilon) / sum(Pred + epsilon)
    
    Catch  <- d[[catch_col]]
    Nstand <- 1000 * floor(Catch) / floor(sum(Catch))
    Nstand[Nstand < 0] <- 0
    
    nll_srv <- tryCatch(
      -dmultinom(x = Nstand, prob = Probs, log = TRUE),
      error = function(e) 1e6
    )
    total_NLL <- total_NLL + nll_srv
  }
  return(total_NLL)
}

# 2. trace_optimization -------------------------------------------------------
trace_optimization <- function(paramIni, DataLong,
                               lower_bounds, upper_bounds, catch_col) {
  cat("Limites inferiores:", lower_bounds, "\n")
  cat("Limites superiores:", upper_bounds, "\n")
  cat("Parametros iniciales:", unlist(paramIni), "\n")
  
  trace_vals <- list(pars = list(), values = c())
  
  eval_f <- function(x) {
    val <- CalcLogLikeLogistic_joint(par = x, DataLong = DataLong,
                                     catch_col = catch_col)
    trace_vals$pars[[length(trace_vals$pars) + 1]] <<- x
    trace_vals$values <<- c(trace_vals$values, val)
    return(val)
  }
  
  # Busqueda global
  result_global <- nloptr(
    x0     = unlist(paramIni),
    eval_f = eval_f,
    lb     = lower_bounds,
    ub     = upper_bounds,
    opts   = list(
      algorithm  = "NLOPT_GN_CRS2_LM",
      maxeval    = 5000,
      xtol_rel   = 1e-6,
      population = 100
    )
  )
  
  # Refinamiento local
  result_local <- nloptr(
    x0     = result_global$solution,
    eval_f = eval_f,
    lb     = pmax(lower_bounds, result_global$solution - 0.5),
    ub     = pmin(upper_bounds, result_global$solution + 0.5),
    opts   = list(
      algorithm = "NLOPT_LN_SBPLX",
      maxeval   = 2000,
      xtol_rel  = 1e-8
    )
  )
  
  # Trace dataframe
  df_trace <- data.frame(
    Iter      = seq_along(trace_vals$values),
    L50_log   = sapply(trace_vals$pars, `[`, 1),
    SR_log    = sapply(trace_vals$pars, `[`, 2),
    NegLogLik = trace_vals$values
  )
  
  n_global     <- if (!is.null(result_global$iterations)) result_global$iterations else NA
  df_trace$Phase <- ifelse(!is.na(n_global) & df_trace$Iter <= n_global,
                           "Global", "Local")
  
  # Verificacion con optim (L-BFGS-B)
  result_verify <- optim(
    par    = result_local$solution,
    fn     = function(p) {
      tryCatch(
        CalcLogLikeLogistic_joint(p, DataLong = DataLong, catch_col = catch_col),
        error = function(e) 1e6
      )
    },
    method  = "L-BFGS-B",
    lower   = lower_bounds,
    upper   = upper_bounds,
    control = list(
      maxit    = 500,
      parscale = abs(result_local$solution) + 1e-6,
      factr    = 1e7
    )
  )
  
  if (result_verify$value < result_local$objective) {
    final_result <- result_verify$par
    method_used  <- "optim_LBFGSB"
  } else {
    final_result <- result_local$solution
    method_used  <- "nloptr_SBPLX"
  }
  
  return(list(
    funx_result   = final_result,
    funx_method   = method_used,
    global_result = result_global,
    local_result  = result_local,
    trace_data    = df_trace
  ))
}

# 3. compute_hessian ----------------------------------------------------------
compute_hessian <- function(par, DataLong, catch_col) {
  methods <- c("Richardson", "simple")
  for (m in methods) {
    hess <- try(
      numDeriv::hessian(
        func = function(p) {
          tryCatch(
            CalcLogLikeLogistic_joint(p, DataLong = DataLong,
                                      catch_col = catch_col),
            error = function(e) NA_real_
          )
        },
        x           = par,
        method      = m,
        method.args = list(eps = 1e-6, d = 0.1, r = 4)
      ),
      silent = TRUE
    )
    
    if (!inherits(hess, "try-error") &&
        all(is.finite(hess)) && !any(is.na(diag(hess))) &&
        all(diag(hess) != 0)) {
      eigenvalues <- eigen(hess, only.values = TRUE)$values
      if (all(eigenvalues > 1e-8)) {
        return(list(hessian = hess, method = m))
      }
    }
  }
  
  warning("Hessian computation failed, usando aproximacion diagonal")
  scaling_factors <- pmax(abs(par), 1e-6)
  hess_approx     <- diag(1 / scaling_factors)
  return(list(hessian = hess_approx, method = "diagonal_approximation"))
}

# 4. plot_convergence ---------------------------------------------------------
plot_convergence <- function(df_trace, name) {
  df_trace$L50_log <- exp(df_trace$L50_log)
  df_trace$SR_log  <- exp(df_trace$SR_log)
  
  df_arrows <- df_trace %>%
    mutate(x = L50_log, y = SR_log,
           xend = lead(L50_log), yend = lead(SR_log)) %>%
    filter(!is.na(xend))
  
  df_start <- df_trace %>% slice(1)
  df_end   <- df_trace %>% slice(n())
  
  p <- ggplot(df_trace, aes(x = L50_log, y = SR_log)) +
    geom_segment(data = df_arrows,
                 aes(x = x, y = y, xend = xend, yend = yend),
                 color = "grey50", alpha = 0.4, linewidth = 0.4) +
    geom_point(aes(color = NegLogLik, shape = Phase), size = 2.2, alpha = 0.8) +
    geom_point(data = df_start, aes(x = L50_log, y = SR_log),
               shape = 21, fill = "white", color = "black", size = 4, stroke = 1.2) +
    geom_text(data = df_start, aes(x = L50_log, y = SR_log),
              label = "Inicio", vjust = -1.2, hjust = 0.5, size = 3.5, color = "red") +
    geom_point(data = df_end, aes(x = L50_log, y = SR_log),
               shape = 21, fill = "white", color = "black", size = 4, stroke = 1.2) +
    geom_text(data = df_end, aes(x = L50_log, y = SR_log),
              label = "Fin", vjust = -1.2, hjust = 0.5, size = 3.5, color = "red") +
    scale_color_viridis_c(option = "H", end = 0.95) +
    scale_shape_manual(values = c("Global" = 16, "Local" = 17)) +
    theme_cowplot() +
    labs(title = paste("Convergencia:", name),
         x = "L50", y = "SR", color = "-NegLogLik", shape = "Phase")
  
  return(p)
}

# 5. calculate_fit_metrics ----------------------------------------------------
#    Metricas globales: suma sobre todos los surveys
calculate_fit_metrics <- function(pars, DataLong, catch_col, paramIni) {
  est <- exp(pars)
  names(est) <- c("L50", "SR")
  
  surveys   <- unique(DataLong$Survey)
  loglik    <- 0
  loglik_null <- 0
  sse       <- 0
  sst       <- 0
  n_total   <- 0
  
  for (srv in surveys) {
    d <- DataLong %>% filter(Survey == srv)
    if (sum(d[[catch_col]], na.rm = TRUE) == 0) next
    
    sel   <- 1 / (1 + exp((est[["L50"]] * log(3) / est[["SR"]]) -
                            (d$length * log(3) / est[["SR"]])))
    Pred  <- sel * d$abundance_boot
    Probs <- (Pred + 1e-10) / sum(Pred + 1e-10)
    
    Catch  <- d[[catch_col]]
    Nstand <- 1000 * floor(Catch) / floor(sum(Catch))
    Nstand[Nstand < 0] <- 0
    
    ll_m  <- dmultinom(x = Nstand, prob = Probs, log = TRUE)
    ll_n  <- dmultinom(x = Nstand,
                       prob = rep(1 / length(Nstand), length(Nstand)), log = TRUE)
    
    Exp   <- Probs * sum(Nstand)
    mu    <- mean(Nstand)
    
    loglik      <- loglik + ll_m
    loglik_null <- loglik_null + ll_n
    sse         <- sse + sum((Nstand - Exp)^2)
    sst         <- sst + sum((Nstand - mu)^2)
    n_total     <- n_total + nrow(d)
  }
  
  k    <- length(pars)
  AIC  <- 2 * k - 2 * loglik
  BIC  <- log(n_total) * k - 2 * loglik
  RMSE <- sqrt(sse / n_total)
  R2   <- 1 - sse / sst
  pseudoR2 <- 1 - (loglik / loglik_null)
  deviance  <- -2 * (loglik - loglik_null)
  
  TRUE_ini_par1 <- est[["L50"]] / exp(paramIni$par1)
  TRUE_ini_par2 <- est[["SR"]]  / exp(paramIni$par2)
  
  return(list(
    est          = est,
    loglik       = loglik,
    pseudoR2     = pseudoR2,
    deviance     = deviance,
    AIC          = AIC,
    BIC          = BIC,
    RMSE         = RMSE,
    R2           = R2,
    TRUE_ini_par1 = TRUE_ini_par1,
    TRUE_ini_par2 = TRUE_ini_par2
  ))
}

# =============================================================================
# ESTIMACION GLOBAL: un par (L50, SR) por flota
# =============================================================================

arte_list <- c("abundance_Acero", "abundance_Madera")
out       <- NULL

for (cap in arte_list) {
  
  if (sum(DataLong[[cap]], na.rm = TRUE) == 0) {
    cat("  ->", cap, ": sin datos\n")
    next
  }
  
  cat("\n==============================\n")
  cat("Arte (todos los surveys):", cap, "\n")
  cat("==============================\n")
  
  set.seed(1234)
  
  opt_result <- trace_optimization(
    paramIni     = paramIni,
    DataLong     = DataLong,   # <-- todos los surveys juntos
    lower_bounds = lower_bounds,
    upper_bounds = upper_bounds,
    catch_col    = cap
  )
  
  saveRDS(opt_result,
          file = paste0(cout, "/R5_nloptr_global/Result_", cap, ".rds"))
  
  p_conv <- plot_convergence(df_trace = opt_result$trace_data, name = cap)
  ggsave(filename = paste0(cout, "/R5_nloptr_global/Convergence_", cap, ".png"),
         plot = p_conv, width = 9 * 0.75, height = 6 * 0.75, bg = "#ffffff")
  
  metrics <- calculate_fit_metrics(
    pars      = opt_result$funx_result,
    DataLong  = DataLong,
    catch_col = cap,
    paramIni  = paramIni
  )
  
  hess_info   <- compute_hessian(par = opt_result$funx_result,
                                 DataLong  = DataLong,
                                 catch_col = cap)
  
  fisher_info <- tryCatch(
    solve(hess_info$hessian),
    error = function(e) diag(1 / pmax(abs(opt_result$funx_result), 1e-6))
  )
  
  se_log   <- sqrt(diag(fisher_info))
  z        <- qnorm(0.975)
  ic_lower <- exp(opt_result$funx_result - z * se_log)
  ic_upper <- exp(opt_result$funx_result + z * se_log)
  
  res <- data.frame(
    Survey    = "Global",          # todos los surveys combinados
    Arte      = cap,
    L50       = exp(opt_result$funx_result[1]),
    SR        = exp(opt_result$funx_result[2]),
    L50_Lower = ic_lower[1],
    L50_Upper = ic_upper[1],
    SR_Lower  = ic_lower[2],
    SR_Upper  = ic_upper[2],
    pseudoR2  = metrics$pseudoR2,
    deviance  = metrics$deviance,
    loglik    = metrics$loglik,
    AIC       = metrics$AIC,
    BIC       = metrics$BIC,
    RMSE      = metrics$RMSE,
    R2        = metrics$R2,
    optim     = opt_result$funx_method,
    SD_L50                = ifelse(is.na(se_log[1]), NA_real_, 
                                   exp(opt_result$funx_result[1]) * se_log[1]),
    SD_SR                 = ifelse(is.na(se_log[2]), NA_real_, 
                                   exp(opt_result$funx_result[2]) * se_log[2])
  )
  
  out <- bind_rows(out, res)
}

print(out)

filename <- "R5_pars_selec_anc_global"
write_xlsx(out, file.path(cout, paste0(filename, ".xlsx")))

# gráfica -----------------------------------------------------------------

file_par <- "R5_pars_selec_anc_global.xlsx"

# leer parámetros estimados
selectividad_params <- read_excel(file.path(cout, file_par))

# grafica -----------------------------------------------------------------
sim_all <- list()

for (i in 1:nrow(out)) {
  
  L50_sim <- rnorm(
    1000,
    mean = out$L50[i],
    sd   = out$SD_L50[i]
  )
  
  SR_sim <- rnorm(
    1000,
    mean = out$SR[i],
    sd   = out$SD_SR[i]
  )
  
  sim_df <- data.frame(
    L50  = L50_sim,
    SR   = SR_sim,
    Arte = out$Arte[i]
  )
  
  sim_all[[i]] <- sim_df
}

sim_total <- dplyr::bind_rows(sim_all)

sim_total$Flota <- ifelse(sim_total$Arte == "abundance_Acero", "Acero", "Madera")

ps_L50 <- ggplot(sim_total, aes(x = Flota, y = L50, fill = Flota)) +
  geom_boxplot(width = 0.2, outlier.shape = NA) +
  geom_violin(alpha = 0.5, color = NA) +
  labs(x = NULL, y = expression(bold(L[50](cm))), tag = "A)") +
  scale_fill_manual(values = c("Acero" = "#191970", 
                               "Madera" = "#cd0000")) +
  theme_bw() +
  theme(
    axis.text.x = element_text(hjust = 0.5, vjust = 0.5, size = 9),
    axis.text.y = element_text(size = 8),
    axis.title = element_text(face = "bold"),
    panel.border = element_rect(color = "black", fill = NA),
    plot.tag = element_text(size = 12, face = "bold"),
    plot.tag.position = c(0.02, 0.98),
    panel.grid = element_blank(), 
    legend.position = "none"
  )
ps_L50

ps_SR <- ggplot(sim_total, aes(x = Flota, y = SR, fill = Flota)) +
  geom_boxplot(width = 0.2, outlier.shape = NA) +
  geom_violin(alpha = 0.5, color = NA) +
  labs(x = NULL, y = "SR (cm)", tag = "B)") +
  scale_fill_manual(values = c("Acero" = "#191970", 
                               "Madera" = "#cd0000")) +
  theme_bw() +
  theme(
    axis.text.x = element_text(hjust = 0.5, vjust = 0.5, size = 9),
    axis.text.y = element_text(size = 8),
    axis.title = element_text(face = "bold"),
    panel.border = element_rect(color = "black", fill = NA),
    plot.tag = element_text(size = 12, face = "bold"),
    plot.tag.position = c(0.02, 0.98),
    panel.grid = element_blank(), 
    legend.position = "none"
  )
ps_SR

combined <- ps_L50 + ps_SR
combined

# guardar
ggsave(
  file.path(cout, "Tipo_flota.png"),
  plot = combined,
  width = 17,
  height = 9,
  units = "cm",
  dpi = 300
)

# comparacion flota (2 vs 1)---------------------------------------------------

CalcLogLikeLogistic_joint_reduced <- function(par, DataLong) {
  
  par_exp   <- exp(par)
  epsilon   <- 1e-10
  surveys   <- unique(DataLong$Survey)
  total_NLL <- 0
  
  for (srv in surveys) {
    
    d <- DataLong %>% filter(Survey == srv)
    
    # misma selectividad para TODO
    sel <- 1 / (1 + exp((par_exp[1] * log(3) / par_exp[2]) -
                          (d$length * log(3) / par_exp[2])))
    
    for (cap in c("abundance_Acero", "abundance_Madera")) {
      
      if (sum(d[[cap]], na.rm = TRUE) == 0) next
      
      Pred  <- sel * d$abundance_boot
      Probs <- (Pred + epsilon) / sum(Pred + epsilon)
      
      Catch  <- d[[cap]]
      Nstand <- 1000 * floor(Catch) / floor(sum(Catch))
      Nstand[Nstand < 0] <- 0
      
      nll_srv <- tryCatch(
        -dmultinom(x = Nstand, prob = Probs, log = TRUE),
        error = function(e) 1e6
      )
      
      total_NLL <- total_NLL + nll_srv
    }
  }
  
  return(total_NLL)
}

trace_optimization_reduced <- function(paramIni, DataLong,
                                       lower_bounds, upper_bounds) {
  
  eval_f <- function(x) {
    CalcLogLikeLogistic_joint_reduced(
      par = x,
      DataLong = DataLong
    )
  }
  
  result <- nloptr(
    x0 = unlist(paramIni),
    eval_f = eval_f,
    lb = lower_bounds,
    ub = upper_bounds,
    opts = list(
      algorithm = "NLOPT_LN_SBPLX",
      maxeval = 3000
    )
  )
  
  return(result)
}

opt_reduced <- trace_optimization_reduced(
  paramIni     = paramIni,
  DataLong     = DataLong,
  lower_bounds = lower_bounds,
  upper_bounds = upper_bounds
)

loglik_reduced <- -CalcLogLikeLogistic_joint_reduced(
  par = opt_reduced$solution,
  DataLong = DataLong
)

loglik_full <- sum(out$loglik)

D <- 2 * (loglik_full - loglik_reduced)
p_value <- 1 - pchisq(D, df = 2)

diff_L50 <- diff(selectividad_params$L50)
diff_SR  <- diff(selectividad_params$SR)

diff_L50
diff_SR

L50_acero  <- selectividad_params$L50[selectividad_params$Arte == "abundance_Acero"]
L50_madera <- selectividad_params$L50[selectividad_params$Arte == "abundance_Madera"]

SR_acero  <- selectividad_params$SR[selectividad_params$Arte == "abundance_Acero"]
SR_madera <- selectividad_params$SR[selectividad_params$Arte == "abundance_Madera"]

perc_L50 <- 100 * (L50_acero - L50_madera) / L50_madera
perc_SR  <- 100 * (SR_acero  - SR_madera)  / SR_madera

selectividad_params %>%
  select(Arte, L50, L50_Lower, L50_Upper, SR, SR_Lower, SR_Upper)
