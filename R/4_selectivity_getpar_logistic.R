#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #
# Description: Codigo para estimar par L50 & SR y su     #
#               respectiva gráfica                       #
# 2026/07/03                                             #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)

# Dependencies -------------------------------------------------------------------------
library(readxl)  ;  library(writexl)  ; library(ggplot2)  ; library(reshape2)
library(stringr) ; library(lubridate) ; library(DEoptim)  ; library(dplyr)
library(numDeriv); library(ggplot2)   ; library(tidyr)    ; library(dplyr)
library(viridis) ; library(cowplot)   ; library(patchwork); library(nloptr)
library(tibble)

source("R/functions.R")
# Directory -------------------------------------------------------------------------
cin_int   <- "output/data/"
cout_fig  <- "output/figures/"
cout_data <- "output/data/"

file_sel <- "R3_data_selectivity.xlsx"
file_par <- "par_init_logistic.csv" 

dir.create("output/figures/R4_nloptr", showWarnings = FALSE, recursive = TRUE)

# Parameters -------------------------------------------------------------------------
global <- FALSE #TRUE, FALSE
osel <- "logistic" #logistic, dome, knife, ddlogistic

#paramIni <- list(par1 = log(11.57), par2 = log(0.84)) # logistic
#lower_bounds <- c(par1 = log(8.00), par2 = log(0.01))   # Límite inferior
#upper_bounds <- c(par1 = log(16.00), par2 = log(4.00))   # Límite superior

# Code -------------------------------------------------------------------------
DataPar         <- read.csv(file.path(cin_int, file_par), sep = ",") 
DataPar$SR_Lower[DataPar$temp == "1997-I"] <- 0

DataLong        <- read_excel(file.path(cin_int, file_sel))
DataLong$Survey <- as.character(DataLong$Survey)
DataLong$Year   <- as.numeric(DataLong$Year)
DataLong$Month  <- as.numeric(DataLong$Month)

make_effective_counts <- function(x, Neff = 1000L) {
  p <- x / sum(x, na.rm = TRUE)
  p[!is.finite(p)] <- 0
  n <- round(Neff * p)
  # ajustar para que sumen exactamente Neff
  d <- Neff - sum(n)
  if (d != 0) {
    idx <- which.max(n)
    n[idx] <- n[idx] + d
  }
  n
}

CalcLogLikeLogistic <- function(par, Data, osel) {
  # par <- lapply(par, exp)
  par <- exp(par)
  epsilon <- 1e-10  # Pequeña constante para estabilidad numérica
  Surveys <- unique(Data$Survey)
  NegLogLikSurvey <- rep(NA, length(Surveys))
  
  for (i in 1:length(Surveys)) {
    tmp <- Data[Data$Survey == Surveys[i], ]
    
    # Calculate the probabilities with error handling
    sel <- tryCatch({
      switch(
        osel,
        "logistic" = 1 / (1 + exp((par[[1]] * log(3) / par[[2]]) - (tmp$Size * log(3) / par[[2]]))),
        "knife" = ifelse(tmp$Size >= par[[1]], 1, epsilon),
        "dome" = exp(((tmp$Size - par[[1]])^2) / (2 * (par[[2]])^2)),
        "ddlogistic" = (1 / (1 + exp((par[[1]] - tmp$Size) / par[[2]]))) *
          (1 - (1 / (1 + exp((par[[3]] - tmp$Size) / par[[4]]))))
      )
    }, error = function(e) rep(epsilon, length(tmp$Size)))
    
    Pred <- sel * tmp$SurveyAbundance
    Probs <- (Pred + epsilon)/sum(Pred + epsilon)  # # Suavizado
    
    # Standardize catches (0-1000)
    Nstand <- make_effective_counts(tmp$CatchAbundance, Neff = 1000L)
    Nstand[Nstand < 0] <- 0  # Asegurar no negatividad
    
    NegLogLikSurvey[i] <- tryCatch({
      -dmultinom(x = Nstand, prob = Probs, log = TRUE)
    }, error = function(e) {
      # Penalización por parámetros inválidos
      if(all(Probs == 0)) return(1e6)
      if(any(Probs < 0)) return(1e6)
      return(1e6)  # Valor alto para rechazar parámetros problemáticos
    })
  }
  NegLogLik <- sum(NegLogLikSurvey[is.finite(NegLogLikSurvey)], na.rm = TRUE)
  return(NegLogLik)
}

trace_optimization <- function(paramIni, tmp, osel, lower_bounds, upper_bounds) 
{
  cat("Límites inferiores:", lower_bounds, "\n")
  cat("Límites superiores:", upper_bounds, "\n")
  cat("Parámetros iniciales:", unlist(paramIni), "\n")
  
  trace_vals <- list(pars = list(), values = c())
  
  eval_f <- function(x) {
    val <- CalcLogLikeLogistic(par = x, Data = tmp, osel = osel)
    trace_vals$pars[[length(trace_vals$pars) + 1]] <<- x
    trace_vals$values <<- c(trace_vals$values, val)
    return(val)}
  
  create_grad_func <- function(Data, osel) {
    function(x) {
      numDeriv::grad(
        func = function(p) CalcLogLikeLogistic(p, Data = Data, osel = osel),
        x = x,
        method = "Richardson")}}
  
  grad_func <- create_grad_func(Data = tmp, osel = osel)
  
  # 1. Búsqueda global con algoritmo robusto
  result_global <- nloptr(
    x0 = unlist(paramIni),
    eval_f = eval_f,
    lb = lower_bounds,
    ub = upper_bounds,
    opts = list(
      algorithm = "NLOPT_GN_CRS2_LM",
      maxeval = 5000,
      xtol_rel = 1e-6,
      population = 100))
  
  # 2. Refinamiento local
  result_local <- nloptr(
    x0 = result_global$solution,
    eval_f = eval_f,
    eval_grad_f = grad_func,
    lb = pmax(lower_bounds, result_global$solution - 0.5),
    ub = pmin(upper_bounds, result_global$solution + 0.5),
    opts = list(
      algorithm = "NLOPT_LD_LBFGS",
      maxeval = 1000,
      xtol_rel = 1e-8,
      ftol_rel = 1e-8))
  
  # Crear dataframe de trace
  df_trace <- data.frame(
    Iter = seq_along(trace_vals$values),
    L50_log = sapply(trace_vals$pars, `[`, 1),
    SR_log = sapply(trace_vals$pars, `[`, 2),
    NegLogLik = trace_vals$values)
  
  n_global <- result_global$iterations
  df_trace$Phase <- ifelse(df_trace$Iter <= n_global, "Global", "Local")
  
  # 3. Verificación con otro método (opcional)
  result_verify <- optim(
    par = result_local$solution,
    fn = function(p) {
      tryCatch(
        CalcLogLikeLogistic(p, Data = tmp, osel = osel),
        error = function(e) 1e6  # Devuelve valor alto si hay error
      )
    },
    method = "L-BFGS-B",
    lower = lower_bounds,
    upper = upper_bounds,
    control = list(
      maxit = 500,
      parscale = abs(result_local$solution) + 1e-6,  # Escalado de parámetros
      factr = 1e7  # Control de tolerancia
    )
  )
  
  # Seleccionar el mejor resultado
  if(result_verify$value < result_local$objective) {
    final_result <- result_verify$par
    method_used <- "optim_BFGS"
  } else {
    final_result <- result_local$solution
    method_used <- "nloptr_LBFGS"
  }
  
  return(list(funx_result = final_result, 
              funx_method = method_used, 
              global_result = result_global,
              local_result = result_local,
              trace_data = df_trace ))
}

compute_hessian <- function(par, Data, osel) {
  methods <- c("Richardson", "simple")
  
  for (m in methods) {
    hess <- try(
      numDeriv::hessian(
        func = function(p) CalcLogLikeLogistic(p, Data = Data, osel = osel),
        x = par,
        method = m,
        method.args = list(eps = 1e-6, d = 0.1, r = 4)
      ),
      silent = TRUE
    )
    
    if (!inherits(hess, "try-error") &&
        all(is.finite(hess)) &&
        all(diag(hess) > 0)) {
      
      eig <- eigen(hess, symmetric = TRUE, only.values = TRUE)$values
      if (all(is.finite(eig)) && min(eig) > 1e-8) {
        return(list(hessian = hess, method = m, ok = TRUE))
      }
    }
  }
  
  return(list(hessian = NA, method = "failed", ok = FALSE))
}



plot_convergence <- function(df_trace, survey_name) {
  
  df_trace$L50_log <- exp(df_trace$L50_log)
  df_trace$SR_log <- exp(df_trace$SR_log)
  
  df_arrows <- df_trace %>%
    mutate(x = L50_log,
           y = SR_log,
           xend = lead(L50_log),
           yend = lead(SR_log)) %>%
    filter(!is.na(xend))
  
  df_start <- df_trace %>% slice(1)
  df_end <- df_trace %>% slice(n())
  
  p <- ggplot(df_trace, aes(x = L50_log, y = SR_log)) +
    geom_segment(data = df_arrows,
                 aes(x = x, y = y, xend = xend, yend = yend),
                 color = "grey50", alpha = 0.4, linewidth = 0.4) +
    geom_point(aes(color = NegLogLik, shape = Phase),
               size = 2.2, alpha = 0.8) +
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
    labs(
      title = paste("Convergence for", survey_name),
      x = "log(L50)", y = "log(SR)",
      color = "-LogLikelihood",
      shape = "Phase"
    )
  
  return(p)
}


calculate_fit_metrics <- function(pars, tmp, osel, paramIni) {
  est <- exp(pars)
  names(est) <- c("L50", "SR")
  sel <-   1 / (1 + exp((est[["L50"]] * log(3) / est[["SR"]]) - (tmp$Size * log(3) / est[["SR"]])))
  
  Pred <- sel * tmp$SurveyAbundance
  Probs <- Pred/sum(Pred + 1e-10)
  Nstand <- make_effective_counts(tmp$CatchAbundance, Neff = 1000L)
  
  logLik_model <- -CalcLogLikeLogistic(pars, tmp, osel)
  logLik_null <- sum(dmultinom(x = Nstand, 
                               prob = rep(1/length(Nstand), length(Nstand)), 
                               log = TRUE))
  
  loglik <- -CalcLogLikeLogistic(pars, tmp, osel)
  k <- length(pars)
  n <- nrow(tmp)
  AIC <- 2 * k - 2 * loglik
  BIC <- log(n) * k - 2 * loglik
  
  # RMSE y R2
  Obs <- Nstand
  Exp <- Probs * sum(Nstand)
  RMSE <- sqrt(mean((Obs - Exp)^2))
  R2 <- 1 - sum((Obs - Exp)^2)/sum((Obs - mean(Obs))^2)
  pseudoR2 <- 1 - (loglik/logLik_null)
  deviance <- -2*(logLik_model - logLik_null)
  
  # Verificar si se quedó en valores iniciales
  TRUE_ini_par1 <- (est[["L50"]]/exp(paramIni$par1)) 
  TRUE_ini_par2 <- (est[["SR"]]/exp(paramIni$par2)) 
  
  predicted_class <- which.max(Probs)
  observed_class <- which.max(Nstand)
  accuracy <- as.numeric(predicted_class == observed_class)
  
  return(list(
    est = est,
    loglik = loglik,
    pseudoR2 = pseudoR2,
    deviance = deviance,
    accuracy = accuracy,
    AIC = AIC,
    BIC = BIC,
    RMSE = RMSE,
    R2 = R2,
    TRUE_ini_par1 = TRUE_ini_par1,
    TRUE_ini_par2 = TRUE_ini_par2
  ))
}

make_fit_comment <- function(par_hat, lower_bounds, upper_bounds, hess_info, ci_method,
                             metrics,
                             r2_warn = 0.20,
                             pseudoR2_warn = 0) {
  
  tol <- 1e-6
  comments <- c()
  
  at_lower <- abs(par_hat - lower_bounds) < tol
  at_upper <- abs(par_hat - upper_bounds) < tol
  
  if (at_lower[1]) comments <- c(comments, "L50 at lower bound")
  if (at_upper[1]) comments <- c(comments, "L50 at upper bound")
  if (at_lower[2]) comments <- c(comments, "SR at lower bound")
  if (at_upper[2]) comments <- c(comments, "SR at upper bound")
  
  if (!hess_info$ok) {
    comments <- c(comments, "Hessian failed")
  }
  
  if (ci_method == "profile") {
    comments <- c(comments, "CI from profile likelihood")
  }
  
  if (is.finite(metrics$R2) && metrics$R2 < r2_warn) {
    comments <- c(comments, paste0("Low R2 (", round(metrics$R2, 3), ")"))
  }
  
  if (is.finite(metrics$pseudoR2) && metrics$pseudoR2 < pseudoR2_warn) {
    comments <- c(comments, paste0("Negative pseudoR2 (", round(metrics$pseudoR2, 3), ")"))
  }
  
  if (length(comments) == 0) {
    comments <- "OK"
  }
  
  paste(comments, collapse = "; ")
}

profile_ci_one <- function(par_hat, which_par, Data, osel, lower_bounds, upper_bounds,
                           n_grid = 200, conf = 0.95) {
  
  stopifnot(length(par_hat) == 2)
  stopifnot(which_par %in% c(1, 2))
  
  nll_hat <- CalcLogLikeLogistic(par_hat, Data = Data, osel = osel)
  cutoff  <- qchisq(conf, df = 1) / 2   # porque usamos NLL
  other   <- setdiff(1:2, which_par)
  
  grid_fix <- seq(lower_bounds[which_par], upper_bounds[which_par], length.out = n_grid)
  
  prof_nll <- sapply(grid_fix, function(fixed_val) {
    
    obj_fixed <- function(x_other) {
      p <- par_hat
      p[which_par] <- fixed_val
      p[other] <- x_other
      CalcLogLikeLogistic(p, Data = Data, osel = osel)
    }
    
    # valor inicial del parámetro libre
    x0 <- par_hat[other]
    
    fit <- optim(
      par = x0,
      fn = obj_fixed,
      method = "L-BFGS-B",
      lower = lower_bounds[other],
      upper = upper_bounds[other]
    )
    
    fit$value
  })
  
  delta <- prof_nll - nll_hat
  ok    <- delta <= cutoff
  
  # intervalo dentro del rango explorado
  if (!any(ok)) {
    return(list(
      grid_log = grid_fix,
      prof_nll = prof_nll,
      delta = delta,
      ci_log = c(NA_real_, NA_real_),
      ci_nat = c(NA_real_, NA_real_),
      cutoff = cutoff
    ))
  }
  
  idx <- which(ok)
  ci_log <- c(min(grid_fix[idx]), max(grid_fix[idx]))
  
  list(
    grid_log = grid_fix,
    prof_nll = prof_nll,
    delta = delta,
    ci_log = ci_log,
    ci_nat = exp(ci_log),
    cutoff = cutoff
  )
}

make_review_level <- function(fit_comment) {
  if (fit_comment == "OK") return("ok")
  
  severe_patterns <- c(
    "Hessian failed",
    "L50 at lower bound", "L50 at upper bound",
    "SR at lower bound",  "SR at upper bound",
    "Negative pseudoR2"
  )
  
  if (any(stringr::str_detect(fit_comment, severe_patterns))) {
    return("critical")
  }
  
  if (stringr::str_detect(fit_comment, "Low R2")) {
    return("review")
  }
  
  "review"
}

# selectividad por crucero  ------
out  <- NULL
survey <- unique(DataLong$Survey)

# Filtrar temporadas: estimar solo desde 1996 en adelante
survey_year_lookup <- DataLong |>
  dplyr::group_by(Survey) |>
  dplyr::summarise(
    Year = dplyr::first(Year),
    .groups = "drop"
  )

survey <- survey[
  survey %in% survey_year_lookup$Survey[
    survey_year_lookup$Year >= 1996
  ]
]

# Crear índices DESPUÉS de filtrar
vec_survey <- seq_along(survey)

# Correcciones
data_corrections <- tibble::tribble(
  ~Survey,        ~row_idx, ~field,             ~new_value,
  survey[3],     8,        "CatchAbundance",    0,
  survey[3],     9,        "CatchAbundance",    0,
  survey[29],     24,       "SurveyAbundance",   5871
)
# -------------------------------------------------------------------------

par(mfrow = c(7, 10), mar = c(0, 0, 0, 0), oma = c(1,1,1,1))
#s = 14

for (s in vec_survey) {
  
  set.seed(1234 + s)
  print(survey[s])
  
  tmp <- DataLong[DataLong$Survey == survey[s], ]
  
  # Aplicar corrección puntual solo si corresponde a este crucero
  corr_s <- data_corrections[data_corrections$Survey == survey[s], ]
  if (nrow(corr_s) > 0) {
    for (i in seq_len(nrow(corr_s))) {
      tmp[corr_s$row_idx[i], corr_s$field[i]] <- corr_s$new_value[i]
    }
  }
  
  tmp2 <- tmp |>
    dplyr::mutate(q_obs = ifelse(SurveyAbundance > 0, 
                                 CatchAbundance / SurveyAbundance, 
                                 NA_real_)) |>
    dplyr::mutate(q_obs = q_obs / sum(q_obs, na.rm = TRUE))
  
  print(tmp2[, c("Size", "SurveyAbundance", "CatchAbundance", "q_obs")], n = 50)
  
  plot(tmp2$Size, tmp2$q_obs, type = "b", pch = 16, xlab = "Size", 
       ylab = "Catch / Survey")
  mtext(survey[s], side = 3, line = -1, cex = 0.7)
  
  (tmpPar <- DataPar[DataPar$Survey == survey[s], ])
  
  paramIni <- list(par1 = log(tmpPar$L50), par2 = log(tmpPar$SR)) 
  lower_bounds <- c(par1 = log(tmpPar$L50_Lower), 
                    par2 = log(tmpPar$SR_Lower))   
  upper_bounds <- c(par1 = log(tmpPar$L50_Upper), 
                    par2 = log(tmpPar$SR_Upper))   
  
  exp(rbind(unlist(paramIni), lower_bounds, upper_bounds))
  
  
  opt_result <- trace_optimization(paramIni, tmp, osel, lower_bounds, 
                                   upper_bounds)
  opt_result
  (par_hat <- opt_result$funx_result)
  
  p_conv <- plot_convergence(df_trace = opt_result$trace_data,
                             survey_name = survey[s])
  
  saveRDS(opt_result, file = paste0("output/figures/R4_nloptr/Result_",
                                    gsub("\\*", "_", survey[s]), ".rds"))
  ggsave(filename = paste0("output/figures/R4_nloptr/Convergence_", 
                           gsub("\\*", "_", survey[s]), ".png"),
         plot = p_conv, width = 9*0.75, height = 6*0.75, bg = "#ffffff")
  
  metrics <- calculate_fit_metrics(pars = opt_result$funx_result, 
                                   tmp, 
                                   osel, 
                                   paramIni)
  
  # Calcular Hessiana e intervalos de confianza
  (hess_info <- compute_hessian(par = opt_result$funx_result, 
                                Data = tmp, osel = osel))
  
  if (!hess_info$ok) {
    ci_L50 <- profile_ci_one(
      par_hat       = opt_result$funx_result,
      which_par     = 1,
      Data          = tmp,
      osel          = osel,
      lower_bounds  = lower_bounds,
      upper_bounds  = upper_bounds,
      n_grid        = 250,
      conf          = 0.95
    )
    
    ci_SR <- profile_ci_one(
      par_hat       = opt_result$funx_result,
      which_par     = 2,
      Data          = tmp,
      osel          = osel,
      lower_bounds  = lower_bounds,
      upper_bounds  = upper_bounds,
      n_grid        = 250,
      conf          = 0.95
    )
    
    se_log   <- c(NA_real_, NA_real_)
    ic_lower <- c(ci_L50$ci_nat[1], ci_SR$ci_nat[1])
    ic_upper <- c(ci_L50$ci_nat[2], ci_SR$ci_nat[2])
    ci_method <- "profile"
    
  } else {
    fisher_info <- solve(hess_info$hessian)
    se_log <- sqrt(diag(fisher_info))
    z <- qnorm(0.995)
    ic_lower <- exp(opt_result$funx_result - z * se_log)
    ic_upper <- exp(opt_result$funx_result + z * se_log)
    ci_method <- "wald"
  }
  
  fit_comment <- make_fit_comment(
    par_hat      = opt_result$funx_result,
    lower_bounds = lower_bounds,
    upper_bounds = upper_bounds,
    hess_info    = hess_info,
    ci_method    = ci_method,
    metrics      = metrics
  )
  # Guardar resultados
  
  res <- data.frame(
    Year                  = unique(tmp$Year),
    Month                 = unique(tmp$Month),
    Temp                  = unique(tmp$Temp),
    Temp_label            = unique(tmp$Temp_label),
    Survey                = survey[s],
    L50                   = exp(opt_result$funx_result[1]),
    SR                    = exp(opt_result$funx_result[2]),
    optim                 = opt_result$funx_method,
    ci_method             = ci_method,
    fit_comment           = fit_comment,
    hess_ok               = hess_info$ok,
    hess_method           = hess_info$method,
    review_level           = make_review_level(fit_comment),
    at_lower_L50          = abs(opt_result$funx_result[1] - lower_bounds[1]) < 1e-6,
    at_upper_L50          = abs(opt_result$funx_result[1] - upper_bounds[1]) < 1e-6,
    at_lower_SR           = abs(opt_result$funx_result[2] - lower_bounds[2]) < 1e-6,
    at_upper_SR           = abs(opt_result$funx_result[2] - upper_bounds[2]) < 1e-6,
    L50_Lower             = ic_lower[1],
    L50_Upper             = ic_upper[1],
    SR_Lower              = ic_lower[2],
    SR_Upper              = ic_upper[2],
    pseudoR2              = metrics$pseudoR2,
    deviance              = metrics$deviance,
    loglik                = metrics$loglik,
    AIC                   = metrics$AIC,
    BIC                   = metrics$BIC,
    RMSE                  = metrics$RMSE,
    R2                    = metrics$R2,
    ini_par1              = metrics$TRUE_ini_par1,
    ini_par2              = metrics$TRUE_ini_par2,
    n_iters               = nrow(opt_result$trace_data),
    SD_L50                = ifelse(is.na(se_log[1]), NA_real_, 
                                   exp(opt_result$funx_result[1]) * se_log[1]),
    SD_SR                 = ifelse(is.na(se_log[2]), NA_real_, 
                                   exp(opt_result$funx_result[2]) * se_log[2])
  )
  
  out <- bind_rows(out, res)
}

out

filename <- paste("R4_pars_selec_anc", ifelse(global, "global", "temporada"), 
                  osel, sep = "_")
write_xlsx(out, file.path(cout_data, paste0(filename, ".xlsx")))


# # plot_final --------------------------------------------------------------
# 
# logistic_select <- function(Size, L50, SR) {
#   1 / (1 + exp((L50 * log(3) / SR) - (Size * log(3) / SR)))}
# 
# # -------------------------------------------------------------------------
# cin_int  <- "output/data/"
# cout_fig <- "output/figures/"
# 
# #ver cual usar, con pares inicial modificado o no abajo
# file_par <- "R4_pars_selec_anc_temporada_logistic.xlsx"
# 
# selectividad_params <- read_excel(file.path(cin_int, file_par))
# 
# selectividad_curves <- selectividad_params %>%
#   rowwise() %>%
#   do({
#     Size_range <- seq(2, 20, by = 0.5)
#     data.frame(
#       Survey = .$Survey,
#       Temp_label = .$Temp_label,
#       Size = Size_range,
#       L50 = .$L50,
#       SR = .$SR,
#       Selectividad = logistic_select(Size_range, .$L50, .$SR)
#     )
#   })
# 
# 
# DataLong2 <- merge(
#   DataLong,
#   selectividad_curves,
#   by = c("Temp_label", "Size"),
#   all = TRUE
# )
# DataLong2$CatchAbundance2 <- DataLong2$Selectividad * DataLong2$SurveyAbundance
# 
# DataLong2 <- DataLong2 %>%
#   group_by(Temp_label) %>%
#   mutate(
#     CatchTeo_rel = CatchAbundance2 * 100 / sum(CatchAbundance2, na.rm = TRUE),
#     CatchObs_rel = CatchAbundance * 100 / sum(CatchAbundance, na.rm = TRUE)
#   ) %>%
#   ungroup()
# 
# 
# temp <- ggplot(DataLong2, aes(x = Size)) +
#   geom_area(aes(y = CatchObs_rel, fill = Temp), alpha = 0.4) +
#   geom_line(aes(y = CatchObs_rel, color = Temp), lwd = 1) +
#   geom_smooth(
#     aes(y = CatchTeo_rel, color = "Pesca", fill = "Pesca"),
#     lwd = 0.8,
#     se = FALSE,
#     method = "loess",
#     span = 0.2,
#     alpha = 0.5
#   ) +
#   geom_text(
#     aes(x = 6, y = 0, label = paste("L50:", round(L50, 2))),
#     vjust = -0.5,
#     size = 2,
#     color = "gray20"
#   ) +
#   geom_text(
#     aes(x = 6, y = 7.5, label = paste("SR:", round(SR, 2))),
#     vjust = -0.5,
#     size = 2,
#     color = "gray20"
#   ) +
#   geom_vline(xintercept = 12, color = "gray10", linetype = 3, lwd = 0.4) +
#   facet_wrap(~Temp_label, scales = "free_y", ncol = 8) +
#   labs(x = "Longitud total (cm)", y = "Frecuencia relativa (%)") +
#   scale_fill_manual(
#     values = c("I" = "firebrick", "II" = "steelblue", "Pesca" = NA),
#     breaks = c("I", "II", "Pesca"),
#     labels = c("Captura observada \n- Verano", "Captura observada \n- Invierno", "Captura teórica"),
#     name = NULL
#   ) +
#   scale_color_manual(
#     values = c("I" = "firebrick", "II" = "steelblue", "Pesca" = "gray20"),
#     breaks = c("I", "II", "Pesca"),
#     labels = c("Captura observada \n- Verano", "Captura observada \n- Invierno",
#                "Captura teórica"),
#     name = NULL,
#     guide = guide_legend(
#       override.aes = list(
#         # Para I y II: línea y área (fill)
#         linetype = c(1, 1, 1),       # Todas líneas sólidas
#         fill = c("firebrick", "steelblue", NA),  # Fill solo para cruceros
#         alpha = c(0.4, 0.4, 0.5),    # Transparencias apropiadas
#         color = c("firebrick", "steelblue", "gray20")  # Colores
#       ))
#   ) +
#   scale_x_continuous(expand = expansion(mult = c(0, 0.01)), limits = c(2, NA)) +
#   theme_bw() +
#   theme(
#     panel.grid.major = element_blank(),
#     panel.grid.minor = element_blank(),
#     strip.text = element_text(size = 8.3),
#     axis.text = element_text(size = 8)
#   )
# 
# temp
# 
# #cambiar nombre de grafica segun archivo analizado
# ggsave(
#   file.path(cout_fig, "Selectivity_par_final.png"),
#   plot = temp,
#   width = 30,
#   height = 10 * 1.8,
#   bg = "white",
#   units = "cm",
#   dpi = 300
# )
# 
# 
# # -------------------------------------------------------------------------
# 
# library(dplyr)
# library(ggplot2)
# library(tidyr)
# library(forcats)
# library(scales)
# library(cowplot)
# 
# out <- read_xlsx("cout/")
# 
# dat0 <- out 
# dat0 <- dat0[dat0$review_level != "critical", ]
# 
# dat <- dat0 |>
#   arrange(Year, Month) |>
#   mutate(
#     survey_f = factor(Survey, levels = Survey),
#     time_id  = seq_len(n()),
#     year = as.numeric(Year),
#     semester = ifelse(Month %in% 1:6, 0.25, 0.75),
#     time2  = year + semester, 
#     ci_width_l50 = L50_Upper - L50_Lower,
#     ci_width_sr  = SR_Upper  - SR_Lower,
#     review_level = factor(review_level, levels = c("ok", "review", "critical")),
#     ci_method    = factor(ci_method, levels = c("wald", "profile"))
#   )
# 
# dat2 <- data.frame(time2 = seq(1987.25, 2024.75, 0.5))
# 
# p_l50 <- ggplot(dat, aes(x = time2, y = L50)) +
#   geom_errorbar(
#     aes(ymin = L50_Lower, ymax = L50_Upper, color = review_level),
#     width = 0
#   ) +
#   geom_line() +
#   labs(
#     x = "Crucero / temporada",
#     y = "L50"
#   ) +
#   theme_bw() +
#   theme(
#     legend.position = "none",
#     axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#     # panel.grid.minor = element_blank()
#   )
# 
# p_l50
# 
# p_sr <- ggplot(dat, aes(x = time_id, y = SR)) +
#   geom_errorbar(
#     aes(ymin = SR_Lower, ymax = SR_Upper, color = review_level),
#     width = 0
#   ) +
#   geom_point(
#     aes(color = review_level, shape = ci_method),
#     size = 2.5
#   ) +
#   # geom_line(color = "grey60", linewidth = 0.4) +
#   scale_x_continuous(
#     breaks = dat$time_id,
#     labels = dat$Temp_label
#   ) +
#   labs(
#     x = "Crucero / temporada",
#     y = "SR"
#   ) +
#   theme_cowplot() +
#   theme(
#     legend.position = "none",
#     axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#     panel.grid.minor = element_blank()
#   )
# 
# 
# p_sr
# plot_grid(p_l50, p_sr, ncol = 1, align = "v", labels = c("A", "B"))
# 
# p_diag <- ggplot(dat, aes(x = R2, y = pseudoR2, color = review_level)) +
#   geom_hline(yintercept = 0, linetype = 2, color = "grey50") +
#   geom_vline(xintercept = 0, linetype = 2, color = "grey50") +
#   geom_point(size = 2.8) +
#   geom_text(
#     aes(label = ifelse(review_level == "critical", Survey, "")),
#     nudge_y = 0.05,
#     size = 3,
#     check_overlap = TRUE
#   ) +
#   labs(
#     x = "R2",
#     y = "pseudoR2",
#     color = "Revisión",
#     title = "Diagnóstico de ajuste por crucero"
#   ) +
#   theme_bw()
# 
# p_diag

