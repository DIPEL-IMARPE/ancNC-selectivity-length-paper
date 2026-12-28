weighing <- function(vector, marks, ab = list(a, b), wgt){
  
  vector = as.vector(t(vector))
  vec = sum(vector)
  
  if(vec > 0 & wgt > 0){
    weight =   ab$a*(marks^ab$b)
    weight = sum(vector*weight)
    fx = wgt/weight
  }else{
    fx = NA
  }
  
  return(fx)
}

VectorInVector = function(pattern, tag)
{
  lenTag = length(pattern) - 1
  result = NULL
  for(i in seq(length(tag) - lenTag))
  {
    if(isTRUE(identical(tag[seq(i, i + lenTag)], pattern)))
      result = c(result, i)
  }
  return(result)
}

cleanZeros = function(vect, nzeros = 1)
{
  data = matrix(vect)
  data[data == 0] = NA
  
  if((sum(is.na(data)) == length(data)) | (sum(!is.na(data)) == length(data)))
    return(data)
  
  if(nzeros > 0)
  {
    iniIndex = apply(matrix(apply(data, 1, is.na)), 2, VectorInVector, pattern = c(TRUE, FALSE))
    finIndex = apply(matrix(apply(data, 1, is.na)), 2, VectorInVector, pattern = c(FALSE, TRUE))
    
    index.fill = which(!is.na(data))
    index = NULL
    for(k in seq_len(length(iniIndex)))
      index = c(index, seq(iniIndex[k] - nzeros + 1, iniIndex[k]))
    for(k in seq_len(length(finIndex)))
      index = c(index, seq(finIndex[k] + 1, finIndex[k] + nzeros))
    index = index[!index %in% index.fill]
    
    data[index] = 0
  }
  return(data)
}


logistic <- function(size, L50, slope) {
  1 / (1 + exp(-slope * (size - L50)))
}


dome <- function(size, Lopt, sigma) {
  exp(-((size - Lopt)^2) / (2 * sigma^2))
}

knife_edge <- function(size, L50) {
  ifelse(size >= L50, 1, 0)
}

double_logistic <- function(size, L50up, slope_up, 
                            L50down, slope_down) {
  up <- 1 / (1 + exp(-slope_up * (size - L50up)))
  down <- 1 / (1 + exp(slope_down * (size - L50down)))
  up * down
}

opt_bpts <- function(x) {
  #x = bpts_sum$RSS["BIC",]
  n <- length(x)
  lowest <- vector("logical", length = n-1)
  lowest[1] <- FALSE
  for (i in 2:n) {
    lowest[i] <- x[i] < x[i-1] & x[i] < x[i+1]
  }
  out <- as.integer(names(x)[lowest])
  return(out)
}

fun.axis <- function(iniTime = iniTime, finTime = finTime){
  axis(1, at = seq(iniTime, finTime, 1), labels = F, tcl = -0.2)
  axis(1, at = seq(iniTime, finTime, 5), labels = T, tcl = -0.4, cex.axis = 1.00, las = 2)
  axis(2, at = seq(0, 1.5, 0.1), labels = F, tcl = -0.2)
  axis(2, at = seq(0, 1.5, 0.2), labels = T, tcl = -0.4, cex.axis = 1.00)
  return(invisible())
}

# 07_estimate_selectivity -----------------------------------

apply_corrections <- function(dat, survey_id,
                              corrections = data_corrections) {
  
  corr <- corrections %>%
    filter(Survey == survey_id)
  
  if (nrow(corr) == 0) return(dat)
  
  for (i in seq_len(nrow(corr))) {
    
    rr <- which(dat$Size == corr$Size[i])
    ff <- corr$field[i]
    
    if (length(rr) != 1L || !ff %in% names(dat)) {
      stop("Invalid correction: ", survey_id,
           " - Size: ", corr$Size[i])
    }
    
    dat[rr, ff] <- corr$new_value[i]
  }
  
  dat
}

# 5. CORE FUNCTIONS -------------------------------------------------------------
normalize_comp <- function(x) {
  x <- as.numeric(x)
  x[!is.finite(x)] <- 0
  x[x < 0] <- NA_real_
  
  if (anyNA(x)) stop("Invalid negative values in composition.")
  
  sx <- sum(x)
  if (!is.finite(sx) || sx <= 0) stop("Composition sums to zero.")
  
  x / sx
}

logistic_select <- function(Size, L50, SR) {
  if (!is.finite(L50) || !is.finite(SR) || SR <= 0) {
    return(rep(NA_real_, length(Size)))
  }
  
  # S(L50) = 0.50; S(L50 - SR) = 0.25; S(L50 + SR) = 0.75
  plogis(log(3) * (Size - L50) / SR)
}

expected_catch_comp <- function(par_log, Data) {
  pars <- exp(par_log)
  L50 <- pars[1]
  SR  <- pars[2]
  
  S_l <- logistic_select(Data$Size, L50, SR)
  
  N_l <- as.numeric(Data$SurveyAbundance)
  N_l[!is.finite(N_l)] <- 0
  
  weighted <- N_l * S_l
  
  if (any(!is.finite(weighted)) || sum(weighted) <= 0) {
    return(rep(NA_real_, length(weighted)))
  }
  
  p_l <- weighted / sum(weighted)
  
  # Only numerical protection for log(p_l); no pseudo-count is added to data.
  eps <- 1e-15
  p_l <- pmax(p_l, eps)
  p_l / sum(p_l)
}

objective_composition <- function(par_log, Data) {
  p_l <- expected_catch_comp(par_log, Data)
  if (any(!is.finite(p_l))) return(1e12)
  
  c_l <- normalize_comp(Data$CatchAbundance)
  use <- c_l > 0
  
  value <- -sum(c_l[use] * log(p_l[use]))
  
  if (!is.finite(value)) return(1e12)
  value
}

hellinger_distance <- function(c_obs, p_exp) {
  c_obs <- normalize_comp(c_obs)
  p_exp <- normalize_comp(p_exp)
  
  (1 / sqrt(2)) * sqrt(sum((sqrt(c_obs) - sqrt(p_exp))^2))
}

# Multinomial deviance (G^2) for a composition. `Neff` supplies the effective
# multinomial sample size needed to put the discrepancy on its sampling scale.
# Zero observed cells contribute zero by continuity.
multinomial_deviance <- function(c_obs, p_exp, Neff) {
  c_obs <- normalize_comp(c_obs)
  p_exp <- normalize_comp(p_exp)
  
  if (!is.finite(Neff) || Neff <= 0) stop("Neff must be positive.")
  
  use <- c_obs > 0
  2 * Neff * sum(c_obs[use] * log(c_obs[use] / p_exp[use]))
}

check_boundaries <- function(par_log, lower_bounds, upper_bounds,
                             tol_frac = BOUNDARY_TOL_FRAC) {
  est <- exp(par_log)
  lo  <- exp(lower_bounds)
  hi  <- exp(upper_bounds)
  
  tol <- pmax((hi - lo) * tol_frac, .Machine$double.eps^0.5)
  
  at_lower <- (est - lo) <= tol
  at_upper <- (hi - est) <= tol
  
  c(
    L50 = at_lower[1] || at_upper[1],
    SR  = at_lower[2] || at_upper[2]
  )
}

# 6. GLOBAL + LOCAL OPTIMIZATION------------------------------------------------

fit_selectivity <- function(
    Data,
    par_start,
    lower_bounds,
    upper_bounds,
    seed = BASE_SEED,
    trace = FALSE
) {
  
  set.seed(seed)
  
  par_start <- pmax(par_start, lower_bounds + 1e-10)
  par_start <- pmin(par_start, upper_bounds - 1e-10)
  
  trace_env <- new.env(parent = emptyenv())
  trace_env$par <- list()
  trace_env$obj <- numeric()
  trace_env$phase <- character()
  
  eval_global <- function(x) {
    val <- objective_composition(x, Data = Data)
    
    if (trace) {
      trace_env$par[[length(trace_env$par) + 1L]] <- x
      trace_env$obj <- c(trace_env$obj, val)
      trace_env$phase <- c(trace_env$phase, "Global")
    }
    
    val
  }
  
  global_fit <- try(
    nloptr::nloptr(
      x0 = par_start,
      eval_f = eval_global,
      lb = lower_bounds,
      ub = upper_bounds,
      opts = list(
        algorithm = "NLOPT_GN_CRS2_LM",
        maxeval = GLOBAL_MAXEVAL,
        population = GLOBAL_POPULATION,
        xtol_rel = GLOBAL_XTOL_REL,
        print_level = 0
      )
    ),
    silent = TRUE
  )
  
  global_ok <- !inherits(global_fit, "try-error") &&
    is.list(global_fit) &&
    is.finite(global_fit$objective) &&
    all(is.finite(global_fit$solution)) &&
    global_fit$status > 0
  
  if (!global_ok) {
    return(list(
      converged = FALSE,
      par_log = rep(NA_real_, 2),
      objective = NA_real_,
      method = "failed_global",
      global_status = NA_integer_,
      local_status = NA_integer_,
      trace = NULL
    ))
  }
  
  grad_local <- function(x) {
    numDeriv::grad(
      func = function(p) objective_composition(p, Data = Data),
      x = x,
      method = "Richardson"
    )
  }
  
  eval_local <- function(x) {
    val <- objective_composition(x, Data = Data)
    
    if (trace) {
      trace_env$par[[length(trace_env$par) + 1L]] <- x
      trace_env$obj <- c(trace_env$obj, val)
      trace_env$phase <- c(trace_env$phase, "Local")
    }
    
    val
  }
  
  local_fit <- try(
    nloptr::nloptr(
      x0 = global_fit$solution,
      eval_f = eval_local,
      eval_grad_f = grad_local,
      lb = lower_bounds,
      ub = upper_bounds,
      opts = list(
        algorithm = "NLOPT_LD_LBFGS",
        maxeval = LOCAL_MAXEVAL,
        xtol_rel = LOCAL_XTOL_REL,
        ftol_rel = LOCAL_FTOL_REL,
        print_level = 0
      )
    ),
    silent = TRUE
  )
  
  local_ok <- !inherits(local_fit, "try-error") &&
    is.list(local_fit) &&
    is.finite(local_fit$objective) &&
    all(is.finite(local_fit$solution)) &&
    local_fit$status > 0
  
  if (local_ok) {
    par_hat <- local_fit$solution
    objective <- local_fit$objective
    method <- "CRS2-LM + L-BFGS"
  } else {
    par_hat <- global_fit$solution
    objective <- global_fit$objective
    method <- "CRS2-LM only"
  }
  
  trace_df <- NULL
  
  if (trace && length(trace_env$obj) > 0) {
    trace_df <- data.frame(
      iteration = seq_along(trace_env$obj),
      L50 = exp(vapply(trace_env$par, `[`, numeric(1), 1)),
      SR = exp(vapply(trace_env$par, `[`, numeric(1), 2)),
      objective = trace_env$obj,
      phase = trace_env$phase
    )
  }
  
  list(
    converged = is.finite(objective) && all(is.finite(par_hat)),
    par_log = par_hat,
    objective = objective,
    method = method,
    global_status = global_fit$status,
    local_status = if (inherits(local_fit, "try-error")) NA_integer_ else local_fit$status,
    trace = trace_df
  )
}

# 7. FAST BOOTSTRAP REFIT---------------------------------------------------------

# Bootstrap replicates are perturbations around the fitted composition. The main
# estimate is used as the initial value for L-BFGS-B. If that local fit fails,
# the replicate falls back to the same global + local estimator used above.

fit_bootstrap_rep <- function(
    Data,
    par_start,
    lower_bounds,
    upper_bounds,
    seed
) {
  
  local <- try(
    optim(
      par = par_start,
      fn = objective_composition,
      Data = Data,
      method = "L-BFGS-B",
      lower = lower_bounds,
      upper = upper_bounds,
      control = list(
        maxit = BOOT_MAXIT,
        factr = BOOT_FACTR
      )
    ),
    silent = TRUE
  )
  
  local_ok <- !inherits(local, "try-error") &&
    is.finite(local$value) &&
    all(is.finite(local$par)) &&
    local$convergence == 0
  
  if (local_ok) {
    par_hat <- local$par
    obj <- local$value
    method <- "L-BFGS-B"
  } else {
    fallback <- fit_selectivity(
      Data = Data,
      par_start = par_start,
      lower_bounds = lower_bounds,
      upper_bounds = upper_bounds,
      seed = seed,
      trace = FALSE
    )
    
    if (!fallback$converged) return(NULL)
    
    par_hat <- fallback$par_log
    obj <- fallback$objective
    method <- "CRS2-LM + L-BFGS fallback"
  }
  
  bounds <- check_boundaries(par_hat, lower_bounds, upper_bounds)
  
  list(
    L50 = exp(par_hat[1]),
    SR = exp(par_hat[2]),
    objective = obj,
    at_bound = any(bounds),
    method = method
  )
}

bootstrap_selectivity <- function(
    Data,
    par_hat,
    lower_bounds,
    upper_bounds,
    B = B_BOOT,
    Neff_survey = NEFF_SURVEY,
    Neff_fishery = NEFF_FISHERY,
    seed = BASE_SEED
) {
  
  set.seed(seed)
  
  pi_survey <- normalize_comp(Data$SurveyAbundance)
  pi_fishery <- normalize_comp(Data$CatchAbundance)
  
  out <- data.frame(
    replicate = seq_len(B),
    L50 = NA_real_,
    SR = NA_real_,
    objective = NA_real_,
    at_bound = NA,
    method = NA_character_
  )
  
  for (b in seq_len(B)) {
    tmp_b <- Data
    
    tmp_b$SurveyAbundance <- as.numeric(
      rmultinom(1, size = Neff_survey, prob = pi_survey)
    )
    
    tmp_b$CatchAbundance <- as.numeric(
      rmultinom(1, size = Neff_fishery, prob = pi_fishery)
    )
    
    fit_b <- fit_bootstrap_rep(
      Data = tmp_b,
      par_start = par_hat,
      lower_bounds = lower_bounds,
      upper_bounds = upper_bounds,
      seed = seed + b
    )
    
    if (!is.null(fit_b)) {
      out$L50[b] <- fit_b$L50
      out$SR[b] <- fit_b$SR
      out$objective[b] <- fit_b$objective
      out$at_bound[b] <- fit_b$at_bound
      out$method[b] <- fit_b$method
    }
  }
  
  valid <- is.finite(out$L50) & is.finite(out$SR)
  draws <- out[valid, , drop = FALSE]
  
  if (nrow(draws) == 0) {
    return(list(
      draws = out,
      n_valid = 0L,
      convergence = 0,
      boundary_rate = NA_real_,
      L50_ci = c(NA_real_, NA_real_),
      SR_ci = c(NA_real_, NA_real_)
    ))
  }
  
  # Bootstrap SD on original scale
  L50_sd <- sd(draws$L50, na.rm = TRUE)
  SR_sd  <- sd(draws$SR,  na.rm = TRUE)
  
  # Bootstrap SD on log scale
  L50_log_sd <- sd(log(draws$L50), na.rm = TRUE)
  SR_log_sd  <- sd(log(draws$SR),  na.rm = TRUE)
  
  z_crit <- qnorm(1 - CI_ALPHA / 2)
  
  L50_hat <- exp(par_hat[1])
  SR_hat  <- exp(par_hat[2])
  
  # Log-normal approximation CI
  L50_ci_log <- exp(
    log(L50_hat) +
      c(-1, 1) * z_crit * L50_log_sd
  )
  
  SR_ci_log <- exp(
    log(SR_hat) +
      c(-1, 1) * z_crit * SR_log_sd
  )
  
  list(
    draws = out,
    
    n_valid = sum(valid),
    convergence = mean(valid),
    boundary_rate = mean(draws$at_bound, na.rm = TRUE),
    
    # Bootstrap SD
    L50_sd = L50_sd,
    SR_sd  = SR_sd,
    
    # Bootstrap SD on log scale
    L50_log_sd = L50_log_sd,
    SR_log_sd  = SR_log_sd,
    
    # Main CI
    L50_ci = L50_ci_log,
    SR_ci  = SR_ci_log,
    
    # Percentile CI for comparison
    L50_ci_percentile = as.numeric(
      quantile(draws$L50, probs = CI_PROBS, na.rm = TRUE)
    ),
    
    SR_ci_percentile = as.numeric(
      quantile(draws$SR, probs = CI_PROBS, na.rm = TRUE)
    )
  )
  
}

# 7b. PARAMETRIC-BOOTSTRAP GOODNESS OF FIT ------------------------------------
#
# Null model:
#   - the observed survey composition is used as the plug-in estimate of the
#     underlying stock length composition;
#   - expected fishery composition is generated from that stock composition and
#     the fitted logistic selectivity curve;
#   - both survey and fishery structures are resampled;
#   - L50 and SR are re-estimated in every bootstrap replicate;
#   - the refitted multinomial deviance is compared with the observed deviance.
#
# This tests whether the observed lack of fit is larger than expected from the
# fitted logistic model plus multinomial sampling variability. The p-value is
# conditional on Neff and is therefore diagnostic, not an automatic exclusion
# criterion.

gof_bootstrap_deviance <- function(
    Data,
    par_hat,
    lower_bounds,
    upper_bounds,
    B = B_GOF,
    Neff_survey = NEFF_SURVEY,
    Neff_fishery = NEFF_FISHERY,
    seed = BASE_SEED
) {
  
  if (B < 1) stop("B_GOF must be >= 1.")
  
  set.seed(seed)
  
  pi_survey <- normalize_comp(Data$SurveyAbundance)
  c_obs <- normalize_comp(Data$CatchAbundance)
  p_null <- expected_catch_comp(par_hat, Data)
  
  if (any(!is.finite(p_null))) {
    return(list(
      deviance_obs = NA_real_,
      p_value = NA_real_,
      mc_se = NA_real_,
      n_valid = 0L,
      convergence = 0,
      deviance_boot = rep(NA_real_, B)
    ))
  }
  
  D_obs <- multinomial_deviance(c_obs, p_null, Neff = Neff_fishery)
  D_boot <- rep(NA_real_, B)
  
  for (b in seq_len(B)) {
    tmp_b <- Data
    
    # Survey observation under the plug-in stock composition.
    tmp_b$SurveyAbundance <- as.numeric(
      rmultinom(1, size = Neff_survey, prob = pi_survey)
    )
    
    # Fishery observation generated under the fitted selectivity model.
    tmp_b$CatchAbundance <- as.numeric(
      rmultinom(1, size = Neff_fishery, prob = p_null)
    )
    
    fit_b <- fit_bootstrap_rep(
      Data = tmp_b,
      par_start = par_hat,
      lower_bounds = lower_bounds,
      upper_bounds = upper_bounds,
      seed = seed + b
    )
    
    if (is.null(fit_b)) next
    
    par_b <- log(c(fit_b$L50, fit_b$SR))
    p_b <- expected_catch_comp(par_b, tmp_b)
    
    if (any(!is.finite(p_b))) next
    
    c_b <- normalize_comp(tmp_b$CatchAbundance)
    D_boot[b] <- multinomial_deviance(c_b, p_b, Neff = Neff_fishery)
  }
  
  valid <- is.finite(D_boot)
  n_valid <- sum(valid)
  
  if (n_valid == 0) {
    return(list(
      deviance_obs = D_obs,
      p_value = NA_real_,
      mc_se = NA_real_,
      n_valid = 0L,
      convergence = 0,
      deviance_boot = D_boot
    ))
  }
  
  # Monte Carlo p-value with the +1 correction.
  p_gof <- (1 + sum(D_boot[valid] >= D_obs)) / (n_valid + 1)
  mc_se <- sqrt(p_gof * (1 - p_gof) / (n_valid + 1))
  
  list(
    deviance_obs = D_obs,
    p_value = p_gof,
    mc_se = mc_se,
    n_valid = n_valid,
    convergence = n_valid / B,
    deviance_boot = D_boot
  )
}


plot_comparison <- function(tmp) {
  tmp$Time <- as.numeric(sub("-.*", "", tmp$Temp_label)) +
    ifelse(grepl("-II$", tmp$Temp_label), 0.5, 0)
  tmp <- tmp[order(tmp$Time), ]
  # Colours
  col_v0 <- "#D55E00"
  col_v1 <- "#0072B2"
  # Layout: 2 rows x 2 columns
  layout(
    matrix(1:4, nrow = 2, byrow = TRUE),
    widths = c(2.1, 1),
    heights = c(1, 1)
  )
  
  par(
    mar = c(1.5, 3.5, 1.5, 0.5),
    mgp = c(2.3, 0.7, 0),
    tcl = -0.25,
    las = 1,
    family = "sans",
    cex = 0.9
  )
  
  plot(
    tmp$Time, tmp$L50.0,
    type = "o", col = col_v0,
    pch = 16, cex = 0.65, lwd = 1.5,
    ylim = range(c(tmp$L50.0, tmp$L50.1), na.rm = TRUE),
    xlab = "",
    ylab = expression(L[50]~"(cm)")
  )
  
  lines(
    tmp$Time, tmp$L50.1,
    type = "o", col = col_v1,
    pch = 1, cex = 0.65, lwd = 1.5
  )
  mtext("A", side = 3, adj = 0, font = 2, line = 0.3)
  legend(
    "topright",
    legend = c("reference", "estimated"),
    col = c(col_v0, col_v1),
    pch = c(16, 1),
    lty = 1, lwd = 1.5,
    bty = "n", cex = 0.85
  )
  
  hist(
    tmp$L50.1 - tmp$L50.0,
    breaks = 50,
    col = "#000000",
    border = "#000000",
    main = "",
    xlab = expression(Delta*L[50]~"(cm)"),
    ylab = ""
  )
  
  box()
 
  mtext("B", side = 3, adj = 0, font = 2, line = 0.3)
  
  plot(
    tmp$Time, tmp$SR.0,
    type = "o", col = col_v0,
    pch = 16, cex = 0.65, lwd = 1.5,
    ylim = range(c(tmp$SR.0, tmp$SR.1), na.rm = TRUE),
    xlab = "",
    ylab = expression(italic(SR)~"(cm)")
  )
  
  lines(
    tmp$Time, tmp$SR.1,
    type = "o", col = col_v1,
    pch = 1, cex = 0.65, lwd = 1.5
  )
  
  mtext("C", side = 3, adj = 0, font = 2, line = 0.3)
  
  hist(
    tmp$SR.1 - tmp$SR.0,
    breaks = 50,
    col = "#000000",
    border = "#000000",
    main = "",
    xlab = expression(Delta*italic(SR)~"(cm)"),
    ylab = ""
  )
  
  box()
 
  mtext("D", side = 3, adj = 0, font = 2, line = 0.3)
}
