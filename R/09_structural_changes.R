# ======================================================================
# 3.3. CAMBIOS ESTRUCTURALES Y REGIMENES DE SELECTIVIDAD
# ======================================================================
#
# ANALISIS DATA-DRIVEN, SIN BOOTSTRAP
#
# Se analizan dos formulaciones complementarias:
#
# A) CAMBIOS DE NIVEL
#
#       Y_t = mu_r + error
#
#    Detecta cambios persistentes en el nivel medio.
#
#
# B) CAMBIOS DE NIVEL + TENDENCIA
#
#       Y_t = alpha_r + beta_r * t + error
#
#    Detecta cambios estructurales que pueden involucrar
#    nivel, pendiente o ambos.
#
#
# En cada formulacion:
#
#       K = 0, 1, 2, ..., KMAX
#
# El numero de quiebres es seleccionado libremente mediante BIC.
#
# No se fijan:
#   - años de quiebre
#   - ventanas temporales
#   - regulaciones
#   - numero de quiebres
#
#
# La prueba supF evalua evidencia global de inestabilidad estructural.
#
# Los intervalos de confianza de los breakpoints se obtienen
# directamente de strucchange::confint().
#
# ======================================================================


rm(list = ls())

# 0. PAQUETES -----------------------------------------------------------------

library(readxl)
library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)
library(strucchange)
library(writexl)
if (!requireNamespace("ggh4x", quietly = TRUE)) {
  stop("Install required package first: ggh4x")
}


# 1. CONFIGURACION -----------------

FILE <- file.path("output", "07_S3_selectivity_estimates_diagnostics.xlsx")
SHEET <- "estimates_diagnostics"

# minimo de observaciones por segmento
MIN_SEG <- 8L

# numero maximo de breakpoints evaluado
KMAX <- 4L

OUTDIR <- "output/"

dir.create(
  OUTDIR,
  recursive = TRUE,
  showWarnings = FALSE
)


# 2. FUNCIONES AUXILIARES -----------------


# 2.1. Interpretar columna accepted

is_accepted <- function(x) {
  
  if (is.logical(x)) {
    return(!is.na(x) & x)
  }
  
  tolower(trimws(as.character(x))) %in%
    c(
      "true",
      "t",
      "1",
      "si",
      "sí",
      "yes",
      "y"
    )
}


# 2.2. Estructura VACIA de breakpoints
#
# CRITICO:
#
# Esto evita el error que aparecio con SR cuando K = 0.
# Aunque no haya breakpoints, la tabla conserva sus columnas.

empty_break_table <- function() {
  
  tibble(
    breakpoint = integer(),
    index = integer(),
    tau = double(),
    last_pre = character(),
    first_post = character(),
    ci_lower = double(),
    ci_estimate = double(),
    ci_upper = double(),
    delta_level = double(),
    delta_slope = double()
  )
}


# 2.3. Estructura VACIA de transiciones

empty_transition_table <- function() {
  
  tibble(
    breakpoint = integer(),
    tau = double(),
    delta_level = double(),
    delta_slope = double()
  )
}


# 2.4. Convertir indice de breakpoint a tiempo decimal
#
# Ejemplo:
#
# 2004-I  = 2004.25
# 2004-II = 2004.75
#
# breakpoint:
#
# tau = 2004.50

index_to_tau <- function(index, time) {
  
  if (length(index) == 0L || is.na(index) || !is.finite(index)) {
    return(NA_real_)
  }
  
  i <- as.integer(round(index))
  
  # evitar limites imposibles
  i <- max(1L, min(i, length(time) - 1L))
  
  mean(time[c(i, i + 1L)])
}


# 3. LEER DATOS -----------------

if (!file.exists(FILE)) {
  
  stop(
    paste(
      "No se encontro el archivo:",
      FILE
    )
  )
}


raw <- read_excel(
  FILE,
  sheet = SHEET
)


# verificar columnas necesarias

required_columns <- c(
  "Year",
  "Temp",
  "L50",
  "SR",
  "accepted"
)


missing_columns <- setdiff(
  required_columns,
  names(raw)
)


if (length(missing_columns) > 0L) {
  
  stop(
    paste(
      "Faltan columnas:",
      paste(
        missing_columns,
        collapse = ", "
      )
    )
  )
}


# 4. PREPARAR SERIE -----------------

dat <- raw %>%
  
  filter(
    is_accepted(accepted)
  ) %>%
  
  mutate(
    
    Temp = toupper(
      trimws(
        as.character(Temp)
      )
    ),
    
    time_decimal = case_when(
      
      Temp == "I" ~ Year + 0.25,
      
      Temp == "II" ~ Year + 0.75,
      
      TRUE ~ NA_real_
    ),
    
    period = paste0(
      Year,
      "-",
      Temp
    )
  ) %>%
  
  filter(
    is.finite(time_decimal),
    is.finite(L50),
    is.finite(SR)
  ) %>%
  
  arrange(
    time_decimal
  ) %>%
  
  mutate(
    obs_id = row_number()
  )


cat(
  "\n==================================================\n"
)

cat(
  "DATOS ANALITICOS\n"
)

cat(
  "==================================================\n"
)

cat(
  "N total =",
  nrow(dat),
  "\n"
)

print(
  table(dat$Temp)
)


# 5. EXTRAER TRAYECTORIA RSS/BIC-----------------

extract_bic_path <- function(bp_full) {
  
  tmp <- summary(bp_full)$RSS
  
  
  K <- suppressWarnings(
    as.integer(
      colnames(tmp)
    )
  )
  
  
  # respaldo por si cambia el formato de strucchange
  
  if (
    length(K) != ncol(tmp) ||
    any(is.na(K))
  ) {
    
    K <- seq_len(ncol(tmp)) - 1L
  }
  
  
  tibble(
    
    K = K,
    
    RSS = as.numeric(
      tmp["RSS", ]
    ),
    
    BIC = as.numeric(
      tmp["BIC", ]
    )
  ) %>%
    
    filter(
      is.finite(RSS),
      is.finite(BIC)
    ) %>%
    
    mutate(
      
      delta_BIC =
        BIC -
        min(BIC)
    )
}


# 6. CREAR SEGMENTOS -----------------

make_segments <- function(
    n,
    break_indices
) {
  
  bounds <- c(
    0L,
    break_indices,
    n
  )
  
  
  out <- vector(
    "list",
    length(bounds) - 1L
  )
  
  
  for (r in seq_len(length(bounds) - 1L)) {
    
    out[[r]] <- tibble(
      
      regime = r,
      
      i_start =
        bounds[r] + 1L,
      
      i_end =
        bounds[r + 1L]
    )
  }
  
  
  bind_rows(out)
}


# 7. PARAMETROS POR REGIMEN -----------------

fit_regime_parameters <- function(
    dd,
    break_indices,
    family
) {
  
  segments <- make_segments(
    nrow(dd),
    break_indices
  )
  
  
  result <- vector(
    "list",
    nrow(segments)
  )
  
  
  fitted_all <- rep(
    NA_real_,
    nrow(dd)
  )
  
  
  segment_id <- rep(
    NA_integer_,
    nrow(dd)
  )
  
  
  for (r in seq_len(nrow(segments))) {
    
    ii <- segments$i_start[r]:segments$i_end[r]
    
    tmp <- dd[ii, ]
    
    
    # MODELO DE CAMBIO DE NIVEL
    
    if (family == "level") {
      
      mu <- mean(
        tmp$y
      )
      
      
      fitted_all[ii] <- mu
      
      
      result[[r]] <- tibble(
        
        regime = r,
        
        first_period =
          tmp$period[1],
        
        last_period =
          tmp$period[nrow(tmp)],
        
        n =
          nrow(tmp),
        
        observed_mean =
          mean(tmp$y),
        
        observed_median =
          median(tmp$y),
        
        intercept =
          mu,
        
        slope =
          0
      )
    }
    
    
    # MODELO NIVEL + TENDENCIA
    
    if (family == "level_trend") {
      
      mod <- lm(
        y ~ time_c,
        data = tmp
      )
      
      
      fitted_all[ii] <- fitted(mod)
      
      
      result[[r]] <- tibble(
        
        regime = r,
        
        first_period =
          tmp$period[1],
        
        last_period =
          tmp$period[nrow(tmp)],
        
        n =
          nrow(tmp),
        
        observed_mean =
          mean(tmp$y),
        
        observed_median =
          median(tmp$y),
        
        intercept =
          unname(coef(mod)["(Intercept)"]),
        
        slope =
          unname(coef(mod)["time_c"])
      )
    }
    
    
    segment_id[ii] <- r
  }
  
  
  list(
    
    table =
      bind_rows(result),
    
    fitted =
      fitted_all,
    
    segment_id =
      segment_id
  )
}


# 8. MAGNITUD DE LAS TRANSICIONES -----------------

calculate_transitions <- function(
    regime_table,
    break_table,
    center_time,
    family
) {
  
  # si no hay breakpoints:
  # devolver tabla vacia CON columnas
  
  if (nrow(break_table) == 0L) {
    
    return(
      empty_transition_table()
    )
  }
  
  
  out <- vector(
    "list",
    nrow(break_table)
  )
  
  
  for (j in seq_len(nrow(break_table))) {
    
    pre <- regime_table[j, ]
    
    post <- regime_table[j + 1L, ]
    
    tau <- break_table$tau[j]
    
    tau_c <- tau - center_time
    
    
    # CAMBIO DE NIVEL
    
    if (family == "level") {
      
      delta_level <-
        post$observed_mean -
        pre$observed_mean
      
      delta_slope <- 0
    }
    
    
    # NIVEL + TENDENCIA
    #
    # Cambio de nivel:
    # diferencia entre ambas rectas evaluadas en tau.
    #
    # Cambio de pendiente:
    # beta_post - beta_pre
    
    if (family == "level_trend") {
      
      y_pre <-
        pre$intercept +
        pre$slope * tau_c
      
      
      y_post <-
        post$intercept +
        post$slope * tau_c
      
      
      delta_level <-
        y_post -
        y_pre
      
      
      delta_slope <-
        post$slope -
        pre$slope
    }
    
    
    out[[j]] <- tibble(
      
      breakpoint =
        j,
      
      tau =
        tau,
      
      delta_level =
        delta_level,
      
      delta_slope =
        delta_slope
    )
  }
  
  
  bind_rows(out)
}


# 9. EXTRAER IC95% DE LOS BREAKPOINTS -----------------

extract_break_ci <- function(
    bp_full,
    k_selected,
    time,
    family
) {
  
  if (k_selected == 0L) {
    
    return(
      tibble(
        breakpoint = integer(),
        ci_lower = double(),
        ci_estimate = double(),
        ci_upper = double()
      )
    )
  }
  
  
  ci_obj <- tryCatch(
    
    confint(
      bp_full,
      breaks = k_selected,
      level = 0.95,
      
      # para y ~ 1 no necesitamos asumir
      # regresores heterogeneos
      het.reg =
        family != "level",
      
      het.err =
        TRUE,
      
      sandwich =
        TRUE
    ),
    
    error = function(e) {
      
      message(
        "No fue posible calcular IC95%: ",
        conditionMessage(e)
      )
      
      NULL
    }
  )
  
  
  if (is.null(ci_obj)) {
    
    return(
      tibble(
        breakpoint =
          seq_len(k_selected),
        
        ci_lower =
          NA_real_,
        
        ci_estimate =
          NA_real_,
        
        ci_upper =
          NA_real_
      )
    )
  }
  
  
  ci_mat <- as.matrix(
    ci_obj$confint
  )
  
  
  if (
    nrow(ci_mat) != k_selected ||
    ncol(ci_mat) < 3L
  ) {
    
    return(
      tibble(
        breakpoint =
          seq_len(k_selected),
        
        ci_lower =
          NA_real_,
        
        ci_estimate =
          NA_real_,
        
        ci_upper =
          NA_real_
      )
    )
  }
  
  
  tibble(
    
    breakpoint =
      seq_len(k_selected),
    
    ci_lower =
      vapply(
        ci_mat[, 1],
        index_to_tau,
        numeric(1),
        time = time
      ),
    
    ci_estimate =
      vapply(
        ci_mat[, 2],
        index_to_tau,
        numeric(1),
        time = time
      ),
    
    ci_upper =
      vapply(
        ci_mat[, 3],
        index_to_tau,
        numeric(1),
        time = time
      )
  )
}


# 10. AJUSTAR UNA FAMILIA BAI-PERRON -----------------

fit_break_family <- function(
    data,
    variable,
    family = c(
      "level",
      "level_trend"
    ),
    minseg = 8L,
    kmax = 4L
) {
  
  family <- match.arg(
    family
  )
  
  
  # DATOS
  
  dd <- data %>%
    
    transmute(
      
      period = period,
      
      Year = Year,
      
      Temp = Temp,
      
      time_decimal = time_decimal,
      
      y = .data[[variable]]
    )
  
  
  center_time <- mean(
    dd$time_decimal
  )
  
  
  dd <- dd %>%
    
    mutate(
      time_c =
        time_decimal -
        center_time
    )
  
  
  n <- nrow(dd)
  
  
  # numero maximo factible de breakpoints
  
  kmax_possible <-
    floor(
      n / minseg
    ) - 1L
  
  
  kmax_use <-
    min(
      kmax,
      kmax_possible
    )
  
  
  if (kmax_use < 1L) {
    
    stop(
      "MIN_SEG es demasiado grande para esta serie."
    )
  }
  
  
  # FORMULA
  
  if (family == "level") {
    
    form <- y ~ 1
    
  } else {
    
    form <- y ~ time_c
  }
  
  
  # BAI-PERRON
  #
  # Busca GLOBALMENTE las particiones optimas.
  
  bp_full <- breakpoints(
    
    formula =
      form,
    
    data =
      dd,
    
    h =
      minseg,
    
    breaks =
      kmax_use
  )
  
  
  # RSS + BIC
  
  bic_table <- extract_bic_path(
    bp_full
  )
  
  
  k_selected <-
    bic_table$K[
      which.min(
        bic_table$BIC
      )
    ]
  
  
  # TEST GLOBAL supF
  #
  # H0: estabilidad
  # H1: cambio estructural desconocido
  
  h_fraction <-
    minseg / n
  
  
  supF_result <- tryCatch(
    
    {
      
      fs <- Fstats(
        
        formula =
          form,
        
        data =
          dd,
        
        from =
          h_fraction,
        
        to =
          1 - h_fraction
      )
      
      
      st <- sctest(
        fs,
        type = "supF"
      )
      
      
      tibble(
        
        statistic =
          unname(
            st$statistic
          ),
        
        p_value =
          unname(
            st$p.value
          )
      )
    },
    
    error = function(e) {
      
      message(
        "supF no pudo calcularse: ",
        conditionMessage(e)
      )
      
      
      tibble(
        
        statistic =
          NA_real_,
        
        p_value =
          NA_real_
      )
    }
  )
  
  
  # CASO K = 0
  #
  # ESTE BLOQUE SOLUCIONA EL ERROR DE SR
  
  if (k_selected == 0L) {
    
    regime_fit <-
      fit_regime_parameters(
        
        dd =
          dd,
        
        break_indices =
          integer(0),
        
        family =
          family
      )
    
    
    return(
      
      list(
        
        variable =
          variable,
        
        family =
          family,
        
        center_time =
          center_time,
        
        data =
          dd,
        
        bp_full =
          bp_full,
        
        bp_selected =
          NULL,
        
        bic =
          bic_table,
        
        K =
          0L,
        
        breaks =
          empty_break_table(),
        
        regimes =
          regime_fit$table,
        
        transitions =
          empty_transition_table(),
        
        fitted =
          regime_fit$fitted,
        
        segment_id =
          regime_fit$segment_id,
        
        supF =
          supF_result
      )
    )
  }
  
  
  # MODELO BIC SELECCIONADO
  
  bp_selected <- breakpoints(
    bp_full,
    breaks = k_selected
  )
  
  
  break_indices <-
    as.integer(
      bp_selected$breakpoints
    )
  
  
  break_indices <-
    break_indices[
      is.finite(
        break_indices
      )
    ]
  
  
  # BREAKPOINTS
  
  breaks_table <- tibble(
    
    breakpoint =
      seq_along(
        break_indices
      ),
    
    index =
      break_indices,
    
    tau =
      vapply(
        break_indices,
        index_to_tau,
        numeric(1),
        time = dd$time_decimal
      ),
    
    last_pre =
      dd$period[
        break_indices
      ],
    
    first_post =
      dd$period[
        break_indices + 1L
      ]
  )
  
  
  # IC95% BAI-PERRON
  
  ci_table <-
    extract_break_ci(
      
      bp_full =
        bp_full,
      
      k_selected =
        k_selected,
      
      time =
        dd$time_decimal,
      
      family =
        family
    )
  
  
  breaks_table <-
    breaks_table %>%
    
    left_join(
      ci_table,
      by = "breakpoint"
    )
  
  
  # Si por alguna razon la estimacion central del IC falla,
  # usamos tau estimado directamente por breakpoints.
  
  breaks_table <-
    breaks_table %>%
    
    mutate(
      
      ci_estimate =
        ifelse(
          is.na(ci_estimate),
          tau,
          ci_estimate
        )
    )
  
  
  # REGIMENES
  
  regime_fit <-
    fit_regime_parameters(
      
      dd =
        dd,
      
      break_indices =
        break_indices,
      
      family =
        family
    )
  
  
  # CAMBIOS ENTRE REGIMENES
  
  transitions <-
    calculate_transitions(
      
      regime_table =
        regime_fit$table,
      
      break_table =
        breaks_table,
      
      center_time =
        center_time,
      
      family =
        family
    )
  
  
  breaks_table <-
    breaks_table %>%
    
    left_join(
      transitions,
      by =
        c(
          "breakpoint",
          "tau"
        )
    )
  
  
  list(
    
    variable =
      variable,
    
    family =
      family,
    
    center_time =
      center_time,
    
    data =
      dd,
    
    bp_full =
      bp_full,
    
    bp_selected =
      bp_selected,
    
    bic =
      bic_table,
    
    K =
      k_selected,
    
    breaks =
      breaks_table,
    
    regimes =
      regime_fit$table,
    
    transitions =
      transitions,
    
    fitted =
      regime_fit$fitted,
    
    segment_id =
      regime_fit$segment_id,
    
    supF =
      supF_result
  )
}


# 11. ANALISIS COMPLETO DE UN PARAMETRO-----------------

analyze_parameter <- function(
    data,
    variable,
    minseg = 8L,
    kmax = 4L
) {
  
  cat(
    "\n\n====================================================\n"
  )
  
  cat(
    "PARAMETRO:",
    variable,
    "\n"
  )
  
  cat(
    "====================================================\n"
  )
  
  
  # MODELO A
  # CAMBIOS DE NIVEL
  
  level <-
    fit_break_family(
      
      data =
        data,
      
      variable =
        variable,
      
      family =
        "level",
      
      minseg =
        minseg,
      
      kmax =
        kmax
    )
  
  
  # MODELO B
  # NIVEL + TENDENCIA
  
  level_trend <-
    fit_break_family(
      
      data =
        data,
      
      variable =
        variable,
      
      family =
        "level_trend",
      
      minseg =
        minseg,
      
      kmax =
        kmax
    )
  
  
  # MOSTRAR MODELO A
  
  cat(
    "\n-------------------------------------------\n"
  )
  
  cat(
    "MODELO A: CAMBIOS DE NIVEL\n"
  )
  
  cat(
    "-------------------------------------------\n"
  )
  
  
  print(
    level$bic
  )
  
  
  cat(
    "\nK seleccionado por BIC =",
    level$K,
    "\n"
  )
  
  
  cat(
    "supF =",
    level$supF$statistic,
    "\n"
  )
  
  
  cat(
    "supF p =",
    level$supF$p_value,
    "\n\n"
  )
  
  
  print(
    level$breaks
  )
  
  
  # MOSTRAR MODELO B
  
  cat(
    "\n-------------------------------------------\n"
  )
  
  cat(
    "MODELO B: NIVEL + TENDENCIA\n"
  )
  
  cat(
    "-------------------------------------------\n"
  )
  
  
  print(
    level_trend$bic
  )
  
  
  cat(
    "\nK seleccionado por BIC =",
    level_trend$K,
    "\n"
  )
  
  
  cat(
    "supF =",
    level_trend$supF$statistic,
    "\n"
  )
  
  
  cat(
    "supF p =",
    level_trend$supF$p_value,
    "\n\n"
  )
  
  
  print(
    level_trend$breaks
  )
  
  
  # SEÑALES ESTRUCTURALES
  #
  # IMPORTANTE:
  #
  # Si un modelo tiene K = 0, su tabla tiene 0 filas,
  # PERO conserva todas las columnas.
  #
  # Por eso bind_rows/select ya NO genera error.
  
  signals <-
    bind_rows(
      
      level$breaks %>%
        
        mutate(
          
          model =
            "level",
          
          K_selected =
            level$K,
          
          global_supF =
            level$supF$statistic,
          
          global_supF_p =
            level$supF$p_value
        ),
      
      
      level_trend$breaks %>%
        
        mutate(
          
          model =
            "level_trend",
          
          K_selected =
            level_trend$K,
          
          global_supF =
            level_trend$supF$statistic,
          
          global_supF_p =
            level_trend$supF$p_value
        )
    ) %>%
    
    select(
      
      model,
      
      K_selected,
      
      breakpoint,
      
      index,
      
      tau,
      
      last_pre,
      
      first_post,
      
      ci_lower,
      
      ci_estimate,
      
      ci_upper,
      
      delta_level,
      
      delta_slope,
      
      global_supF,
      
      global_supF_p
    ) %>%
    
    arrange(
      tau,
      model
    )
  
  
  cat(
    "\n===========================================\n"
  )
  
  cat(
    "SEÑALES ESTRUCTURALES DATA-DRIVEN\n"
  )
  
  cat(
    "===========================================\n\n"
  )
  
  
  if (nrow(signals) == 0L) {
    
    cat(
      "No se identificaron breakpoints por BIC.\n"
    )
    
  } else {
    
    print(
      signals
    )
  }
  
  
  list(
    
    variable =
      variable,
    
    level =
      level,
    
    level_trend =
      level_trend,
    
    signals =
      signals
  )
}


# 12. ANALISIS L50-----------------

res_L50 <-
  analyze_parameter(
    
    data =
      dat,
    
    variable =
      "L50",
    
    minseg =
      MIN_SEG,
    
    kmax =
      KMAX
  )


# 13. ANALISIS SR -----------------
#
# AHORA K = 0 ES MANEJADO CORRECTAMENTE

res_SR <-
  analyze_parameter(
    
    data =
      dat,
    
    variable =
      "SR",
    
    minseg =
      MIN_SEG,
    
    kmax =
      KMAX
  )


# 14. RESULTADOS PRINCIPALES -----------------


# L50

res_L50$level$bic

res_L50$level$K

res_L50$level$breaks

res_L50$level$regimes

res_L50$level$supF


res_L50$level_trend$bic

res_L50$level_trend$K

res_L50$level_trend$breaks

res_L50$level_trend$regimes

res_L50$level_trend$supF


res_L50$signals

# SR

res_SR$level$bic

res_SR$level$K

res_SR$level$breaks

res_SR$level$regimes

res_SR$level$supF


res_SR$level_trend$bic

res_SR$level_trend$K

res_SR$level_trend$breaks

res_SR$level_trend$regimes

res_SR$level_trend$supF


res_SR$signals


#### paper ---------

# ======================================================================
# 16. FIGURA Y TABLA PRINCIPAL
#     CAMBIOS ESTRUCTURALES DE L50 Y SR
#
# Requiere que ya existan:
#   dat
#   res_L50
#   res_SR
#   OUTDIR
#
# Figura:
#   filas    = L50 / SR
#   columnas = cambio de nivel / nivel + tendencia
#
# Elementos:
#   puntos           = observaciones
#   forma            = temporada I / II
#   linea negra      = modelo segmentado seleccionado por BIC
#   linea vertical   = breakpoint estimado
#   banda gris       = IC95% del breakpoint
#   anotacion        = K, DeltaBIC0 y p(supF)
#
# Tabla:
#   K
#   breakpoint
#   IC95%
#   BIC
#   DeltaBIC0
#   supF
#   p
#   cambio de nivel
#   cambio de pendiente
# ======================================================================


# ======================================================================
# 16.1. FUNCIONES AUXILIARES
# ======================================================================


# ----------------------------------------------------------------------
# Formatear valores p
# ----------------------------------------------------------------------

format_p <- function(p) {
  
  ifelse(
    is.na(p),
    "NA",
    ifelse(
      p < 0.001,
      "<0.001",
      sprintf("%.3f", p)
    )
  )
}


# ----------------------------------------------------------------------
# Extraer Delta BIC respecto a K = 0
#
# DeltaBIC0 = BIC(K = 0) - BIC(modelo seleccionado)
#
# Valores positivos:
# el modelo segmentado presenta menor BIC que el modelo estable.
# ----------------------------------------------------------------------

get_delta_bic0 <- function(result) {
  
  bic0 <-
    result$bic %>%
    filter(K == 0) %>%
    pull(BIC)
  
  bic_selected <-
    result$bic %>%
    filter(K == result$K) %>%
    pull(BIC)
  
  if (
    length(bic0) == 0L ||
    length(bic_selected) == 0L
  ) {
    
    return(NA_real_)
  }
  
  bic0[1] - bic_selected[1]
}


# ----------------------------------------------------------------------
# Extraer BIC de K = 0
# ----------------------------------------------------------------------

get_bic0 <- function(result) {
  
  tmp <-
    result$bic %>%
    filter(K == 0) %>%
    pull(BIC)
  
  if (length(tmp) == 0L) {
    
    return(NA_real_)
  }
  
  tmp[1]
}


# ----------------------------------------------------------------------
# Extraer BIC seleccionado
# ----------------------------------------------------------------------

get_bic_selected <- function(result) {
  
  tmp <-
    result$bic %>%
    filter(K == result$K) %>%
    pull(BIC)
  
  if (length(tmp) == 0L) {
    
    return(NA_real_)
  }
  
  tmp[1]
}

# ======================================================================
# 16.2. PREPARAR DATOS PARA FIGURA
# ======================================================================


make_panel_data <- function(
    data,
    result,
    variable,
    parameter
) {
  
  # ----------------------------------------------------------
  # Modelo A: cambios de nivel
  # ----------------------------------------------------------
  
  level_df <-
    data %>%
    
    transmute(
      
      time_decimal =
        time_decimal,
      
      Temp =
        Temp,
      
      response =
        .data[[variable]],
      
      fitted =
        result$level$fitted,
      
      segment =
        result$level$segment_id,
      
      parameter =
        parameter,
      
      model =
        "Cambio de nivel"
    )
  
  
  # ----------------------------------------------------------
  # Modelo B: nivel + tendencia
  # ----------------------------------------------------------
  
  trend_df <-
    data %>%
    
    transmute(
      
      time_decimal =
        time_decimal,
      
      Temp =
        Temp,
      
      response =
        .data[[variable]],
      
      fitted =
        result$level_trend$fitted,
      
      segment =
        result$level_trend$segment_id,
      
      parameter =
        parameter,
      
      model =
        "Cambio de nivel + tendencia"
    )
  
  
  bind_rows(
    level_df,
    trend_df
  )
}


plot_data <-
  bind_rows(
    
    make_panel_data(
      data = dat,
      result = res_L50,
      variable = "L50",
      parameter = "L50"
    ),
    
    make_panel_data(
      data = dat,
      result = res_SR,
      variable = "SR",
      parameter = "SR"
    )
  )

# ======================================================================
# 16.3. BREAKPOINTS PARA FIGURA
# ======================================================================


make_break_data <- function(
    result,
    parameter
) {
  
  level_breaks <-
    result$level$breaks %>%
    
    transmute(
      
      parameter =
        parameter,
      
      model =
        "Cambio de nivel",
      
      breakpoint =
        breakpoint,
      
      tau =
        tau,
      
      ci_lower =
        ci_lower,
      
      ci_upper =
        ci_upper,
      
      last_pre =
        last_pre,
      
      first_post =
        first_post
    )
  
  
  trend_breaks <-
    result$level_trend$breaks %>%
    
    transmute(
      
      parameter =
        parameter,
      
      model =
        "Cambio de nivel + tendencia",
      
      breakpoint =
        breakpoint,
      
      tau =
        tau,
      
      ci_lower =
        ci_lower,
      
      ci_upper =
        ci_upper,
      
      last_pre =
        last_pre,
      
      first_post =
        first_post
    )
  
  
  bind_rows(
    level_breaks,
    trend_breaks
  )
}


break_data <-
  bind_rows(
    
    make_break_data(
      res_L50,
      "L50"
    ),
    
    make_break_data(
      res_SR,
      "SR"
    )
  )


# ----------------------------------------------------------
# Solo IC válidos para sombreado
# ----------------------------------------------------------

break_rect <-
  break_data %>%
  
  filter(
    is.finite(ci_lower),
    is.finite(ci_upper)
  )

# Preserve both the statistical and displayed intervals for QC.
break_intervals_qc <- break_data %>%
  left_join(
    break_rect %>%
      select(parameter, model, breakpoint,
             plot_lower = ci_lower, plot_upper = ci_upper),
    by = c("parameter", "model", "breakpoint")
  ) %>%
  mutate(interval_source = case_when(
    !is.finite(plot_lower) | !is.finite(plot_upper) ~ "Not plotted",
    abs(plot_lower - ci_lower) > 1e-8 |
      abs(plot_upper - ci_upper) > 1e-8 ~ "Manual graphical reference",
    TRUE ~ "Statistical 95% CI"
  ))


# ======================================================================
# 16.4. RESUMEN DE CADA MODELO PARA ANOTACIONES
# ======================================================================


make_model_summary <- function(
    result,
    parameter,
    model
) {
  
  tibble(
    
    parameter =
      parameter,
    
    model =
      model,
    
    K =
      result$K,
    
    BIC0 =
      get_bic0(result),
    
    BIC_selected =
      get_bic_selected(result),
    
    delta_BIC0 =
      get_delta_bic0(result),
    
    supF =
      result$supF$statistic,
    
    supF_p =
      result$supF$p_value
  )
}


panel_summary <-
  bind_rows(
    
    make_model_summary(
      res_L50$level,
      "L50",
      "Cambio de nivel"
    ),
    
    make_model_summary(
      res_L50$level_trend,
      "L50",
      "Cambio de nivel + tendencia"
    ),
    
    make_model_summary(
      res_SR$level,
      "SR",
      "Cambio de nivel"
    ),
    
    make_model_summary(
      res_SR$level_trend,
      "SR",
      "Cambio de nivel + tendencia"
    )
  ) %>%
  
  left_join(
    break_data %>%
      group_by(parameter, model) %>%
      summarise(
        tau_label = paste(
          sprintf("%.1f", tau),
          collapse = ", "
        ),
        .groups = "drop"
      ),
    by = c("parameter", "model")
  ) %>%
  mutate(
    label = if_else(
      K > 0 & !is.na(tau_label),
      paste0(
        "supF: p = ", format_p(supF_p),
        "\n\u03C4 = ", tau_label
      ),
      paste0(
        "supF: p = ", format_p(supF_p)
      )
    )
  )



# ======================================================================
# 16.5. POSICIÓN DE ANOTACIONES
# ======================================================================


panel_positions <-
  plot_data %>%
  
  group_by(
    parameter,
    model
  ) %>%
  
  summarise(
    
    x_pos =
      min(time_decimal) +
      0.30,
    
    y_max =
      max(response, na.rm = TRUE),
    
    y_min =
      min(response, na.rm = TRUE),
    
    .groups =
      "drop"
  ) %>%
  
  mutate(
    
    y_pos =
      y_max +
      0.06 *
      (y_max - y_min)
  )


panel_summary <-
  panel_summary %>%
  
  left_join(
    panel_positions,
    by =
      c(
        "parameter",
        "model"
      )
  )

# ======================================================================
# 16.6. ORDEN DE FACETAS
# ======================================================================


parameter_levels <-
  c(
    "L50",
    "SR"
  )


model_levels <-
  c(
    "Cambio de nivel",
    "Cambio de nivel + tendencia"
  )

plot_data$model

plot_data <-
  plot_data %>%
  
  mutate(
    
    parameter =
      factor(
        parameter,
        levels =
          parameter_levels
      ),
    
    model =
      factor(
        model,
        levels =
          model_levels
      )
  )


break_data <-
  break_data %>%
  
  mutate(
    
    parameter =
      factor(
        parameter,
        levels =
          parameter_levels
      ),
    
    model =
      factor(
        model,
        levels =
          model_levels
      )
  )


break_rect <-
  break_rect %>%
  
  mutate(
    
    parameter =
      factor(
        parameter,
        levels =
          parameter_levels
      ),
    
    model =
      factor(
        model,
        levels =
          model_levels
      )
  )


panel_summary <-
  panel_summary %>%
  
  mutate(
    
    parameter =
      factor(
        parameter,
        levels =
          parameter_levels
      ),
    
    model =
      factor(
        model,
        levels =
          model_levels
      )
  )



# ======================================================================
# 17. FIGURA PRINCIPAL
# ======================================================================
panel_tags <- tibble(
  parameter = factor(
    c("L50", "L50", "SR", "SR"),
    levels = parameter_levels
  ),
  model = factor(
    c(
      "Cambio de nivel",
      "Cambio de nivel + tendencia",
      "Cambio de nivel",
      "Cambio de nivel + tendencia"
    ),
    levels = model_levels
  ),
  tag = c("A", "B", "C", "D")
)

model_cols <- c(
  "Cambio de nivel" = "#0072B2",
  "Cambio de nivel + tendencia" = "#D55E00"
)

p_structural <-
  ggplot(
    plot_data,
    aes(
      x = time_decimal,
      y = response
    )
  ) +
  
  
  # ----------------------------------------------------------
# IC95% DEL BREAKPOINT
# ----------------------------------------------------------

geom_rect(
  data = break_rect,
  aes(
    xmin = ci_lower,
    xmax = ci_upper,
    ymin = -Inf,
    ymax = Inf,
    colour = model,
    fill = after_scale(colour)
  ),
  inherit.aes = FALSE,
  linewidth = 0,
  alpha = 0.15,
  show.legend = FALSE
) +
  
  # ----------------------------------------------------------
# OBSERVACIONES
# ----------------------------------------------------------
geom_point(
  aes(fill = Temp),
  shape = 22,
  size = 1.7,
  stroke = 0.65
) +
  
  # ----------------------------------------------------------
# AJUSTES BAI-PERRON SELECCIONADOS
# ----------------------------------------------------------

geom_line(
  aes(
    y = fitted,
    colour = model,
    group = interaction(parameter, model, segment)
  ),
  linewidth = 1.15,
  show.legend = FALSE
) +
  
  # ----------------------------------------------------------
# BREAKPOINT CENTRAL
# ----------------------------------------------------------

geom_vline(
  data = break_data,
  aes(
    xintercept = tau,
    colour = model
  ),
  inherit.aes = FALSE,
  linetype = "dashed",
  linewidth = 0.65,
  show.legend = FALSE
) +
  
  geom_text(
    data = panel_tags,
    aes(
      x = -Inf,
      y = Inf,
      label = tag
    ),
    inherit.aes = FALSE,
    hjust = 1.55,
    vjust = -0.55,
    fontface = "bold",
    size = 4.0
  ) +
  # ----------------------------------------------------------
# ANOTACIONES ESTADÍSTICAS
# ----------------------------------------------------------

geom_text(
  data = panel_summary,
  aes(
    x = Inf,
    y = Inf,
    label = label
  ),
  inherit.aes = FALSE,
  hjust = 1.12,
  vjust = 1.25,
  size = 3.2,
  lineheight = 1.1,
  colour = "black"
) +
  
  # ----------------------------------------------------------
# FACETAS
# ----------------------------------------------------------

facet_grid(
  
  rows = vars(parameter),
  cols = vars(model),
  
  scales = "free_y",
  
  axes = "all_x",
  axis.labels = "all_x",
  
  labeller =
    labeller(
      parameter = c(
        "L50" = "L\u2085\u2080 (cm)",
        "SR"  = "SR (cm)"
      )
    )
) +
  
  ggh4x::facetted_pos_scales(
    
    y = list(
      
      parameter == "L50" ~
        scale_y_continuous(
          limits = c(8, 16)
        ),
      
      parameter == "SR" ~
        scale_y_continuous(
          limits = c(0, 1.5)
        )
      
    )
  ) +
  
  # ----------------------------------------------------------
# EJE X
# ----------------------------------------------------------

scale_x_continuous(
  
  breaks =
    seq(
      1995,
      max(2025, ceiling(max(dat$time_decimal))),
      by = 5
    ),
  
  limits =
    c(
      1995.0,
      max(2025, ceiling(max(dat$time_decimal)))
    ),
  
  expand =
    expansion(
      mult =
        c(
          0.01,
          0.01
        )
    )
) +
  
  
  # ----------------------------------------------------------
# TEMPORADAS
#
# Círculo sólido = I
# Círculo abierto = II
#
# Esto funciona bien incluso en blanco y negro.
# ----------------------------------------------------------
scale_colour_manual(
  values = model_cols,
  guide = "none"
) +
  
scale_fill_manual(
  
  values =
    c(
      "I" = "white",
      "II" = "black"
    ),
  
  labels =
    c(
      "I" = "I Temporada",
      "II" = "II Temporada"
    )
) +
  
  
  # ----------------------------------------------------------
# ETIQUETAS
# ----------------------------------------------------------

labs(
  
  x =
    NULL,
  
  y =
    NULL,
  
  fill =
    NULL
) +
  
  
  # ----------------------------------------------------------
# TEMA
# ----------------------------------------------------------

theme_bw(
  base_size = 12
) +
  coord_cartesian(
    clip = "off"
  ) +
  
  theme(
    
    panel.grid.minor =
      element_blank(),
    
    panel.grid.major.x =
      element_blank(),
    
    panel.grid.major.y =
      element_line(
        linewidth = 0.25,
        colour = "grey90"
      ),
    
    strip.background = element_rect(
      fill = "grey85",
      colour = "grey30",
      linewidth = 0.5
    ),
    
    strip.text =
      element_text(
        size = 10.5
      ),
    
    strip.placement =
      "outside",
    
    axis.text =
      element_text(
        colour = "black"
      ),
    
    
    legend.position =
      "bottom",
    
    
    panel.spacing =
      unit(
        1.5,
        "lines"
      ),
    
    plot.margin =
      margin(
        10,
        10,
        10,
        20
      )
  )


print(
  p_structural
)

# ======================================================================
# 17.1. EXPORTAR FIGURA
# ======================================================================


# PNG de revisión

ggsave(
  
  filename = 
    file.path(OUTDIR, "09_Figure3_structural_changes.png"),
  
  
  plot =
    p_structural,
  
  width =
    20,
  
  height =
    15,
  
  units =
    "cm",
  
  dpi =
    600,
  
  bg =
    "white"
)

# ======================================================================
# 18. TABLA PRINCIPAL DE CAMBIOS ESTRUCTURALES
# ======================================================================


make_structural_table <- function(
    result,
    parameter,
    model_label
) {
  
  K <-
    result$K
  
  
  bic0 <-
    get_bic0(
      result
    )
  
  
  bic_selected <-
    get_bic_selected(
      result
    )
  
  
  delta_bic0 <-
    get_delta_bic0(
      result
    )
  
  
  supF <-
    result$supF$statistic
  
  
  supF_p <-
    result$supF$p_value
  
  
  # ----------------------------------------------------------
  # Determinar evidencia estructural según tu método:
  #
  # 1. K > 0 seleccionado por BIC
  # 2. supF p < 0.05
  # ----------------------------------------------------------
  
  structural_signal <-
    
    if (
      is.na(supF_p)
    ) {
      
      "No evaluable"
      
    } else if (
      K > 0L &&
      supF_p < 0.05
    ) {
      
      "Sí"
      
    } else {
      
      "No"
    }
  
  
  # ----------------------------------------------------------
  # CASO K = 0
  # ----------------------------------------------------------
  
  if (
    K == 0L ||
    nrow(result$breaks) == 0L
  ) {
    
    return(
      
      tibble(
        
        Parametro =
          parameter,
        
        Modelo =
          model_label,
        
        K =
          K,
        
        Breakpoint =
          NA_integer_,
        
        Transicion =
          NA_character_,
        
        tau =
          NA_real_,
        
        IC95_inf =
          NA_real_,
        
        IC95_sup =
          NA_real_,
        
        BIC_K0 =
          bic0,
        
        BIC_seleccionado =
          bic_selected,
        
        Delta_BIC0 =
          delta_bic0,
        
        supF =
          supF,
        
        p_supF =
          supF_p,
        
        Delta_nivel =
          NA_real_,
        
        Delta_pendiente =
          NA_real_,
        
        Senal_estructural =
          structural_signal
      )
    )
  }
  
  
  # ----------------------------------------------------------
  # CASO K > 0
  # ----------------------------------------------------------
  
  result$breaks %>%
    
    transmute(
      
      Parametro =
        parameter,
      
      Modelo =
        model_label,
      
      K =
        K,
      
      Breakpoint =
        breakpoint,
      
      Transicion =
        paste0(
          last_pre,
          " \u2192 ",
          first_post
        ),
      
      tau =
        tau,
      
      IC95_inf =
        ci_lower,
      
      IC95_sup =
        ci_upper,
      
      BIC_K0 =
        bic0,
      
      BIC_seleccionado =
        bic_selected,
      
      Delta_BIC0 =
        delta_bic0,
      
      supF =
        supF,
      
      p_supF =
        supF_p,
      
      Delta_nivel =
        delta_level,
      
      Delta_pendiente =
        if (
          result$family ==
          "level"
        ) {
          
          NA_real_
          
        } else {
          
          delta_slope
        },
      
      Senal_estructural =
        structural_signal
    )
}

# ======================================================================
# 18.1. CONSTRUIR TABLA
# ======================================================================


table_structural <-
  bind_rows(
    
    make_structural_table(
      res_L50$level,
      parameter =
        "L50",
      model_label =
        "Cambio de nivel"
    ),
    
    make_structural_table(
      res_L50$level_trend,
      parameter =
        "L50",
      model_label =
        "Cambio de nivel + tendencia"
    ),
    
    make_structural_table(
      res_SR$level,
      parameter =
        "SR",
      model_label =
        "Cambio de nivel"
    ),
    
    make_structural_table(
      res_SR$level_trend,
      parameter =
        "SR",
      model_label =
        "Cambio nivel + tendencia"
    )
  )


print(
  table_structural,
  n = Inf
)

# ======================================================================
# 19. TABLA FORMATEADA PARA MANUSCRITO
# ======================================================================

table_structural_print <-
  table_structural %>%
  
  mutate(
    
    `IC95% breakpoint` =
      ifelse(
        is.na(IC95_inf),
        "—",
        sprintf(
          "%.2f–%.2f",
          IC95_inf,
          IC95_sup
        )
      ),
    
    
    `Breakpoint` =
      ifelse(
        is.na(Transicion),
        "—",
        Transicion
      ),
    
    
    `τ` =
      ifelse(
        is.na(tau),
        "—",
        sprintf(
          "%.2f",
          tau
        )
      ),
    
    
    `BIC K=0` =
      ifelse(
        is.na(BIC_K0),
        "—",
        sprintf(
          "%.2f",
          BIC_K0
        )
      ),
    
    
    `BIC seleccionado` =
      ifelse(
        is.na(BIC_seleccionado),
        "—",
        sprintf(
          "%.2f",
          BIC_seleccionado
        )
      ),
    
    
    `ΔBIC₀` =
      ifelse(
        is.na(Delta_BIC0),
        "—",
        sprintf(
          "%.2f",
          Delta_BIC0
        )
      ),
    
    
    `supF` =
      ifelse(
        is.na(supF),
        "—",
        sprintf(
          "%.2f",
          supF
        )
      ),
    
    
    `p` =
      format_p(
        p_supF
      ),
    
    
    `Δ nivel` =
      ifelse(
        is.na(Delta_nivel),
        "—",
        sprintf(
          "%.3f",
          Delta_nivel
        )
      ),
    
    
    `Δ pendiente` =
      ifelse(
        is.na(Delta_pendiente),
        "—",
        sprintf(
          "%.4f",
          Delta_pendiente
        )
      )
  ) %>%
  
  select(
    
    Parámetro =
      Parametro,
    
    Modelo,
    
    K,
    
    Breakpoint,
    
    `τ`,
    
    `IC95% breakpoint`,
    
    `BIC K=0`,
    
    `BIC seleccionado`,
    
    `ΔBIC₀`,
    
    supF,
    
    p,
    
    `Δ nivel`,
    
    `Δ pendiente`,
    
    `Señal estructural` =
      Senal_estructural
  )


print(
  table_structural_print,
  n = Inf,
  width = Inf
)

write.csv(
  
  table_structural_print,
  
  file.path(
    OUTDIR,
    "09_S6_structural_changes.csv"
  ),
  
  row.names =
    FALSE
)

# -------------------------------------------------------------------------

# ======================================================================
# TABLA S7 (MANUSCRITO)
# SENSIBILIDAD DE BAI-PERRON AL MINIMO DE OBSERVACIONES POR SEGMENTO
# ======================================================================

H_SENS <- c(6L, 7L, 8L, 9L, 10L)

run_minseg_sensitivity <- function(
    data,
    variable,
    h_values = H_SENS,
    kmax = KMAX
) {
  
  out <- list()
  counter <- 1L
  
  for (h in h_values) {
    
    for (fam in c("level", "level_trend")) {
      
      tmp <- fit_break_family(
        data = data,
        variable = variable,
        family = fam,
        minseg = h,
        kmax = kmax
      )
      
      # BIC K = 0
      bic0 <- tmp$bic %>%
        filter(K == 0) %>%
        pull(BIC)
      
      if (length(bic0) == 0) {
        bic0 <- NA_real_
      }
      
      # BIC del modelo seleccionado
      bic_selected <- tmp$bic %>%
        filter(K == tmp$K) %>%
        pull(BIC)
      
      if (length(bic_selected) == 0) {
        bic_selected <- NA_real_
      }
      
      delta_bic0 <- bic0[1] - bic_selected[1]
      
      # Punto(s) de quiebre
      breaks_txt <- if (nrow(tmp$breaks) == 0L) {
        
        "—"
        
      } else {
        
        paste(
          sprintf("%.2f", tmp$breaks$tau),
          collapse = "; "
        )
      }
      
      # IC95% de los quiebres
      ci_txt <- if (nrow(tmp$breaks) == 0L) {
        
        "—"
        
      } else {
        
        paste(
          sprintf(
            "%.2f–%.2f",
            tmp$breaks$ci_lower,
            tmp$breaks$ci_upper
          ),
          collapse = "; "
        )
      }
      
      out[[counter]] <- tibble(
        Parametro = variable,
        
        Modelo = ifelse(
          fam == "level",
          "Cambio de nivel",
          "Cambio de nivel + tendencia"
        ),
        
        h = h,
        
        Principal = ifelse(
          h == MIN_SEG,
          "Sí",
          "No"
        ),
        
        K = tmp$K,
        
        tau = breaks_txt,
        
        IC95 = ci_txt,
        
        BIC_seleccionado = bic_selected[1],
        
        Delta_BIC0 = delta_bic0,
        
        supF = tmp$supF$statistic,
        
        p_supF = tmp$supF$p_value
      )
      
      counter <- counter + 1L
    }
  }
  
  bind_rows(out)
}


# Ejecutar
sens_L50 <- run_minseg_sensitivity(
  data = dat,
  variable = "L50"
)

sens_SR <- run_minseg_sensitivity(
  data = dat,
  variable = "SR"
)


# Tabla S7 completa
Table_S5 <- bind_rows(
  sens_L50,
  sens_SR
) %>%
  arrange(
    factor(Parametro, levels = c("L50", "SR")),
    factor(
      Modelo,
      levels = c(
        "Cambio de nivel",
        "Cambio de nivel + tendencia"
      )
    ),
    h
  )


# Versión para publicación
Table_S5_print <- Table_S5 %>%
  mutate(
    `BIC` = sprintf("%.2f", BIC_seleccionado),
    
    `ΔBIC₀` = sprintf("%.2f", Delta_BIC0),
    
    supF = sprintf("%.2f", supF),
    
    p = case_when(
      is.na(p_supF) ~ "—",
      p_supF < 0.001 ~ "<0.001",
      TRUE ~ sprintf("%.3f", p_supF)
    )
  ) %>%
  select(
    Parámetro = Parametro,
    Modelo,
    h,
    Principal,
    K,
    `τ` = tau,
    `IC95%` = IC95,
    BIC,
    `ΔBIC₀`,
    supF,
    p
  )


print(
  Table_S5_print,
  n = Inf,
  width = Inf
)


write.csv(
  Table_S5_print,
  file.path(
    OUTDIR,
    "09_S7_BaiPerron_minseg_sensitivity.csv"
  ),
  row.names = FALSE
)


# EXPORT ALL ANALYSIS OUTPUTS ------------------------------------------------
# S6 and S7 use statistical confidence intervals, never graphical overrides.
write.csv(
  break_intervals_qc,
  file.path(OUTDIR, "09_QC_breakpoint_intervals.csv"),
  row.names = FALSE
)

write_xlsx(
  list(
    S6_structural_changes = table_structural_print,
    S7_minseg_sensitivity = Table_S5_print,
    S6_numeric = table_structural,
    S7_numeric = Table_S5,
    QC_breakpoint_intervals = break_intervals_qc,
    L50_level_BIC = res_L50$level$bic,
    L50_level_breakpoints = res_L50$level$breaks,
    L50_level_regimes = res_L50$level$regimes,
    L50_level_trend_BIC = res_L50$level_trend$bic,
    L50_level_trend_breakpoints = res_L50$level_trend$breaks,
    L50_level_trend_regimes = res_L50$level_trend$regimes,
    L50_structural_signals = res_L50$signals,
    SR_level_BIC = res_SR$level$bic,
    SR_level_breakpoints = res_SR$level$breaks,
    SR_level_regimes = res_SR$level$regimes,
    SR_level_trend_BIC = res_SR$level_trend$bic,
    SR_level_trend_breakpoints = res_SR$level_trend$breaks,
    SR_level_trend_regimes = res_SR$level_trend$regimes,
    SR_structural_signals = res_SR$signals,
    QC_time_series = dat %>% select(Year, Temp, period, time_decimal, L50, SR)
  ),
  path = file.path(OUTDIR, "09_structural_change_results.xlsx")
)
