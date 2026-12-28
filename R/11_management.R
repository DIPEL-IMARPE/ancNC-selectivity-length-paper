rm(list = ls()); gc(reset = TRUE)

# ======================================================================
# PAPER 1 - SELECTIVIDAD DE ANCHOVETA
#
# CONCORDANCIA TEMPORAL ENTRE CAMBIOS DE MANEJO Y SELECTIVIDAD
#
# MODELO A: CAMBIO DE NIVEL
# MODELO B: CAMBIO DE NIVEL + TENDENCIA
#
# Ambos modelos controlan la estacionalidad mediante Temp.
#
# Sensibilidad:
#   - GLS + CAR(1)
#   - HAC / Newey-West
#
# Salidas principales:
#   - 11_Table2_management.csv
#   - 11_S6_management_fits.png
#   - Figure6_management_concordance.pdf
#
# ======================================================================


# ======================================================================
# 0. PAQUETES
# ======================================================================

library(readxl)
library(writexl)
library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)
library(patchwork)
library(broom)
library(car)
library(nlme)
library(sandwich)
library(lmtest)


# ======================================================================
# 1. RUTAS
# ======================================================================

FILE <- "output/07_S3_selectivity_estimates_diagnostics.xlsx"
BP_FILE <- "output/09_structural_change_results.xlsx"
OUTDIR <- FIGDIR <- "output"
if (!file.exists(FILE)) stop("Missing input: ", FILE)
if (!file.exists(BP_FILE)) stop("Missing input: ", BP_FILE)

# ======================================================================
# 2. FUNCIONES AUXILIARES
# ======================================================================

is_accepted <- function(x) {
  
  if (is.logical(x)) {
    return(!is.na(x) & x)
  }
  
  tolower(
    trimws(
      as.character(x)
    )
  ) %in%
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


fmt_p <- function(p) {
  
  ifelse(
    is.na(p),
    "—",
    ifelse(
      p < 0.001,
      "<0.001",
      sprintf("%.3f", p)
    )
  )
}


# ======================================================================
# 3. LEER DATOS
# ======================================================================

raw <- read_excel(
  FILE,
  sheet = "estimates_diagnostics"
)


accepted_candidates <- c(
  "accepted",
  "Accepted",
  "ACCEPTED",
  "Uso",
  "use"
)


accepted_col <- accepted_candidates[
  accepted_candidates %in% names(raw)
][1]


if (is.na(accepted_col)) {
  stop("No se encontró la columna accepted/Uso.")
}


dat <- raw %>%
  
  filter(
    is_accepted(
      .data[[accepted_col]]
    )
  ) %>%
  
  mutate(
    
    Year =
      as.integer(Year),
    
    Temp =
      toupper(
        trimws(
          as.character(Temp)
        )
      ),
    
    L50 =
      as.numeric(L50),
    
    SR =
      as.numeric(SR)
  ) %>%
  
  filter(
    Temp %in%
      c(
        "I",
        "II"
      ),
    is.finite(L50),
    is.finite(SR),
    is.finite(Year), Year >= 1996
  ) %>%
  
  mutate(
    
    Temp =
      factor(
        Temp,
        levels =
          c(
            "I",
            "II"
          )
      ),
    
    # Posición temporal dentro del año
    time_decimal =
      case_when(
        Temp == "I"  ~ Year + 0.25,
        Temp == "II" ~ Year + 0.75
      )
  ) %>%
  
  arrange(
    time_decimal
  )


cat(
  "\nNúmero de observaciones válidas:",
  nrow(dat),
  "\n"
)


# ======================================================================
# 4. INTERVENCIONES DEFINIDAS A PRIORI
# ======================================================================

interventions <- tribble(
  
  ~ID, ~Fecha, ~time, ~Medida,
  
  "T1",
  "2003-II",
  2003.75,
  "T1 (SISESAT)",
  
  "T2",
  "2009-I",
  2009.25,
  "T2 (Sistema LMCE)",
  
  "T3",
  "2013-II",
  2013.75,
  "T3 (Reforma juveniles)",
  
  "T4",
  "2016-II",
  2016.75,
  "T4 (Fortalecimiento juveniles)"
)


# ======================================================================
# 5. TIEMPO CENTRADO
# ======================================================================

TIME_CENTER <- mean(
  dat$time_decimal
)


dat <- dat %>%
  
  mutate(
    time_c =
      time_decimal -
      TIME_CENTER
  )


# ======================================================================
# 6. VARIABLES DE INTERVENCIÓN
# ======================================================================

add_interventions <- function(df) {
  
  for (j in seq_len(nrow(interventions))) {
    
    id <-
      interventions$ID[j]
    
    tt <-
      interventions$time[j]
    
    
    # ----------------------------------------------------------
    # Step:
    # cambio discreto de nivel
    # ----------------------------------------------------------
    
    df[[paste0("I_", id)]] <-
      as.numeric(
        df$time_decimal >= tt
      )
    
    
    # ----------------------------------------------------------
    # Hinge/ramp:
    # cambio de pendiente
    # ----------------------------------------------------------
    
    df[[paste0("P_", id)]] <-
      pmax(
        df$time_decimal - tt,
        0
      )
  }
  
  
  df
}


dat <- add_interventions(
  dat
)
stopifnot(!anyDuplicated(dat$time_decimal))


# ======================================================================
# 7. FORMULACIONES
# ======================================================================
#
# MODELO A
#
# Y = beta0 + betaS*Temp +
#     sum(delta_k*I_k) + error
#
#
# MODELO B
#
# Y = beta0 + betaS*Temp + betaT*time +
#     sum(delta_k*I_k + gamma_k*P_k) + error
#
# ======================================================================


formula_A_L50 <- L50 ~
  Temp +
  I_T1 +
  I_T2 +
  I_T3 +
  I_T4


formula_A_SR <- SR ~
  Temp +
  I_T1 +
  I_T2 +
  I_T3 +
  I_T4


formula_B_L50 <- L50 ~
  Temp +
  time_c +
  I_T1 + P_T1 +
  I_T2 + P_T2 +
  I_T3 + P_T3 +
  I_T4 + P_T4


formula_B_SR <- SR ~
  Temp +
  time_c +
  I_T1 + P_T1 +
  I_T2 + P_T2 +
  I_T3 + P_T3 +
  I_T4 + P_T4


# ======================================================================
# 8. AJUSTAR MODELOS PRINCIPALES
# ======================================================================

mod_A_L50 <- lm(
  formula_A_L50,
  data = dat
)

mod_A_SR <- lm(
  formula_A_SR,
  data = dat
)


mod_B_L50 <- lm(
  formula_B_L50,
  data = dat
)

mod_B_SR <- lm(
  formula_B_SR,
  data = dat
)


# ======================================================================
# 9. MODELO A
# CAMBIOS DE NIVEL
# ======================================================================

extract_level <- function(
    model,
    parameter
) {
  
  broom::tidy(
    model,
    conf.int = TRUE,
    conf.level = 0.95
  ) %>%
    
    filter(
      grepl(
        "^I_T[1-4]$",
        term
      )
    ) %>%
    
    mutate(
      
      Parametro =
        parameter,
      
      Intervention =
        sub(
          "^I_",
          "",
          term
        )
    ) %>%
    
    select(
      Parametro,
      Intervention,
      estimate,
      std.error,
      conf.low,
      conf.high,
      statistic,
      p.value
    )
}


level_results <- bind_rows(
  
  extract_level(
    mod_A_L50,
    "L50"
  ),
  
  extract_level(
    mod_A_SR,
    "SR"
  )
)


cat(
  "\n=============================================\n",
  "MODELO A - CAMBIO DE NIVEL\n",
  "=============================================\n"
)


print(
  level_results,
  n = Inf,
  width = Inf
)


# ======================================================================
# 10. MODELO B
# WALD CONJUNTO NIVEL + TENDENCIA
#
# H0:
# delta_k = gamma_k = 0
# ======================================================================

joint_wald_lm <- function(
    model,
    parameter
) {
  
  bind_rows(
    
    lapply(
      
      paste0(
        "T",
        1:4
      ),
      
      function(id) {
        
        test <- car::linearHypothesis(
          
          model,
          
          c(
            paste0(
              "I_",
              id,
              " = 0"
            ),
            
            paste0(
              "P_",
              id,
              " = 0"
            )
          ),
          
          test =
            "F"
        )
        
        
        tibble(
          
          Parametro =
            parameter,
          
          Intervention =
            id,
          
          F =
            unname(
              test[2, "F"]
            ),
          
          df1 =
            unname(
              test[2, "Df"]
            ),
          
          df2 =
            df.residual(
              model
            ),
          
          p_joint =
            unname(
              test[2, "Pr(>F)"]
            )
        )
      }
    )
  )
}


wald_B <- bind_rows(
  
  joint_wald_lm(
    mod_B_L50,
    "L50"
  ),
  
  joint_wald_lm(
    mod_B_SR,
    "SR"
  )
)


cat(
  "\n=============================================\n",
  "MODELO B - NIVEL + TENDENCIA\n",
  "=============================================\n"
)


print(
  wald_B,
  n = Inf
)


# ======================================================================
# 11. COEFICIENTES DEL MODELO B
# ======================================================================

coef_B <- bind_rows(
  
  broom::tidy(
    mod_B_L50,
    conf.int = TRUE
  ) %>%
    mutate(
      Parametro = "L50"
    ),
  
  broom::tidy(
    mod_B_SR,
    conf.int = TRUE
  ) %>%
    mutate(
      Parametro = "SR"
    )
) %>%
  
  filter(
    grepl(
      "^[IP]_T[1-4]$",
      term
    )
  ) %>%
  
  mutate(
    
    Intervention =
      sub(
        "^[IP]_",
        "",
        term
      ),
    
    Effect =
      ifelse(
        grepl(
          "^I_",
          term
        ),
        "Nivel",
        "Pendiente"
      )
  )


# ======================================================================
# 12. HAC / NEWEY-WEST
# ======================================================================
#
# Sensibilidad:
#
# lag 1 ≈ una observación/temporada
# lag 2 ≈ aproximadamente un año
# lag 4 ≈ aproximadamente dos años
#
# ======================================================================

hac_lags <- c(
  1,
  2,
  4
)


get_hac_vcov <- function(
    model,
    lag
) {
  
  sandwich::NeweyWest(
    model,
    lag = lag,
    prewhite = FALSE,
    adjust = TRUE
  )
}


# ======================================================================
# 13. HAC MODELO A
# ======================================================================

extract_level_hac <- function(
    model,
    parameter,
    lag
) {
  
  V <- get_hac_vcov(
    model,
    lag
  )
  
  
  ct <- lmtest::coeftest(
    model,
    vcov. = V
  )
  
  
  tibble(
    
    term =
      rownames(ct),
    
    estimate =
      as.numeric(
        ct[, 1]
      ),
    
    std.error =
      as.numeric(
        ct[, 2]
      ),
    
    statistic =
      as.numeric(
        ct[, 3]
      ),
    
    p.value =
      as.numeric(
        ct[, 4]
      )
  ) %>%
    
    filter(
      grepl(
        "^I_T[1-4]$",
        term
      )
    ) %>%
    
    mutate(
      
      Parametro =
        parameter,
      
      lag_HAC =
        lag,
      
      Intervention =
        sub(
          "^I_",
          "",
          term
        )
    ) %>%
    
    select(
      Parametro,
      lag_HAC,
      Intervention,
      estimate,
      std.error,
      statistic,
      p.value
    )
}


hac_A <- bind_rows(
  
  lapply(
    
    hac_lags,
    
    function(L) {
      
      bind_rows(
        
        extract_level_hac(
          mod_A_L50,
          "L50",
          L
        ),
        
        extract_level_hac(
          mod_A_SR,
          "SR",
          L
        )
      )
    }
  )
)


# ======================================================================
# 14. HAC MODELO B
# ======================================================================

joint_wald_hac <- function(
    model,
    parameter,
    lag
) {
  
  V <- get_hac_vcov(
    model,
    lag
  )
  
  
  bind_rows(
    
    lapply(
      
      paste0(
        "T",
        1:4
      ),
      
      function(id) {
        
        test <- car::linearHypothesis(
          
          model,
          
          c(
            paste0(
              "I_",
              id,
              " = 0"
            ),
            
            paste0(
              "P_",
              id,
              " = 0"
            )
          ),
          
          vcov. =
            V,
          
          test =
            "F"
        )
        
        
        tibble(
          
          Parametro =
            parameter,
          
          lag_HAC =
            lag,
          
          Intervention =
            id,
          
          F_HAC =
            unname(
              test[2, "F"]
            ),
          
          df1 =
            unname(
              test[2, "Df"]
            ),
          
          df2 =
            df.residual(
              model
            ),
          
          p_HAC =
            unname(
              test[2, "Pr(>F)"]
            )
        )
      }
    )
  )
}


hac_B <- bind_rows(
  
  lapply(
    
    hac_lags,
    
    function(L) {
      
      bind_rows(
        
        joint_wald_hac(
          mod_B_L50,
          "L50",
          L
        ),
        
        joint_wald_hac(
          mod_B_SR,
          "SR",
          L
        )
      )
    }
  )
)


# ======================================================================
# 15. RESUMEN HAC MODELO A
# ======================================================================

hac_A_summary <- hac_A %>%
  
  select(
    Parametro,
    Intervention,
    lag_HAC,
    p.value
  ) %>%
  
  mutate(
    variable =
      paste0(
        "p_HAC_",
        lag_HAC
      )
  ) %>%
  
  select(
    -lag_HAC
  ) %>%
  
  pivot_wider(
    names_from = variable,
    values_from = p.value
  )


# ======================================================================
# 16. RESUMEN HAC MODELO B
# ======================================================================

hac_B_summary <- hac_B %>%
  
  select(
    Parametro,
    Intervention,
    lag_HAC,
    p_HAC
  ) %>%
  
  mutate(
    variable =
      paste0(
        "p_HAC_",
        lag_HAC
      )
  ) %>%
  
  select(
    -lag_HAC
  ) %>%
  
  pivot_wider(
    names_from = variable,
    values_from = p_HAC
  )


# ======================================================================
# 17. SENSIBILIDAD HAC COMPLETA
# ======================================================================

sensitivity_A <- level_results %>%
  
  select(
    Parametro,
    Intervention,
    p_LM = p.value
  ) %>%
  
  left_join(
    hac_A_summary,
    by =
      c(
        "Parametro",
        "Intervention"
      )
  ) %>%
  
  mutate(
    
    robust_HAC =
      (p_LM < 0.05) ==
      (p_HAC_1 < 0.05) &
      
      (p_LM < 0.05) ==
      (p_HAC_2 < 0.05) &
      
      (p_LM < 0.05) ==
      (p_HAC_4 < 0.05)
  )


sensitivity_B <- wald_B %>%
  
  select(
    Parametro,
    Intervention,
    p_LM = p_joint
  ) %>%
  
  left_join(
    hac_B_summary,
    by =
      c(
        "Parametro",
        "Intervention"
      )
  ) %>%
  
  mutate(
    
    robust_HAC =
      (p_LM < 0.05) ==
      (p_HAC_1 < 0.05) &
      
      (p_LM < 0.05) ==
      (p_HAC_2 < 0.05) &
      
      (p_LM < 0.05) ==
      (p_HAC_4 < 0.05)
  )


# ======================================================================
# 18. GLS + CAR(1)
# ======================================================================

gls_control <- glsControl(
  opt = "optim",
  msMaxIter = 300
)


gls_A_L50 <- gls(
  formula_A_L50,
  data = dat,
  correlation =
    corCAR1(
      form = ~ time_decimal
    ),
  method = "REML",
  control = gls_control
)


gls_A_SR <- gls(
  formula_A_SR,
  data = dat,
  correlation =
    corCAR1(
      form = ~ time_decimal
    ),
  method = "REML",
  control = gls_control
)


gls_B_L50 <- gls(
  formula_B_L50,
  data = dat,
  correlation =
    corCAR1(
      form = ~ time_decimal
    ),
  method = "REML",
  control = gls_control
)


gls_B_SR <- gls(
  formula_B_SR,
  data = dat,
  correlation =
    corCAR1(
      form = ~ time_decimal
    ),
  method = "REML",
  control = gls_control
)


rho_table <- tibble(
  
  Parametro =
    c(
      "L50",
      "SR",
      "L50",
      "SR"
    ),
  
  Modelo =
    c(
      "Nivel",
      "Nivel",
      "Nivel + tendencia",
      "Nivel + tendencia"
    ),
  
  rho_CAR1 =
    c(
      
      as.numeric(
        coef(
          gls_A_L50$modelStruct$corStruct,
          unconstrained = FALSE
        )
      ),
      
      as.numeric(
        coef(
          gls_A_SR$modelStruct$corStruct,
          unconstrained = FALSE
        )
      ),
      
      as.numeric(
        coef(
          gls_B_L50$modelStruct$corStruct,
          unconstrained = FALSE
        )
      ),
      
      as.numeric(
        coef(
          gls_B_SR$modelStruct$corStruct,
          unconstrained = FALSE
        )
      )
    )
)


# ======================================================================
# 19. DIAGNÓSTICOS LJUNG-BOX
# ======================================================================

run_ljung <- function(
    model,
    parameter,
    formulation
) {
  
  rr <-
    residuals(
      model
    )
  
  
  bind_rows(
    
    lapply(
      
      c(
        2,
        4,
        6,
        8
      ),
      
      function(L) {
        
        z <- Box.test(
          rr,
          lag = L,
          type = "Ljung-Box"
        )
        
        
        tibble(
          
          Parametro =
            parameter,
          
          Modelo =
            formulation,
          
          Lag =
            L,
          
          Q =
            unname(
              z$statistic
            ),
          
          p =
            z$p.value
        )
      }
    )
  )
}


ljung_table <- bind_rows(
  
  run_ljung(
    mod_A_L50,
    "L50",
    "Nivel"
  ),
  
  run_ljung(
    mod_A_SR,
    "SR",
    "Nivel"
  ),
  
  run_ljung(
    mod_B_L50,
    "L50",
    "Nivel + tendencia"
  ),
  
  run_ljung(
    mod_B_SR,
    "SR",
    "Nivel + tendencia"
  )
)


# ======================================================================
# 20. PUNTOS DE QUIEBRE BAI-PERRON
# ======================================================================
#
# IMPORTANTE:
# mantener aquí los IC95% DEFINITIVOS de tu análisis estructural.
#
# ======================================================================

bp_qc <- read_excel(BP_FILE, sheet = "QC_breakpoint_intervals") %>%
  filter(parameter == "L50", is.finite(tau))
if (nrow(bp_qc) == 0L) stop("No L50 breakpoints in script 09 output.")
bp_L50 <- bp_qc %>%
  transmute(
    BP = paste0("BP", row_number()),
    Formulacion = if_else(model == "Cambio de nivel", "Nivel", "Nivel + tendencia"),
    Transicion = paste(last_pre, first_post, sep = " -> "),
    tau, ci_low = plot_lower, ci_high = plot_upper,
    statistical_low = ci_lower, statistical_high = ci_upper,
    interval_source
  ) %>% arrange(tau) %>% mutate(BP = paste0("BP", row_number()))

# ======================================================================
# 21. CONCORDANCIA INTERVENCIÓN - BAI-PERRON
# ======================================================================

bp_comparison <- tidyr::crossing(
  
  interventions %>%
    
    select(
      Intervention = ID,
      Fecha,
      Medida,
      intervention_time = time
    ),
  
  bp_L50
) %>%
  
  mutate(
    
    # Positivo:
    # breakpoint posterior a la intervención
    
    lag_years =
      tau -
      intervention_time,
    
    abs_lag =
      abs(
        lag_years
      ),
    
    inside_CI =
      intervention_time >= ci_low &
      intervention_time <= ci_high,
    inside_statistical_CI = intervention_time >= statistical_low & intervention_time <= statistical_high
  )


bp_nearest <- bp_comparison %>%
  
  group_by(
    Intervention
  ) %>%
  
  slice_min(
    abs_lag,
    n = 1,
    with_ties = FALSE
  ) %>%
  
  ungroup()


# ======================================================================
# 22. TABLA 2 PRINCIPAL
# ======================================================================

table4 <- level_results %>%
  
  select(
    Parametro,
    Intervention,
    delta_level = estimate,
    delta_low = conf.low,
    delta_high = conf.high,
    p_level = p.value
  ) %>%
  
  left_join(
    
    wald_B %>%
      
      select(
        Parametro,
        Intervention,
        p_level_trend =
          p_joint
      ),
    
    by =
      c(
        "Parametro",
        "Intervention"
      )
  ) %>%
  
  left_join(
    
    interventions %>%
      
      select(
        Intervention = ID,
        Fecha,
        Medida
      ),
    
    by =
      "Intervention"
  ) %>%
  
  left_join(
    
    bp_nearest %>%
      
      select(
        Intervention,
        BP,
        BP_Formulacion =
          Formulacion,
        tau,
        lag_years,
        inside_CI, inside_statistical_CI, interval_source
      ),
    
    by =
      "Intervention"
  ) %>%
  
  mutate(
    
    # Bai-Perron solo aplica a L50,
    # ya que SR no mostró puntos de quiebre.
    
    BP =
      ifelse(
        Parametro == "L50",
        BP,
        NA_character_
      ),
    
    BP_Formulacion =
      ifelse(
        Parametro == "L50",
        BP_Formulacion,
        NA_character_
      ),
    
    tau =
      ifelse(
        Parametro == "L50",
        tau,
        NA_real_
      ),
    
    lag_years =
      ifelse(
        Parametro == "L50",
        lag_years,
        NA_real_
      ),
    
    inside_statistical_CI = ifelse(Parametro == "L50", inside_statistical_CI, NA),
    interval_source = ifelse(Parametro == "L50", interval_source, NA_character_),
    inside_CI =
      ifelse(
        Parametro == "L50",
        inside_CI,
        NA
      )
  ) %>%
  
  arrange(
    Parametro,
    Intervention
  )


# ======================================================================
# 23. TABLA 2 FORMATEADA PARA EL PAPER
# ======================================================================

table4_publication <- table4 %>%
  
  transmute(
    
    Parametro,
    
    Intervencion =
      Intervention,
    
    Fecha,
    
    `Cambio de nivel [IC95%]` =
      sprintf(
        "%.2f [%.2f, %.2f]",
        delta_level,
        delta_low,
        delta_high
      ),
    
    `p nivel` =
      fmt_p(
        p_level
      ),
    
    `p nivel+tendencia` =
      fmt_p(
        p_level_trend
      ),
    
    `Punto de quiebre próximo` =
      ifelse(
        is.na(tau),
        "—",
        sprintf(
          "%.1f",
          tau
        )
      ),
    
    `Desfase (años)` =
      ifelse(
        is.na(lag_years),
        "—",
        sprintf(
          "%+.2f",
          lag_years
        )
      ),
    
    `Dentro intervalo de referencia` =
      case_when(
        is.na(inside_CI) ~ "—",
        inside_CI ~ "Sí",
        TRUE ~ "No"
      )
  )


cat(
  "\n=============================================\n",
  "TABLA 2 PARA EL PAPER\n",
  "=============================================\n"
)


print(
  table4_publication,
  n = Inf,
  width = Inf
)


# ======================================================================
# 24. EXPORTAR TABLA
# ======================================================================

write.csv(
  
  table4_publication,
  
  file.path(
    OUTDIR,
    "11_Table2_management.csv"
  ),
  
  row.names = FALSE
)


write.csv(
  
  table4,
  
  file.path(
    OUTDIR,
    "11_QC_management_full.csv"
  ),
  
  row.names = FALSE
)


# ======================================================================
# 25. PREDICCIONES AJUSTADAS POR ESTACIONALIDAD
# ======================================================================
#
# Para visualizar la trayectoria temporal se promedian las
# predicciones de Temporada I y Temporada II.
#
# ======================================================================

make_newdata <- function(
    tt,
    season
) {
  
  x <- tibble(
    
    time_decimal =
      tt,
    
    Temp =
      factor(
        season,
        levels =
          c(
            "I",
            "II"
          )
      ),
    
    time_c =
      tt -
      TIME_CENTER
  )
  
  
  add_interventions(
    x
  )
}


marginal_prediction <- function(
    model,
    parameter,
    formulation,
    conf.level = 0.1 # Historical graphical band (10%, not 95%)
) {
  
  tt <- seq(
    min(dat$time_decimal),
    max(dat$time_decimal),
    length.out = 1000
  )
  
  nd_I <- make_newdata(
    tt,
    "I"
  )
  
  nd_II <- make_newdata(
    tt,
    "II"
  )
  
  TT <- delete.response(
    terms(model)
  )
  
  X_I <- model.matrix(
    TT,
    nd_I
  )
  
  X_II <- model.matrix(
    TT,
    nd_II
  )
  
  # ==========================================================
  # PREDICCIÓN MARGINAL PROMEDIO ENTRE TEMPORADAS
  # ==========================================================
  
  X_avg <- (
    X_I +
      X_II
  ) / 2
  
  beta <- coef(model)
  
  fit <- drop(
    X_avg %*% beta
  )
  
  # ==========================================================
  # Intervalo gráfico de la media ajustada (nivel indicado por conf.level)
  # ==========================================================
  
  V <- vcov(model)
  
  se_fit <- sqrt(
    rowSums(
      (X_avg %*% V) *
        X_avg
    )
  )
  
  alpha <- 1 - conf.level
  
  crit <- qt(
    1 - alpha / 2,
    df = df.residual(model)
  )
  
  lower <- fit - crit * se_fit
  upper <- fit + crit * se_fit
  
  tibble(
    time_decimal = tt,
    fit = fit,
    lower = lower,
    upper = upper,
    Parametro = parameter,
    Modelo = formulation
  )
}

predictions <- bind_rows(
  
  marginal_prediction(
    mod_A_L50,
    "L50",
    "Cambio de nivel"
  ),
  
  marginal_prediction(
    mod_B_L50,
    "L50",
    "Nivel + tendencia"
  ),
  
  marginal_prediction(
    mod_A_SR,
    "SR",
    "Cambio de nivel"
  ),
  
  marginal_prediction(
    mod_B_SR,
    "SR",
    "Nivel + tendencia"
  )
)


# ======================================================================
# 26. OBSERVACIONES PARA LA FIGURA
# ======================================================================

obs_long <- dat %>%
  
  select(
    Year,
    Temp,
    time_decimal,
    L50,
    SR
  ) %>%
  
  pivot_longer(
    
    cols =
      c(
        L50,
        SR
      ),
    
    names_to =
      "Parametro",
    
    values_to =
      "Valor"
  )


season_colors <- c(
  
  "I" =
    "white",
  
  "II" =
    "black"
)


model_lines <- c(
  
  "Cambio de nivel" =
    "solid",
  
  "Nivel + tendencia" =
    "longdash"
)


# ======================================================================
# 27. FUNCIÓN PARA FIGURA PRINCIPAL
# ======================================================================
# ==========================================================
# ESTÉTICA DE PUBLICACIÓN
# ==========================================================

model_colors <- c(
  "Cambio de nivel"   = "#F8766D",
  "Nivel + tendencia" = "#00BFC4"
)

model_levels <- c(
  "Cambio de nivel",
  "Nivel + tendencia"
)

predictions <- predictions %>%
  mutate(
    Modelo = factor(
      Modelo,
      levels = model_levels
    )
  )

# ----------------------------------------------------------
# Bai-Perron:
# asignar cada breakpoint únicamente al modelo correspondiente
# ----------------------------------------------------------

bp_plot <- bp_L50 %>%
  mutate(
    Modelo = dplyr::recode(
      Formulacion,
      "Nivel" = "Cambio de nivel",
      "Nivel + tendencia" = "Nivel + tendencia"
    ),
    Modelo = factor(
      Modelo,
      levels = model_levels
    )
  )

# ----------------------------------------------------------
# P-values a mostrar en la figura principal
# Solo señales estadísticamente respaldadas
# ----------------------------------------------------------

p_annotations <- bind_rows(
  level_results %>% transmute(Parametro, Intervention,
    Modelo = "Cambio de nivel", p = p.value),
  wald_B %>% transmute(Parametro, Intervention,
    Modelo = "Nivel + tendencia", p = p_joint)
) %>%
  left_join(interventions %>% select(Intervention = ID, time), by = "Intervention") %>%
  mutate(Modelo = factor(Modelo, levels = model_levels),
         label = paste0("p = ", fmt_p(p)))

make_management_plot <- function(
    parameter,
    ylab,
    show_x = TRUE
) {
  
  obs <- obs_long %>%
    dplyr::filter(
      Parametro == parameter
    )
  
  pred <- predictions %>%
    dplyr::filter(
      Parametro == parameter
    )
  
  obs_plot <- tidyr::crossing(
    obs,
    Modelo = factor(
      c("Cambio de nivel", "Nivel + tendencia"),
      levels = c("Cambio de nivel", "Nivel + tendencia")
    )
  )
  
  int_plot <- tidyr::crossing(
    interventions,
    Modelo = factor(
      c("Cambio de nivel", "Nivel + tendencia"),
      levels = c("Cambio de nivel", "Nivel + tendencia")
    )
  )
  
  p <- ggplot()
  
  ann <- p_annotations %>%
    dplyr::filter(
      Parametro == parameter
    )
  
  # --------------------------------------------
  # Bai-Perron solo para L50
  # --------------------------------------------
  # if (parameter == "L50") {
  #   p <- p +
  #     geom_rect(
  #       data = bp_plot,
  #       aes(
  #         xmin = ci_low,
  #         xmax = ci_high,
  #         ymin = -Inf,
  #         ymax = Inf
  #       ),
  #       inherit.aes = FALSE,
  #       fill = "grey40",
  #       alpha = 0.12,
  #       colour = NA
  #     ) +
  #     geom_vline(
  #       data = bp_plot,
  #       aes(xintercept = tau),
  #       inherit.aes = FALSE,
  #       colour = "grey35",
  #       linewidth = 0.5,
  #       linetype = "dashed"
  #     )
  # }
  
  p <- p +
    # --------------------------------------------
  # Intervenciones
  # --------------------------------------------
  geom_vline(
    data = int_plot,
    aes(xintercept = time),
    inherit.aes = FALSE,
    colour = "grey45",
    linewidth = 0.5,
    linetype = "dotted"
  ) +
    
    # --------------------------------------------
  # Banda gráfica histórica (10%)
  # --------------------------------------------
  geom_ribbon(
    data = pred %>% dplyr::filter(Modelo == "Cambio de nivel"),
    aes(
      x = time_decimal,
      ymin = lower,
      ymax = upper
    ),
    inherit.aes = FALSE,
    fill = scales::alpha("#F8766D", 0.2),
    colour = NA
  ) +
    geom_ribbon(
      data = pred %>% dplyr::filter(Modelo == "Nivel + tendencia"),
      aes(
        x = time_decimal,
        ymin = lower,
        ymax = upper
      ),
      inherit.aes = FALSE,
      fill = scales::alpha("#00BFC4", 0.2),
      colour = NA
    ) +
    

    # --------------------------------------------
  # Observaciones
  # --------------------------------------------
  geom_line(
    data = obs_plot,
    aes(
      x = time_decimal,
      y = Valor
    ),
    linewidth = 0.5,
    colour = "grey40"
  ) +
    
    
  geom_point(
    data = obs_plot,
    aes(
      x = time_decimal,
      y = Valor,
      fill = Temp
    ),
    shape = 21,
    size = 2.5,
    stroke = 0.6,
    colour = "black"
  ) +
    

    # --------------------------------------------
  # Líneas ajustadas
  # --------------------------------------------
  geom_line(
    data = pred,
    aes(
      x = time_decimal,
      y = fit,
      colour = Modelo
    ),
    linewidth = 1.5,
    lineend = "round"
  ) +
    
    
    # FORMATO DE FACETAS (solo presentación):
    # encabezado horizontal por modelo y banda vertical derecha por parámetro
    facet_grid(
      rows = vars(Parametro),
      cols = vars(Modelo),
      scales = "fixed",
      labeller = labeller(
        Parametro = c(
          "L50" = "L50 (cm)",
          "SR"  = "SR (cm)"
        ),
        Modelo = c(
          "Cambio de nivel"   = "Cambio de nivel",
          "Nivel + tendencia" = "Cambio de nivel + tendencia"
        )
      )
    ) +
    
    scale_fill_manual(
      values = c(
        "I" = "white",
        "II" = "black"
      ),
      labels = c(
        "I" = "I Temporada",
        "II" = "II Temporada"
      ),
      name = NULL
    ) +
    
    scale_colour_manual(
      values = c(
        "Cambio de nivel"   = "#F8766D",
        "Nivel + tendencia" = "#00BFC4"
      ),
      guide = "none"
    ) +
    
    scale_x_continuous(
      breaks = seq(1995, max(2025, ceiling(max(dat$time_decimal)/5)*5), by = 5),
      limits = c(1995, max(2025, ceiling(max(dat$time_decimal)))),
      expand = expansion(mult = c(0.01, 0.01))
    ) +
    
    scale_y_continuous(
      expand = expansion(mult = c(0, 0)), 
      limits = if (parameter == "L50") c(9, 16) else c(0, 2)
    ) +
    
    labs(
      x = NULL,
      y = ylab
    ) +
    
    coord_cartesian(
      clip = "off"
    ) +
    
    theme_bw(base_size = 11) +
    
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
      
      strip.background =
        element_rect(
          fill = "grey95",
          colour = "grey70",
          linewidth = 10.5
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
  
  
  if (parameter == "L50") yy2 = 15.8 else yy2 = 0.05
  
    p <- p +
      geom_text(
        data = int_plot,
        aes(
          x = time-1.5,
          y = yy2,
          label = ID
        ),
        inherit.aes = FALSE,
        vjust = 1.2,
        size = 4.0,
        angle = 90,
        fontface = "bold",
        colour = "grey20"
      )
    
    if (parameter == "L50") {
    
    p <- p +    scale_y_continuous(
      breaks = seq(8, 16, by = 2),
      limits = c(9, 16)
    ) 
    } else{
    
      p <- p +    scale_y_continuous(
        breaks = seq(0, 1.6, by = 0.4),
        limits = c(0, 1.6)
      )
      
  }
  
  if (parameter == "L50") aa2 = 9.6 else aa2 = 1.4
  p <- p +
    geom_text(
      data = ann,
      aes(
        x = time,
        y = aa2,
        label = label
      ),
      inherit.aes = FALSE,
      vjust = -0.8,
      size = 3.3,
      angle = 90,
      fontface = "italic",
      colour = "black"
    )

  # Letras A, B, C y D por panel. Solo se añaden las etiquetas;
  # no se modifican los datos ni ninguna capa estadística.
  panel_tags <- tibble::tibble(
    Parametro = parameter,
    Modelo = factor(model_levels, levels = model_levels),
    tag = if (parameter == "L50") c("A", "B") else c("C", "D")
  )

  p <- p +
    geom_text(
      data = panel_tags,
      aes(x = -Inf, y = Inf, label = tag),
      inherit.aes = FALSE,
      hjust = 1.35,
      vjust = -0.45,
      size = 5.0,
      fontface = "bold",
      colour = "black"
    )

  p
}

# ======================================================================
# 28. PANELES
# ======================================================================

p_L50 <- make_management_plot(
  parameter = "L50",
  ylab = expression(
    italic(L)[50] ~ "(cm)"
  ),
  show_x = FALSE
)

p_L50

p_SR <- make_management_plot(
  parameter = "SR",
  ylab = expression(
    italic(SR) ~ "(cm)"
  ),
  show_x = TRUE
)

# Evitar duplicar los encabezados horizontales en la fila inferior.
# Se conserva la franja vertical derecha de SR.
p_SR <- p_SR +
  theme(
    strip.text.x = element_blank(),
    strip.background.x = element_blank(),
    plot.margin = margin(t = 14, r = 4, b = 2, l = 4)
  )

# Los nombres de parámetros pasan a las franjas verticales, como en la referencia.
# El contenido de los paneles y sus escalas no cambia.
p_L50 <- p_L50 + labs(y = NULL)
p_SR  <- p_SR  + labs(y = NULL)

p_management <-
  (p_L50 / p_SR) +
  plot_layout(
    guides = "collect",
    heights = c(1, 1)
  ) &
  theme(
    legend.position = "bottom"
  )

p_management

ggsave(
  filename = file.path(
    FIGDIR,
    "11_S6_management_fits.png"
  ),
  plot = p_management,
  width = 18*1.5,
  height = 11.5*1.5,
  units = "cm",
  dpi = 600,
  bg = "white"
)


# ======================================================================
# 31. EXPORTAR SENSIBILIDAD PARA ANEXO S6
# ======================================================================

write.csv(
  
  sensitivity_A,
  
  file.path(
    OUTDIR,
    "11_QC_ModelA_HAC_sensitivity.csv"
  ),
  
  row.names = FALSE
)


write.csv(
  
  sensitivity_B,
  
  file.path(
    OUTDIR,
    "11_QC_ModelB_HAC_sensitivity.csv"
  ),
  
  row.names = FALSE
)


write.csv(
  
  rho_table,
  
  file.path(
    OUTDIR,
    "11_QC_CAR1_rho.csv"
  ),
  
  row.names = FALSE
)


write.csv(
  
  ljung_table,
  
  file.path(
    OUTDIR,
    "11_S10_LjungBox.csv"
  ),
  
  row.names = FALSE
)


write.csv(
  
  bp_comparison,
  
  file.path(
    OUTDIR,
    "11_QC_BaiPerron_concordance.csv"
  ),
  
  row.names = FALSE
)


# ======================================================================
# 32. RESUMEN FINAL EN CONSOLA
# ======================================================================

cat(
  "\n\n====================================================\n"
)

cat(
  "ANÁLISIS FINAL DE MANEJO\n"
)

cat(
  "====================================================\n"
)


cat(
  "\nMODELO A - NIVEL\n"
)

print(
  level_results,
  n = Inf
)


cat(
  "\nMODELO B - NIVEL + TENDENCIA\n"
)

print(
  wald_B,
  n = Inf
)


cat(
  "\nSENSIBILIDAD HAC - MODELO A\n"
)

print(
  sensitivity_A,
  n = Inf,
  width = Inf
)


cat(
  "\nSENSIBILIDAD HAC - MODELO B\n"
)

print(
  sensitivity_B,
  n = Inf,
  width = Inf
)


cat(
  "\nCONCORDANCIA CON BAI-PERRON\n"
)

print(
  bp_nearest,
  n = Inf,
  width = Inf
)


cat(
  "\nTABLA 2\n"
)

print(
  table4_publication,
  n = Inf,
  width = Inf
)


cat(
  "\n====================================================\n"
)
# 33. RET sensitivity (additional level terms only)
x <- dat
x$RET_start <- as.numeric(x$time_decimal >= 2012.75)
# First post-RET observation: 2015-I; 2014-II has no linked estimate.
x$RET_end <- as.numeric(x$time_decimal >= 2014.75)
x$RET_pulse <- x$RET_start - x$RET_end
res <- list(); contrasts <- list()
for (y in c("L50","SR")) for (m in c("Nivel","Nivel + tendencia")) {
  terms <- c("Temp",paste0("I_",interventions$ID))
  if(m!="Nivel") terms <- c(terms,"time_c",paste0("P_",interventions$ID))
  fits <- lapply(list(AICc1=terms,AICc2=c(terms,"RET_pulse"),
                      AICc3=c(terms,"RET_start","RET_end")),
                 function(z) lm(reformulate(z,y),data=x,na.action=na.fail))
  stopifnot(length(unique(vapply(fits,nobs,numeric(1))))==1,
            all(vapply(fits,function(f) f$rank==ncol(model.matrix(f)),logical(1))))
  res[[length(res)+1L]] <- bind_rows(lapply(names(fits),function(k){
    f<-fits[[k]]; n<-nobs(f); q<-attr(logLik(f),"df")
    stopifnot(n>q+1)
    data.frame(Parameter=y,Model=m,Structure=k,n=n,k=q,
               AICc=AIC(f)+2*q*(q+1)/(n-q-1), BIC=BIC(f))
  }))
  for (pair in list(c(1,2),c(2,3),c(1,3))) {
    z<-anova(fits[[pair[1]]],fits[[pair[2]]])
    contrasts[[length(contrasts)+1L]] <- data.frame(Parameter=y,Model=m,
      Reduced=names(fits)[pair[1]],Full=names(fits)[pair[2]],F=z$F[2],p=z[["Pr(>F)"]][2])
  }
}

ret_long <- bind_rows(res)
ret_table <- pivot_wider(ret_long[c("Parameter","Model","Structure","AICc")],
                         names_from = Structure, values_from = AICc)
ret_contrasts <- bind_rows(contrasts)
write.csv(ret_table, file.path(OUTDIR,"11_S11_RET_sensitivity.csv"), row.names=FALSE)
write.csv(ret_long, file.path(OUTDIR,"11_QC_RET_AICc_long.csv"), row.names=FALSE)
write.csv(ret_contrasts, file.path(OUTDIR,"11_QC_RET_nested_tests.csv"), row.names=FALSE)

# 34. Figure 5: reuse the four fitted models
iv <- interventions %>% transmute(Tx = ID, time, season = Fecha)
mods <- c("Cambio de nivel", "Nivel + tendencia")
cols <- setNames(c("#0072B2", "#D55E00"), mods)
levels_terms <- paste0("I_", iv$Tx)
slope_terms <- paste0("P_", iv$Tx)

# 2. Extraer delta e IC95% nominal de ambos modelos.
#    El contraste conjunto del modelo B se calcula aparte.
fit_effects <- function(param, model) {
  fit <- get(paste0("mod_", if (model == mods[1]) "A" else "B", "_", param))
  ci <- confint(fit, parm = levels_terms, level = .95)
  cf <- coef(summary(fit))
  p_joint <- rep(NA_real_, nrow(iv))
  if (model == mods[2]) {
    for (i in seq_len(nrow(iv))) {
      idx <- c(levels_terms[i], slope_terms[i])
      b <- coef(fit)[idx]
      V <- vcov(fit)[idx, idx, drop = FALSE]
      F0 <- as.numeric(crossprod(b, solve(V, b)) / 2)
      p_joint[i] <- pf(F0, 2, df.residual(fit), lower.tail = FALSE)
    }
  }
  data.frame(
    parameter = param, model = model, Tx = iv$Tx,
    estimate = unname(coef(fit)[levels_terms]),
    lo = unname(ci[, 1]), hi = unname(ci[, 2]),
    p_delta = unname(cf[levels_terms, "Pr(>|t|)"]),
    p_joint = p_joint,
    stringsAsFactors = FALSE
  )
}

ef <- do.call(rbind, lapply(c("L50", "SR"), function(p)
  do.call(rbind, lapply(mods, function(m) fit_effects(p, m)))))
stopifnot(nrow(ef) == 16L, all(is.finite(ef$lo)), all(is.finite(ef$hi)))
ef$model <- factor(ef$model, levels = mods)
ef$parameter <- factor(ef$parameter, levels = c("L50", "SR"))
ef$y <- 5 - match(ef$Tx, iv$Tx) + ifelse(ef$model == mods[1], .13, -.13)
ef$excludes_zero <- ef$lo > 0 | ef$hi < 0

# 3. Panel A. Dos barras por intervención.
#    Ambas barras representan delta (cm), no gamma (cm/año).
#    Los puntos llenos indican IC95% individual que excluye cero.
theme_fig <- theme_bw(base_size = 11) +
  theme(panel.grid.major.x = element_line(colour = "grey92", linewidth = .35),
        axis.ticks.y = element_blank(),
        axis.text = element_text(colour = "black"),
        plot.title = element_text(size = 11, face = "plain"),
        plot.tag = element_text(face = "bold", size = 14),
        legend.position = "bottom",
        legend.title = element_blank(),
        # strip.background = element_rect(fill = "grey92", colour = NA),
        strip.text = element_text(size = 11))

pA <- ggplot(ef, aes(x = estimate, y = y, colour = model)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50",
             linewidth = .5) +
  geom_segment(aes(x = lo, xend = hi, yend = y), linewidth = .6) +
  geom_segment(aes(x = lo, xend = lo, y = y - .09, yend = y + .09),
               linewidth = .35) +
  geom_segment(aes(x = hi, xend = hi, y = y - .09, yend = y + .09),
               linewidth = .35) +
  geom_point(aes(fill = model), shape = 21, size = 2.4, stroke = .5, color = 1) +
  scale_colour_manual(values = cols, breaks = mods) +
  scale_fill_manual(values = cols, breaks = mods) +
  # scale_shape_manual(values = c("FALSE" = 1, "TRUE" = 16), guide = "none") +
  scale_y_continuous(breaks = 4:1, labels = iv$Tx, limits = c(.55, 4.45)) +
  facet_wrap(~parameter, nrow = 1, scales = "free_x",
             labeller = as_labeller(c(L50 = "L[50]", SR = "italic(SR)"),
                                    default = label_parsed)) +
  labs(title = NULL,
       x = "Cambio de nivel (cm)", y = NULL) +
  theme_fig

pA

# Breakpoint bands from script 09 (preserve provenance).
bp <- bp_L50 %>% transmute(
  model = factor(if_else(Formulacion == "Nivel", mods[1], mods[2]), levels = mods),
  y = if_else(Formulacion == "Nivel", 1, 2),
  tau, lo = ci_low, hi = ci_high, interval_source
)
bp$interval <- sprintf("%s: %.1f–%.1f",
  ifelse(grepl("Manual", bp$interval_source, ignore.case = TRUE), "Referencia", "IC95%"),
  bp$lo, bp$hi)
bp$label_x <- ifelse(bp$y == 2, pmax((bp$lo + bp$hi)/2, 2006.5), (bp$lo + bp$hi)/2)

# Comparación temporal: no se usa como prueba de causalidad.
pB <- ggplot(bp, aes(colour = model)) +
  geom_vline(data = iv, aes(xintercept = time), inherit.aes = FALSE,
             colour = "grey50", linetype = "dotted", linewidth = .55) +
  geom_rect(aes(xmin = lo, xmax = hi, ymin = y - .12, ymax = y + .12,
                fill = model), colour = NA, alpha = .13) +
  geom_segment(aes(x = lo, xend = hi, y = y, yend = y), linewidth = .8) +
  geom_segment(aes(x = lo, xend = lo, y = y - .06, yend = y + .06),
               linewidth = .55) +
  geom_segment(aes(x = hi, xend = hi, y = y - .06, yend = y + .06),
               linewidth = .55) +
  geom_point(aes(x = tau, y = y), shape = 18, size = 3) +
  geom_text(data = iv, aes(x = time, y = 2.53, label = Tx),
            inherit.aes = FALSE, colour = "grey30", size = 3.4) +
  geom_text(aes(x = tau, y = y - .24, label = sprintf("%.1f", tau)),
            size = 3.4) +
  geom_text(aes(x = label_x, y = y + .25, label = interval), size = 3.1) +
  scale_colour_manual(values = cols, guide = "none") +
  scale_fill_manual(values = cols, guide = "none") +
  scale_x_continuous(breaks = seq(2000, max(2025, ceiling(max(dat$time_decimal)/5)*5), 5), limits = c(1999, max(2025, ceiling(max(dat$time_decimal)))),
                     expand = expansion(mult = c(.01, .015))) +
  scale_y_continuous(breaks = 1:2, labels = c("Nivel", "Nivel +\ntendencia"),
                     limits = c(.5, 2.72)) +
  labs(title = NULL, x = NULL, y = NULL) +
  theme_fig

# 5. Figura final y tabla de control (p_delta y p_joint son distintos).
fig <- (pA / pB) +
  plot_layout(
    heights = c(1, 1),
    guides = "collect"
  ) +
  plot_annotation(tag_levels = "A") &
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.margin = margin(0, 0, 0, 0),
    legend.box.margin = margin(0, 0, 0, 0),
    plot.margin = margin(3, 4, 3, 4),
    plot.tag = element_text(
      face = "bold",
      size = 12
    )
  )

fig

ggsave(file.path(FIGDIR, "11_Figure5_management_concordance.png"),
       fig, width = 16*.9, height = 15*.9, units = "cm", dpi = 600, bg = "white")


# 35. Final tables and reproducible figures -----------------------------------
hac_table <- bind_rows(
  sensitivity_A %>% mutate(Modelo = "Nivel"),
  sensitivity_B %>% mutate(Modelo = "Nivel + tendencia")
) %>% select(Parametro, Modelo, everything())
write.csv(hac_table, file.path(OUTDIR, "11_S9_HAC_sensitivity.csv"), row.names = FALSE)
write.csv(ef, file.path(OUTDIR, "11_QC_Figure5_effects.csv"), row.names = FALSE)
write.csv(bp, file.path(OUTDIR, "11_QC_Figure5_breakpoints.csv"), row.names = FALSE)
saveRDS(fig, file.path(FIGDIR, "11_Figure5_management_concordance.rds"))
saveRDS(p_management, file.path(FIGDIR, "11_S6_management_fits.rds"))
write_xlsx(list(
  Table2 = table4_publication,
  S9_HAC = hac_table,
  S10_LjungBox = ljung_table,
  S11_RET = ret_table,
  QC_Table2_numeric = table4,
  QC_model_B_coefficients = coef_B,
  QC_RET_long = ret_long,
  QC_RET_nested_tests = ret_contrasts,
  QC_breakpoints = bp_L50,
  QC_concordance = bp_comparison,
  QC_Figure5_effects = ef,
  QC_Figure5_breakpoints = bp,
  QC_predictions = predictions,
  QC_settings = data.frame(setting = c("S6_graphical_band_level", "RET_start", "RET_end", "HAC_lags"),
    value = c("0.10 (historical)", "2012.75", "2014.75", "1,2,4"))
), file.path(OUTDIR, "11_management_results.xlsx"))
