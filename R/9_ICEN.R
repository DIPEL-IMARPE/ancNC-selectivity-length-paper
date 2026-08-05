#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Codigo para análisis de selectividad      #
# con categorización del ICEN                            #
#                                                        # 
#                                                        #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)


# dependencias ------------------------------------------------------------
library(readxl) ; library(dplyr) ; library(cowplot)
library(ggplot2) ; library(tidyr) ; library(car)
library(patchwork); library(tseries) ; library(readr)

# directory ---------------------------------------------------------------
cin         <- "input/"
cout_data   <- "output/data/"
cout_fig    <- "output/figures/"
file_par    <- "R4_pars_selec_anc_temporada_logistic.xlsx"
file_valor  <- "ICEN.txt"
lags        <- 1:6

# code --------------------------------------------------------------------

datos <- read_excel(paste0(cout_data, file_par))
datos <- datos[datos$fit_comment == "OK",]
datos <- datos[datos$Year >= 1996,]

datos$Year_graphic <- ifelse(datos$Temp == "I", 
                             datos$Year + 0.25, 
                             datos$Year + 0.75)

datos$L50_regimen <- 
  ifelse(datos$Year >= 1996 & datos$Year <= 2001, 1,
         ifelse(datos$Year >= 2002 & datos$Year <= 2016.75, 2, 3))
datos$SR_regimen <- 
  ifelse(datos$Year >= 1996 & datos$Year <= 2003, 1,
         ifelse(datos$Year >= 2004 & datos$Year <= 2017.75, 2, 3))

datos$Temp <- as.factor(datos$Temp)

######Estandarización de L50 y SR por régimen para analizar evolución intraanual
# L50 ---------------------------------------------------------------------

medias_por_regimen <- datos %>%
  group_by(L50_regimen) %>%
  summarise(media_regimen_L50 = mean(L50, na.rm = TRUE),
            sd_regimen_L50 = sd(L50, na.rm = TRUE))

datos <- datos %>%
  left_join(medias_por_regimen, by = "L50_regimen")

datos$est_L50 <- (datos$L50 - datos$media_regimen_L50)/datos$sd_regimen_L50
# SR ----------------------------------------------------------------------

medianas_por_regimen1 <- datos %>%
  group_by(SR_regimen) %>%
  summarise(mediana_regimen_SR = median(SR, na.rm = TRUE), 
            Q1 = quantile(SR, 0.25, na.rm = TRUE),
            Q3 = quantile(SR, 0.75, na.rm = TRUE))

datos <- datos %>%
  left_join(medianas_por_regimen1, by = "SR_regimen")

datos$est_SR <- (datos$SR - datos$mediana_regimen_SR) / (datos$Q3 - datos$Q1)

# ICEN --------------------------------------------------------------------

Valores <- read_table(paste0(cin, file_valor), 
                      col_types = cols(yy = col_double(),
                                       mm = col_double(),
                                       ICEN = col_double()))

Valores <- Valores %>%
  arrange(yy, mm)

for (l in lags) {
  Valores[[paste0("ICEN_lag", l)]] <- dplyr::lag(Valores$ICEN, l)
}

data_final <- datos %>%
  left_join(Valores,
            by = c("Year" = "yy",
                   "Month" = "mm"))

# categoria ---------------------------------------------------------------

clasificar_icen <- function(x) {
  cut(
    x,
    breaks = c(-Inf, -1.4, -1.2, -1.0, 0.4, 1.0, 1.7, 3.0, Inf),
    labels = c("f_f","f_m","f_d","n","c_d","c_m","c_f","c_e"),
    right = TRUE
  )
}

clasificar_3cat <- function(x) {
  ifelse(is.na(x), NA,
         ifelse(grepl("^c", x), "c",
                ifelse(grepl("^f", x), "f", "n")))
}

####base
data_final$icenC  <- clasificar_icen(data_final$ICEN)
data_final$icenC3 <- clasificar_3cat(data_final$icenC)

####lag

for (l in lags) {
  
  var_icen   <- paste0("ICEN_lag", l)
  var_cat    <- paste0("icenC_lag", l)
  var_cat3   <- paste0("icenC3_lag", l)
  
  # 8 categorías
  data_final[[var_cat]] <- clasificar_icen(data_final[[var_icen]])
  
  # 3 categorías
  data_final[[var_cat3]] <- clasificar_3cat(data_final[[var_cat]])
}

# grafica_ICEN-----------------------------------------------------------------

# etiquetas ---------------------------------------------------------------

set_levels_icen <- function(x) {
  factor(x, levels = c("c_e","c_f","c_m","c_d","n","f_d","f_m","f_f"))
}

set_levels_icen3 <- function(x) {
  factor(x, levels = c("c","n","f"))
}

resumen_L50 <- function(data, var_grupo) {
  data %>%
    filter(!is.na(.data[[var_grupo]])) %>%
    group_by(.data[[var_grupo]]) %>%
    summarise(
      n = sum(!is.na(est_L50)),
      y_pos = max(est_L50, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(y_pos = y_pos * 1.15)
}

# ---------------------------
# 3. Aplicar niveles (factores)
# ---------------------------

# base
data_final$icenC  <- set_levels_icen(data_final$icenC)
data_final$icenC3 <- set_levels_icen3(data_final$icenC3)

# lags
for (l in lags) {
  data_final[[paste0("icenC_lag", l)]]  <- set_levels_icen(data_final[[paste0("icenC_lag", l)]])
  data_final[[paste0("icenC3_lag", l)]] <- set_levels_icen3(data_final[[paste0("icenC3_lag", l)]])
}

# ---------------------------
# 4. Generar resúmenes L50
# ---------------------------

# base
datos_L50   <- resumen_L50(data_final, "icenC")
datos_L50_1 <- resumen_L50(data_final, "icenC3")

# lags (guardado en lista)
resultados_L50 <- list()

for (l in lags) {
  
  resultados_L50[[paste0("icenC_lag", l)]]  <- resumen_L50(data_final, paste0("icenC_lag", l))
  resultados_L50[[paste0("icenC3_lag", l)]] <- resumen_L50(data_final, paste0("icenC3_lag", l))
}

# colores -----------------------------------------------------------------
colores_8 <- c(
  "c_e" = "#7f0000",
  "c_f" = "#b30000",
  "c_m" = "#e34a33",
  "c_d" = "#fc8d59",
  "n"   = "grey70",
  "f_d" = "#74a9cf",
  "f_m" = "#2b8cbe",
  "f_f" = "#08306b"
)

colores_3 <- c(
  "c" = "#e34a33",
  "n" = "grey70",
  "f" = "#2b8cbe"
)

labels_icen <- c(
  "c_e" = "Cálido\nextremo",
  "c_f" = "Cálido\nfuerte",
  "c_m" = "Cálido\nmoderado",
  "c_d" = "Cálido\ndébil",
  "n"   = "Neutro",
  "f_d" = "Frío\ndébil",
  "f_m" = "Frío\nmoderado",
  "f_f" = "Frío\nfuerte"
)

labels_icen3 <- c(
  "c" = "Cálido",
  "n" = "Neutro",
  "f" = "Frío"
)

# grafica -----------------------------------------------------------------

plot_L50_icen <- function(data, var_x, datos_resumen, colores, titulo = NULL, xlab = NULL) {
  # detectar tipo de variable
  etiquetas <- if (grepl("icenC3", var_x)) {
    labels_icen3
  } else {
    labels_icen
  }
  ggplot(data %>% dplyr::filter(!is.na(.data[[var_x]])), 
         aes(x = .data[[var_x]], y = est_L50, fill = .data[[var_x]])) + 
    
    geom_boxplot(width = 0.2, alpha = 0.8,outlier.shape = NA) +
    geom_violin(trim = FALSE, alpha = 0.3, color = NA) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black", 
               linewidth = 0.5) +
    # puntos
    geom_jitter(aes(color = .data[[var_x]]),
                width = 0.08, size = 1.5, alpha = 0.6) +
    scale_color_manual(values = colores) +
    scale_fill_manual(values = colores) +
    scale_x_discrete(labels = etiquetas) +
    
    labs(
      title = titulo,
      x = xlab,
      y = "L50 (cm)"
    ) +
    
    theme_bw() +
    theme(
      axis.line = element_line(color = "black"),  
      axis.text.x = element_text( hjust = 0.5, vjust = 0.5, size = 9),
      axis.title = element_text(face = "bold"),
      axis.text.y = element_text(size = 8),
      panel.border = element_rect(color = "black", fill = NA),
      plot.tag = element_text(size = 12, face = "bold"),
      plot.tag.position = c(0.02, 0.98),
      panel.grid = element_blank(), 
      legend.position = "none"
    )
}


# code --------------------------------------------------------------------

Icen7_L50 <- plot_L50_icen(
  data_final, "icenC", datos_L50, colores_8,
  titulo = "Parámetro VS 8 categorías") 

Icen7_L50

icen3_L50 <- plot_L50_icen(
  data_final, "icenC3", datos_L50_1, colores_3,
  titulo = "Parámetro VS 3 categorías"
)

Cat_L50 <- Icen7_L50 / icen3_L50
Cat_L50


plots_lag <- list()

for (l in lags) {
  
  var1 <- paste0("icenC_lag", l)
  var2 <- paste0("icenC3_lag", l)
  
  datos1 <- resultados_L50[[var1]]
  datos2 <- resultados_L50[[var2]]
  
  p1 <- plot_L50_icen(
    data_final, var1, datos1, colores_8,
    titulo = paste0("L50 vs ICEN (lag ", l, " meses)"),
    xlab = paste0("ICEN lag ", l)
  )
  
  p2 <- plot_L50_icen(
    data_final, var2, datos2, colores_3,
    xlab = paste0("ICEN lag ", l)
  )
  
  plots_lag[[paste0("lag", l)]] <- p1 | p2
}

plots_lag$lag1
plots_lag$lag2
plots_lag$lag3
plots_lag$lag4
plots_lag$lag5
plots_lag$lag6

# pruebas -----------------------------------------------------------------

shapiro_L50 <- shapiro.test(datos$est_L50) #p>0.05, si hay normalidad
shapiro_L50
# anova - L50 -------------------------------------------------------------------

vars_modelo <- c(
  "icenC",
  "icenC3",
  paste0("icenC_lag", lags),
  paste0("icenC3_lag", lags)
)


resumen_p <- data.frame(
  variable = character(),
  p_value = numeric(),
  stringsAsFactors = FALSE
)


#v = vars_modelo[11]

for (v in vars_modelo) {
  
  modelo <- aov(as.formula(paste("est_L50 ~", v)), data = data_final)
  p_val <- summary(modelo)[[1]][["Pr(>F)"]][1]
  
  resumen_p <- rbind(resumen_p,
                     data.frame(variable = v, p_value = p_val))
}

resumen_p

resumen_p$p_adj <- p.adjust(resumen_p$p_value, method = "BH")

resumen_p$signif <- ifelse(resumen_p$p_adj < 0.05, "Sí", "No")

resumen_p


# SR ----------------------------------------------------------------------

resumen_SR <- function(data, var_grupo) {
  data %>%
    filter(!is.na(.data[[var_grupo]])) %>%
    group_by(.data[[var_grupo]]) %>%
    summarise(
      n = sum(!is.na(est_SR)),
      y_pos = max(est_SR, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(y_pos = y_pos * 1.15)
}

# ---------------------------
# 4. Generar resúmenes SR
# ---------------------------

# base
datos_SR   <- resumen_SR(data_final, "icenC")
datos_SR_1 <- resumen_SR(data_final, "icenC3")

# lags (guardado en lista)
resultados_SR <- list()

for (l in lags) {
  
  resultados_SR[[paste0("icenC_lag", l)]]  <- resumen_SR(data_final, paste0("icenC_lag", l))
  resultados_SR[[paste0("icenC3_lag", l)]] <- resumen_SR(data_final, paste0("icenC3_lag", l))
}

# grafica -----------------------------------------------------------------

plot_SR_icen <- function(data, var_x, datos_resumen, colores, titulo = NULL, xlab = NULL) {
  etiquetas <- if (grepl("icenC3", var_x)) {
    labels_icen3
  } else {
    labels_icen
  }
  ggplot(data %>% dplyr::filter(!is.na(.data[[var_x]])), 
         aes(x = .data[[var_x]], y = est_SR, fill = .data[[var_x]])) + 
    
    geom_boxplot(width = 0.2, alpha = 0.8, outlier.shape = NA) +
    geom_violin(trim = FALSE, alpha = 0.3, color = NA) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black", 
               linewidth = 0.5) +
    geom_jitter(aes(color = .data[[var_x]]),
                width = 0.08, size = 1.5, alpha = 0.6) +
    scale_color_manual(values = colores) +
    scale_fill_manual(values = colores) +
    scale_x_discrete(labels = etiquetas) +
    
    labs(
      title = titulo,
      x = xlab,
      y = "SR (cm)"
    ) +
    
    theme_bw() +
    theme(
      axis.line = element_line(color = "black"),  
      axis.text.x = element_text(hjust = 0.5, vjust = 0.5, size = 9),
      axis.title = element_text(face = "bold"),
      axis.text.y = element_text(size = 8),
      panel.border = element_rect(color = "black", fill = NA),
      plot.tag = element_text(size = 12, face = "bold"),
      plot.tag.position = c(0.02, 0.98),
      panel.grid = element_blank(), 
      legend.position = "none"
    )
}


# code --------------------------------------------------------------------

Icen7_SR <- plot_SR_icen(
  data_final, "icenC", datos_SR, colores_8
) + coord_cartesian(ylim = c(-2, 3))  # ajusta estos valores a tu gusto

icen3_SR <- plot_SR_icen(
  data_final, "icenC3", datos_SR_1, colores_3
)

Cat_SR <- Icen7_SR/ icen3_SR
Cat_SR

# -------------------------------------------------------------------------

combined <- Cat_L50 | Cat_SR + plot_layout(heights = c(1, 1))
combined

fileName = paste("ICEN_L50_SR")
dev.copy(png, filename = file.path(cout_fig, paste0(fileName,".png")),
         width = 2700, height = 1800, res = 300)
dev.off()

# -------------------------------------------------------------------------


plots_lag <- list()

for (l in lags) {
  
  var1 <- paste0("icenC_lag", l)
  var2 <- paste0("icenC3_lag", l)
  
  datos1 <- resultados_SR[[var1]]
  datos2 <- resultados_SR[[var2]]
  
  p1 <- plot_SR_icen(
    data_final, var1, datos1, colores_8,
    titulo = paste0("SR vs ICEN (lag ", l, " meses)"),
    xlab = paste0("ICEN lag ", l)
  )
  
  p2 <- plot_SR_icen(
    data_final, var2, datos2, colores_3,
    xlab = paste0("ICEN lag ", l)
  )
  
  plots_lag[[paste0("lag", l)]] <- p1 | p2
}

plots_lag$lag3
plots_lag$lag4
plots_lag$lag5
plots_lag$lag6

# pruebas -----------------------------------------------------------------

shapiro_SR <- shapiro.test(datos$est_SR) #p>0.05, si hay
shapiro_SR

# Kruskal - SR -------------------------------------------------------------------

vars_modelo <- c(
  "icenC",
  "icenC3",
  paste0("icenC_lag", lags),
  paste0("icenC3_lag", lags)
)

resumen_kw <- data.frame(
  variable = character(),
  p_value = numeric(),
  stringsAsFactors = FALSE
)

for (v in vars_modelo) {
  
  formula <- as.formula(paste("est_SR ~", v))
  
  modelo <- kruskal.test(formula, data = data_final)
  
  p_val <- modelo$p.value
  
  resumen_kw <- rbind(resumen_kw,
                      data.frame(variable = v, p_value = p_val))
}

resumen_kw

resumen_kw$p_adj <- p.adjust(resumen_kw$p_value, method = "BH")

resumen_kw$signif <- ifelse(resumen_kw$p_adj < 0.05, "Sí", "No")

resumen_kw


# Regresión lineal L50 ~ ICEN continuo ------------------------------------
vars_icen_cont <- c("ICEN", paste0("ICEN_lag", lags))

resumen_reg_L50 <- data.frame(
  variable  = character(),
  beta      = numeric(),
  p_value   = numeric(),
  r2        = numeric(),
  stringsAsFactors = FALSE
)

for (v in vars_icen_cont) {
  formula <- as.formula(paste("est_L50 ~", v))
  modelo  <- lm(formula, data = data_final)
  s       <- summary(modelo)
  
  beta  <- coef(s)[2, 1]
  p_val <- coef(s)[2, 4]
  r2    <- s$r.squared
  
  resumen_reg_L50 <- rbind(resumen_reg_L50,
                           data.frame(variable = v, beta = beta,
                                      p_value = p_val, r2 = r2))
}

resumen_reg_L50$p_adj  <- p.adjust(resumen_reg_L50$p_value, method = "BH")
resumen_reg_L50$signif <- ifelse(resumen_reg_L50$p_adj < 0.05, "Sí", "No")
resumen_reg_L50

# Regresión SR ~ ICEN continuo (con Spearman si no hay normalidad) ---------
resumen_reg_SR <- data.frame(
  variable  = character(),
  rho       = numeric(),
  p_value   = numeric(),
  stringsAsFactors = FALSE
)

for (v in vars_icen_cont) {
  test <- cor.test(data_final$est_SR, data_final[[v]],
                   method = "spearman", use = "complete.obs")
  
  resumen_reg_SR <- rbind(resumen_reg_SR,
                          data.frame(variable = v,
                                     rho     = test$estimate,
                                     p_value = test$p.value))
}

resumen_reg_SR$p_adj  <- p.adjust(resumen_reg_SR$p_value, method = "BH")
resumen_reg_SR$signif <- ifelse(resumen_reg_SR$p_adj < 0.05, "Sí", "No")
resumen_reg_SR

