# ==============================================================================
# FIGURA 4 — VARIACIÓN ESTACIONAL DE LA SELECTIVIDAD
# Comparaciones intraanuales pareadas de L50 y SR
# ==============================================================================

rm(list = ls()); gc(reset = TRUE)

library(readxl)
library(writexl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

# 1. DIRECTORIOS Y ARCHIVOS ----------------------------------------------------

cin_int   <- "output/"
cout_data <- "output/"
cout_fig  <- "output/"

FILE  <- file.path(cin_int, "07_S3_selectivity_estimates_diagnostics.xlsx")
SHEET <- "estimates_diagnostics"

for (d in c(cout_data, cout_fig)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# 2. CONFIGURACIÓN -------------------------------------------------------------

# Años de transición del manuscrito (script 09).
# Revisar estos cortes si se actualiza el análisis de cambios estructurales.
exclude_years <- c(2004L, 2016L)
YEAR_START <- 1996L
ALPHA <- 0.05
FIG_DPI <- 600

pal_season <- c(
  "I"  = "#E76F85",
  "II" = "#0072B2"
)

# 3. PREPARACIÓN DE LOS DATOS --------------------------------------------------

if (!file.exists(FILE)) stop("Missing input file: ", FILE)

dat <- readxl::read_excel(FILE, sheet = SHEET)
required <- c("Year", "Temp", "L50", "SR", "accepted")
if (!all(required %in% names(dat))) {
  stop("Missing columns: ", paste(setdiff(required, names(dat)), collapse = ", "))
}

# No se fija el último año: las nuevas temporadas aceptadas se incorporan.
data_season <- dat %>%
  filter(
    tolower(trimws(as.character(accepted))) %in% c("true", "t", "1"),
    Year >= YEAR_START,
    !Year %in% exclude_years,
    Temp %in% c("I", "II")
  ) %>%
  select(Year, Temp, L50, SR) %>%
  mutate(
    Regime = case_when(
      Year < exclude_years[1] ~ "R1",
      Year < exclude_years[2] ~ "R2",
      TRUE ~ "R3"
    ),
    Regime = factor(Regime, levels = c("R1", "R2", "R3"))
  ) %>%
  arrange(Year, Temp)

# Verificar que exista una sola estimación por año y temporada.
duplicates <- data_season %>%
  count(Year, Temp) %>%
  filter(n > 1)

if (nrow(duplicates) > 0) {
  stop("Existen estimaciones duplicadas por año y temporada.")
}
if (!all(c("I", "II") %in% data_season$Temp)) {
  stop("Se requieren observaciones de ambas temporadas.")
}

# 4. FUNCIÓN PARA CONSTRUIR CADA PANEL -----------------------------------------

make_season_panel <- function(data,
                              parameter,
                              y_lab,
                              panel_tag) {
  
  # ---------------------------------------------------------------------------
  # 4.1. Pares intraanuales válidos
  # ---------------------------------------------------------------------------
  
  paired <- data %>%
    transmute(
      Year,
      Regime,
      Temp,
      Value = .data[[parameter]]
    ) %>%
    pivot_wider(
      names_from = Temp,
      values_from = Value
    ) %>%
    filter(
      is.finite(I),
      is.finite(II)
    ) %>%
    mutate(
      Delta = I - II
    ) %>%
    arrange(Year)
  
  n_pairs <- nrow(paired)
  
  if (n_pairs < 3) {
    stop("Número insuficiente de pares para ", parameter)
  }
  
  # ---------------------------------------------------------------------------
  # 4.2. Wilcoxon pareado y estimador de Hodges-Lehmann
  # ---------------------------------------------------------------------------
  
  test <- wilcox.test(
    paired$Delta,
    mu = 0,
    alternative = "two.sided",
    conf.int = TRUE,
    conf.level = 0.95,
    exact = FALSE
  )
  
  HL <- unname(test$estimate)
  
  CI_lower <- test$conf.int[1]
  CI_upper <- test$conf.int[2]
  
  p_value <- test$p.value

  kw <- kruskal.test(Delta ~ Regime, data = paired)
  heterogeneity <- kw$p.value < ALPHA
  by_regime <- paired %>%
    group_by(Regime) %>%
    group_modify(~ {
      if (nrow(.x) < 3L || all(.x$Delta == 0)) {
        return(tibble(n_pairs = nrow(.x), HL = NA_real_,
                      CI_lower = NA_real_, CI_upper = NA_real_,
                      V = NA_real_, p_value = NA_real_))
      }
      w <- wilcox.test(.x$Delta, mu = 0, alternative = "two.sided",
                       conf.int = TRUE, conf.level = 0.95, exact = FALSE)
      tibble(n_pairs = nrow(.x), HL = unname(w$estimate),
             CI_lower = w$conf.int[1], CI_upper = w$conf.int[2],
             V = unname(w$statistic), p_value = w$p.value)
    }) %>%
    ungroup() %>%
    mutate(Parameter = parameter, .before = 1)

  
  # ---------------------------------------------------------------------------
  # 4.3. Etiqueta estadística
  # ---------------------------------------------------------------------------
  
  p_label <- ifelse(
    p_value < 0.001,
    "p < 0.001",
    sprintf("p = %.3f", p_value)
  )
  
  stat_label <- paste0(
    sprintf(
      "HL \u0394 = %.2f cm [%.2f, %.2f]",
      HL, CI_lower, CI_upper
    ),
    "\n",
    p_label,
    "; n = ",
    n_pairs
  )
  
  if (heterogeneity) {
    warning(parameter, ": diferencias heterogéneas entre regímenes; consultar los contrastes por régimen.")
    stat_label <- paste0("Contrastes por régimen: Tabla S8\n",
                         "n = ", n_pairs)
  }


  set.seed(123)
  
  paired <- paired %>%
    mutate(
      jitter_x = runif(
        n(),
        min = -0.075,
        max =  0.075
      )
    )
  
  plot_data <- paired %>%
    select(Year, I, II, jitter_x) %>%
    pivot_longer(
      cols = c(I, II),
      names_to = "Temp",
      values_to = "Value"
    ) %>%
    mutate(
      Temp = factor(
        Temp,
        levels = c("I", "II")
      ),
      x_center = as.numeric(Temp),
      x_point = x_center + jitter_x
    )
  
  # ---------------------------------------------------------------------------
  # 4.5. Figura
  # ---------------------------------------------------------------------------
  
  p <- ggplot(plot_data) +
    
    # Líneas que conectan observaciones del mismo año
    geom_line(
      aes(
        x = x_point,
        y = Value,
        group = Year
      ),
      colour = "grey70",
      linewidth = 0.45,
      alpha = 0.85
    ) +
    
    # Distribución por temporada
    geom_boxplot(
      aes(
        x = x_center,
        y = Value,
        group = Temp,
        fill = Temp
      ),
      width = 0.48,
      alpha = 0.25,
      colour = "black",
      linewidth = 0.55,
      outlier.shape = NA
    ) +
    
    # Observaciones individuales
    geom_point(
      aes(
        x = x_point,
        y = Value,
        fill = Temp
      ),
      shape = 21,
      size = 2.8,
      stroke = 0.45,
      colour = "black",
      alpha = 0.95
    ) +
    
    scale_fill_manual(
      values = pal_season
    ) +
    
    scale_x_continuous(
      breaks = c(1, 2),
      labels = c(
        "I Temporada",
        "II Temporada"
      ),
      limits = c(0.65, 2.35),
      expand = expansion(mult = 0)
    ) +
    
    scale_y_continuous(
      expand = expansion(
        mult = c(0.05, 0.08)
      )
    ) +
    
    labs(
      x = NULL,
      y = y_lab,
      subtitle = stat_label,
      tag = panel_tag
    ) +
    
    theme_classic(base_size = 12) +
    
    theme(
      legend.position = "none",
      
      axis.text = element_text(
        colour = "black",
        size = 10
      ),
      
      axis.title.y = element_text(
        colour = "black",
        size = 11
      ),
      
      axis.line = element_line(
        colour = "black",
        linewidth = 0.55
      ),
      
      plot.subtitle = element_text(
        size = 10,
        hjust = 0.5,
        lineheight = 1.1
      ),
      
      plot.tag = element_text(
        face = "bold",
        size = 13
      ),
      
      plot.margin = margin(
        8, 8, 8, 8
      )
    )
  
  return(
    list(
      plot = p,
      paired = paired,
      by_regime = by_regime,
      statistics = tibble(
        Parameter = parameter,
        n_pairs = n_pairs,
        HL = HL,
        CI_lower = CI_lower,
        CI_upper = CI_upper,
        V = unname(test$statistic),
        p_value = p_value,
        H = unname(kw$statistic),
        df = unname(kw$parameter),
        p_KW = kw$p.value
      )
    )
  )
}

# 5. CONSTRUIR LOS PANELES ------------------------------------------------------

res_plot_L50 <- make_season_panel(
  data = data_season,
  parameter = "L50",
  y_lab = expression(L[50] ~ "(cm)"),
  panel_tag = "A"
)

res_plot_SR <- make_season_panel(
  data = data_season,
  parameter = "SR",
  y_lab = expression(SR ~ "(cm)"),
  panel_tag = "B"
)

# 6. FIGURA FINAL --------------------------------------------------------------

Fig4_seasonal <-
  res_plot_L50$plot |
  res_plot_SR$plot

Fig4_seasonal

# 7. TABLA S8 Y CONTROL DE CALIDAD ---------------------------------------------

seasonal_statistics <- bind_rows(
  res_plot_L50$statistics,
  res_plot_SR$statistics
)

# Los promedios descriptivos utilizan TODAS las estimaciones disponibles
# de cada temporada, no únicamente las observaciones pareadas.
means_by_regime <- data_season %>%
  pivot_longer(c(L50, SR), names_to = "Parameter", values_to = "Value") %>%
  filter(is.finite(Value)) %>%
  group_by(Parameter, Regime, Temp) %>%
  summarise(n = n(), Mean = mean(Value), .groups = "drop")

paired_data <- bind_rows(
  res_plot_L50$paired %>% mutate(Parameter = "L50", .before = 1),
  res_plot_SR$paired %>% mutate(Parameter = "SR", .before = 1)
) %>% select(Parameter, Year, Regime, I, II, Delta)

contrasts_by_regime <- bind_rows(
  res_plot_L50$by_regime,
  res_plot_SR$by_regime
)

means_publication <- means_by_regime %>%
  select(Parameter, Regime, Temp, Mean) %>%
  pivot_wider(names_from = Temp, values_from = Mean) %>%
  mutate(Mean_I_II = sprintf("%.2f - %.2f", I, II)) %>%
  select(Parameter, Regime, Mean_I_II) %>%
  pivot_wider(names_from = Regime, values_from = Mean_I_II)

# Formato idéntico a Tabla S8; los valores numéricos completos se guardan
# por separado. Si KW es significativo, reemplazar el contraste común
# por los contrastes específicos (no reportar un efecto común inferencial).
Table_S8 <- seasonal_statistics %>%
  left_join(means_publication, by = "Parameter") %>%
  transmute(
    Parameter, R1, R2, R3,
    `HLΔ [IC95%]` = ifelse(p_KW < ALPHA, "Por régimen (QC)",
      sprintf("%.2f [%.2f, %.2f]", HL, CI_lower, CI_upper)),
    pW = ifelse(p_KW < ALPHA, NA_character_, sprintf("%.3f", p_value)),
    pKW = sprintf("%.3f", p_KW)
  )

names(Table_S8)[1:4] <- c("Parámetro", "R1 (I-II)", "R2 (I-II)", "R3 (I-II)")

print(Table_S8)
print(seasonal_statistics)
print(means_by_regime)

if (any(seasonal_statistics$p_KW < ALPHA)) {
  message("Consultar contrastes_by_regime: la Tabla S8 requiere revisión por heterogeneidad.")
}

# 8. EXPORTACIÓN ---------------------------------------------------------------

write.csv(Table_S8, file.path(cout_data, "10_S8_seasonal_variability.csv"),
          row.names = FALSE, na = "")

write.csv(seasonal_statistics,
          file.path(cout_data, "10_QC_seasonal_statistics.csv"),
          row.names = FALSE)

write.csv(means_by_regime,
          file.path(cout_data, "10_QC_seasonal_regime_means.csv"),
          row.names = FALSE)

write_xlsx(
  list(
    S8_seasonal_variability = Table_S8,
    S8_numeric = seasonal_statistics,
    means_by_regime = means_by_regime,
    paired_data = paired_data,
    contrasts_by_regime = contrasts_by_regime
  ),
  file.path(cout_data, "10_seasonal_variability_results.xlsx")
)

ggsave(
  filename = file.path(cout_fig, "10_Figure4_seasonal_selectivity.png"),
  plot = Fig4_seasonal,
  width = 17,
  height = 11,
  units = "cm",
  dpi = FIG_DPI,
  bg = "white"
)

# Guardar el objeto ggplot/patchwork editable junto al PNG.
saveRDS(Fig4_seasonal,
        file.path(cout_fig, "10_Figure4_seasonal_selectivity.rds"))
