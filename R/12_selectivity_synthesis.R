# ==============================================================================
# 12. SELECTIVITY SYNTHESIS — FIGURE 6
# Original four-panel analysis; standardized inputs and outputs.
# Run from project root using source("R/12_selectivity_synthesis.R").
# ==============================================================================
rm(list = ls()); gc(reset = TRUE)
library(readxl)
library(ggplot2)
library(dplyr)
library(tidyr)
library(patchwork)

# 0. LECTURA DE BASES DEL PROYECTO ---------------------------------------------
# Ejecutar desde el proyecto .Rproj (o desde su carpeta R/).
# No requiere objetos previos en el Global Environment ni rutas absolutas.

find_project_root <- function(start = getwd()) {
  path <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    if (dir.exists(file.path(path, "input")) &&
        dir.exists(file.path(path, "output"))) {
      return(path)
    }
    parent <- dirname(path)
    if (identical(parent, path)) {
      stop("Ejecutar desde la raíz de ancNC-selectivity-length-paper.")
    }
    path <- parent
  }
}

root <- find_project_root()

cin <- file.path(root, "input")
cin_results <- file.path(root, "output")
cout_fig <- cin_results

dir.create(cout_fig, recursive = TRUE, showWarnings = FALSE)

file_sel <- file.path(cin_results, "07_S3_selectivity_estimates_diagnostics.xlsx")
file_trend <- file.path(cin_results, "08_S4_common_temporal_trends.csv")
file_dc <- file.path(cin, "fleet_spatial_indicators.csv")
file_survey <- file.path(cin, "survey_length.csv")

read_input <- function(path, required) {
  if (!file.exists(path)) {
    stop("No se encontró el archivo: ", path)
  }
  x <- read.csv(
    path,
    check.names = FALSE,
    stringsAsFactors = FALSE,
    fileEncoding = "UTF-8"
  )
  missing <- setdiff(required, names(x))
  if (length(missing) > 0) {
    stop("Columnas ausentes en ", basename(path), ": ",
         paste(missing, collapse = ", "))
  }
  x
}

year_min <- 1996L
year_max <- 2024L # Change only when extending the manuscript study period.
exclude_years <- c(2004L, 2016L)

# A y B: estimaciones aceptadas del análisis principal.
# 2000-II se excluye de selectividad al no estar aceptada.
if (!file.exists(file_sel)) stop("Missing input: ", file_sel)
sel_raw <- read_excel(file_sel, sheet = "estimates_diagnostics")
required_sel <- c("Year", "Temp", "Temp_label", "Survey", "accepted", "L50")
if (!all(required_sel %in% names(sel_raw))) {
  stop("Missing columns: ", paste(setdiff(required_sel, names(sel_raw)), collapse = ", "))
}
sel <- sel_raw %>%
  filter(
    as.logical(accepted),
    Year >= year_min,
    Year <= year_max,
    Temp %in% c("I", "II"),
    is.finite(L50)
  ) %>%
  mutate(
    time = Year + if_else(Temp == "I", 0.25, 0.75)
  ) %>%
  arrange(time)

if (anyDuplicated(sel[c("Year", "Temp")])) {
  stop("Estimaciones duplicadas de L50 por año y temporada.")
}

# Pendiente común: cargar el resultado del análisis temporal principal.
tab_trend <- read_input(
  file_trend,
  c("Parameter", "Common Sen slope (cm yr-1)")
)

slope_L50 <- tab_trend[["Common Sen slope (cm yr-1)"]][
  tab_trend$Parameter == "L50"
]

if (length(slope_L50) != 1L || !is.finite(slope_L50)) {
  stop("No se encontró una pendiente común válida para L50.")
}

# C: distancia de operación a la costa (millas náuticas).
# Se mantiene 2000-II. PE (I-II) y 2023-I no se incorporan.
# Las temporadas no comparables 2014-II y 2017-II se excluyen.
# Se limita la serie a 2000–2024 (2025-I fuera del estudio).
dc <- read_input(file_dc, c("temp", "DC")) %>%
  select(temp, DC) %>%
  filter(
    grepl("^[0-9]{4}_(I|II)$", temp),
    !temp %in% c("2014_II", "2017_II", "2023_I"),
    is.finite(DC)
  ) %>%
  mutate(
    Year = as.integer(substr(temp, 1, 4)),
    Temp = sub("^[0-9]{4}_", "", temp),
    time = Year + if_else(Temp == "I", 0.25, 0.75)
  ) %>%
  filter(Year >= 2000L, Year <= year_max) %>%
  arrange(time)



if (anyDuplicated(dc[c("Year", "Temp")])) {
  stop("Temporadas duplicadas en los indicadores espaciales.")
}

# D: composición de tallas original de los cruceros acústicos,
# sin proyección al inicio de la pesca.
# Juveniles = 100 * sum(N_l para l < 12 cm) / sum(N_l).
# El denominador considera todas las clases de 2 a 20 cm.
survey_raw <- read_input(file_survey, c("name", "type"))

size_cols <- grep("^N[0-9]+(\\.[0-9]+)?$",
                  names(survey_raw), value = TRUE)

sizes <- as.numeric(sub("^N", "", size_cols))
size_cols <- size_cols[sizes >= 2 & sizes <= 20]
sizes <- as.numeric(sub("^N", "", size_cols))

if (!setequal(sizes, seq(2, 20, by = 0.5))) {
  stop("No están completas las clases de talla acústicas de 2 a 20 cm.")
}

juv_cols <- size_cols[sizes < 12]

# El asterisco del código del crucero indica una proyección.
# Se retira únicamente para identificar el crucero original.
survey_raw$survey_id <- trimws(survey_raw$name)

survey_links <- sel %>%
  transmute(
    Year, Temp, Survey,
    survey_id = trimws(sub("\\*+$", "", trimws(Survey)))
  )

# Se elige CERP cuando un mismo crucero tiene una fila CERP y otra POPE.
# Si sigue habiendo ambigüedad, detener en lugar de elegir una fila al azar.
juv <- bind_rows(lapply(seq_len(nrow(survey_links)), function(i) {
  link <- survey_links[i, , drop = FALSE]
  m <- survey_raw[which(survey_raw$survey_id == link$survey_id), , drop = FALSE]
  
  if (nrow(m) > 1L) {
    m <- m[which(m$type == "CERP"), , drop = FALSE]
  }
  
  if (nrow(m) != 1L) {
    stop("No se pudo identificar de manera única el crucero: ", link$Survey)
  }
  
  n <- as.numeric(unlist(m[1, size_cols, drop = FALSE], use.names = FALSE))
  if (any(!is.finite(n)) || any(n < 0) || sum(n) <= 0) {
    stop("Abundancias por talla no válidas en: ", link$Survey)
  }
  
  data.frame(
    Year = link$Year,
    Temp = link$Temp,
    Survey = link$Survey,
    juveniles = 100 * sum(n[size_cols %in% juv_cols]) / sum(n)
  )
}))

# Comprobar que B y D analizan los mismos pares anuales.
pair_years <- function(data, var) {
  data %>%
    filter(!Year %in% exclude_years, is.finite(.data[[var]])) %>%
    group_by(Year) %>%
    summarise(n_seasons = n_distinct(Temp), .groups = "drop") %>%
    filter(n_seasons == 2L) %>%
    pull(Year) %>%
    sort()
}

years_B <- pair_years(sel, "L50")
years_D <- pair_years(juv, "juveniles")

if (!identical(years_B, years_D)) {
  stop("Los pares anuales de los paneles B y D no coinciden.")
}

message("Panel A: ", nrow(sel), " temporadas aceptadas.")
message("Panel C: ", nrow(dc), " temporadas de distancia a costa.")
message("Paneles B y D: ", length(years_B), " pares anuales.")

# 1. CONFIGURACIÓN GENERAL -----------------------------------------------------

pal_season <- c(
  "I"  = "#E76F85",
  "II" = "#0072B2"
)

labels_season <- c(
  "I"  = "I Temporada",
  "II" = "II Temporada"
)

col_trend <- "#999999"

theme_base <- theme_bw(base_size = 16) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
  
    panel.border = element_rect(
      colour = "grey0",
      linewidth = 0.55
    ),
    
    axis.title = element_text(
      size = 16,
      colour = "black"
    ),
    axis.text = element_text(
      size = 15,
      colour = "black"
    ),
    
    axis.ticks = element_line(linewidth = 0.4),
    
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    
    plot.tag = element_text(
      size = 20,
      face = "bold"
    ),
    
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 15),
    legend.key = element_blank(),
    
    plot.margin = margin(6, 8, 6, 6)
  )


# 2. TENDENCIA COMÚN DE L50 -----------------------------------------------------

# Pendiente común del análisis estacional de Mann-Kendall y Sen.
# Conservar el valor obtenido en el análisis principal.

# slope_L50 se importa de 08_S4_common_temporal_trends.csv (sección 0).

# Intercepto descriptivo común para representar una única trayectoria.
# No se reestima la pendiente.

intercept_L50 <- median(
  sel$L50 - slope_L50 * sel$time,
  na.rm = TRUE
)

trend_L50 <- data.frame(
  time = seq(
    min(sel$time),
    max(sel$time),
    length.out = 200
  )
) %>%
  mutate(
    L50 = intercept_L50 + slope_L50 * time
  )


# 3. TENDENCIA DE LA DISTANCIA A LA COSTA ---------------------------------------

sen_slope <- function(x, y) {
  
  ij <- combn(seq_along(x), 2)
  
  slopes <- (
    y[ij[2, ]] - y[ij[1, ]]
  ) / (
    x[ij[2, ]] - x[ij[1, ]]
  )
  
  median(slopes, na.rm = TRUE)
}

# Pendiente de Sen agrupando las temporadas.

slope_DC <- sen_slope(dc$time, dc$DC)

intercept_DC <- median(dc$DC) -
  slope_DC * median(dc$time)

trend_DC <- data.frame(
  time = seq(
    min(dc$time),
    max(dc$time),
    length.out = 200
  )
) %>%
  mutate(
    DC = intercept_DC + slope_DC * time
  )


# 4. ESCALA TEMPORAL COMÚN -----------------------------------------------------

scale_time <- scale_x_continuous(
  limits = c(1994.5, max(2025.5, year_max + 1.5)),
  breaks = seq(1995, max(2025, ceiling(year_max / 5) * 5), 5),
  expand = expansion(mult = 0)
)


# 5. PANEL A — TENDENCIA COMÚN DE L50 ------------------------------------------

pA <- ggplot(sel, aes(x = time, y = L50)) +
  
  geom_point(
    aes(fill = Temp),
    shape = 21,
    colour = "grey25",
    stroke = 0.3,
    size = 2.8,
    alpha = 0.90
  ) +
  
  geom_line(
    data = trend_L50,
    aes(x = time, y = L50),
    inherit.aes = FALSE,
    colour = col_trend,
    linewidth = 1.25
  ) +
  
  annotate(
    "text",
    x = year_max + 0.5,
    y = 15.8,
    label = sprintf(
      "%.2f cm/década",
      slope_L50 * 10
    ),
    hjust = 1,
    size = 5.5,
    fontface = "bold",
    colour = "#303030"
  ) +
  
  scale_fill_manual(
    values = pal_season,
    labels = labels_season
  ) +
  
  scale_time +
  
  scale_y_continuous(
    limits = c(9, 16.2),
    breaks = seq(9, 16, 1),
    expand = expansion(mult = 0)
  ) +
  
  labs(
    tag = "A",
    x = NULL,
    y = expression(italic(L)[50] ~ "(cm)")
  ) +
  
  theme_base


# 6. FUNCIÓN PARA COMPARACIONES PAREADAS ---------------------------------------

make_paired_panel <- function(
    data,
    variable,
    y_lab,
    panel_tag,
    unit,
    y_limits,
    y_breaks,
    decimals = 2,
    x_labels = c("I Temporada", "II Temporada")
) {
  
  paired <- data %>%
    filter(!Year %in% exclude_years) %>%
    select(Year, Temp, all_of(variable)) %>%
    pivot_wider(
      names_from = Temp,
      values_from = all_of(variable)
    ) %>%
    filter(
      is.finite(I),
      is.finite(II)
    ) %>%
    arrange(Year) %>%
    mutate(
      Delta = I - II
    )
  
  if (nrow(paired) < 3L) stop("Número insuficiente de pares en el panel ", panel_tag)
  
  test <- wilcox.test(
    paired$Delta,
    mu = 0,
    conf.int = TRUE,
    conf.level = 0.95,
    exact = FALSE
  )
  
  HL <- unname(test$estimate)
  
  stat_label <- paste0(
    formatC(
      HL,
      digits = decimals,
      format = "f"
    ),
    " ",
    unit
  )
  
  p_label <- paste0(
    "p = ",
    formatC(
      test$p.value,
      digits = 3,
      format = "f"
    )
  )
  
  set.seed(123)
  
  paired <- paired %>%
    mutate(
      jitter_x = runif(
        n(),
        min = -0.075,
        max = 0.075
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
      x_center = ifelse(Temp == "I", 1, 2),
      x_point = x_center + jitter_x
    )
  
  yrange <- diff(y_limits)
  
  ggplot(plot_data) +
    
    geom_line(
      aes(
        x = x_point,
        y = Value,
        group = Year
      ),
      colour = "grey65",
      linewidth = 0.45,
      alpha = 0.60
    ) +
    
    geom_boxplot(
      aes(
        x = x_center,
        y = Value,
        group = Temp,
        fill = Temp
      ),
      width = 0.30,
      alpha = 0.20,
      colour = "grey20",
      linewidth = 0.65,
      outlier.shape = NA,
      show.legend = FALSE
    ) +
    
    geom_point(
      aes(
        x = x_point,
        y = Value,
        fill = Temp
      ),
      shape = 21,
      colour = "grey25",
      stroke = 0.35,
      size = 3.2,
      alpha = 0.95,
      show.legend = FALSE
    ) +
    
    annotate(
      "text",
      x = 1.5,
      y = y_limits[2] - yrange * 0.045,
      label = stat_label,
      size = 5.5,
      fontface = "bold"
    ) +
    
    annotate(
      "text",
      x = 1.5,
      y = y_limits[2] - yrange * 0.125,
      label = paste0(
        p_label,
        "; n = ",
        nrow(paired)
      ),
      size = 4.2
    ) +
    
    scale_fill_manual(
      values = pal_season
    ) +
    
    scale_x_continuous(
      limits = c(0.5, 2.5),
      breaks = c(1, 2),
      labels = x_labels,
      expand = expansion(mult = 0)
    ) +
    
    scale_y_continuous(
      limits = y_limits,
      breaks = y_breaks,
      expand = expansion(mult = 0)
    ) +
    
    labs(
      tag = panel_tag,
      x = NULL,
      y = y_lab
    ) +
    
    theme_base
}


# 7. PANEL B — VARIACIÓN ESTACIONAL DE L50 -------------------------------------

pB <- make_paired_panel(
  data = sel,
  variable = "L50",
  y_lab = expression(italic(L)[50] ~ "(cm)"),
  panel_tag = "B",
  unit = "cm",
  y_limits = c(9, 16),
  y_breaks = seq(9, 15, 1),
  decimals = 2
)


# 8. PANEL C — DISTANCIA A LA COSTA --------------------------------------------

pC <- ggplot(dc, aes(x = time, y = DC)) +
  
  geom_point(
    aes(fill = Temp),
    shape = 21,
    colour = "grey25",
    stroke = 0.3,
    size = 2.8,
    alpha = 0.90
  ) +
  
  geom_line(
    data = trend_DC,
    aes(x = time, y = DC),
    inherit.aes = FALSE,
    colour = col_trend,
    linewidth = 1.25
  ) +
  
  annotate(
    "text",
    x = year_max + 0.5,
    y = 46.5,
    label = sprintf(
      "%.2f mn/década",
      slope_DC * 10
    ),
    hjust = 1,
    size = 5.5,
    fontface = "bold",
    colour = "#303030"
  ) +
  
  scale_fill_manual(
    values = pal_season,
    labels = labels_season
  ) +
  
  scale_time +
  
  scale_y_continuous(
    limits = c(5, 49),
    breaks = seq(10, 40, 10),
    expand = expansion(mult = 0)
  ) +
  
  labs(
    tag = "C",
    x = NULL,
    y = "Distancia a la costa (mn)"
  ) +
  
  theme_base


# 9. PANEL D — PROPORCIÓN DE JUVENILES -----------------------------------------

pD <- make_paired_panel(
  data = juv,
  variable = "juveniles",
  y_lab = "Juveniles (%)",
  panel_tag = "D",
  unit = "%",
  y_limits = c(0, 120),
  y_breaks = seq(0, 100, 20),
  decimals = 1,
  x_labels = c("Verano", "Invierno–primavera")
)


# 10. INTEGRACIÓN DE LOS CUATRO PANELES ----------------------------------------

# Sin títulos ni subtítulos.
# La interpretación de los paneles se incorpora en la leyenda de la figura.
# Las diferencias en B y D corresponden a HL(I - II).

fig6 <- (
  (pA | pB) /
    (pC | pD)
) +
  
  plot_layout(
    widths = c(1, 1),
    heights = c(1, 1),
    guides = "collect"
  ) &
  
  theme(
    legend.position = "none",
    legend.justification = "center",
    legend.box.margin = margin(0, 0, 0, 0),
    legend.margin = margin(0, 0, 0, 0),
    legend.spacing.x = unit(0.3, "cm")
  )

print(fig6)


# 11. EXPORTACIÓN -------------------------------------------------------------

ggsave(
  filename = file.path(cout_fig, "12_Figure6_selectivity_synthesis.png"),
  plot = fig6,
  width = 11*0.9,
  height = 8*0.9,
  units = "in",
  dpi = 600,
  bg = "white"
)

# 12. REPRODUCIBILITY CHECKS --------------------------------------------------
# Use the same Wilcoxon calculation as the two graphical panels.
summarise_paired <- function(data, variable, panel) {
  paired <- data %>%
    filter(!Year %in% exclude_years) %>%
    select(Year, Temp, all_of(variable)) %>%
    pivot_wider(names_from = Temp, values_from = all_of(variable)) %>%
    filter(is.finite(I), is.finite(II)) %>%
    arrange(Year)
  w <- wilcox.test(paired$I - paired$II, mu = 0, conf.int = TRUE,
                  conf.level = 0.95, exact = FALSE)
  tibble::tibble(Panel = panel, n = nrow(paired), HL = unname(w$estimate),
                 CI_lower = w$conf.int[1], CI_upper = w$conf.int[2],
                 p_value = w$p.value)
}
paired_summary <- bind_rows(
  summarise_paired(sel, "L50", "B"),
  summarise_paired(juv, "juveniles", "D")
)
trend_summary <- tibble::tibble(
  Panel = c("A", "C"),
  n = c(nrow(sel), nrow(dc)),
  Slope_year = c(slope_L50, slope_DC),
  Slope_decade = 10 * Slope_year,
  Unit = c("cm", "mn")
)
# Optional comparison with script 10 (when previously executed).
file_season <- file.path(cin_results, "10_QC_seasonal_statistics.csv")
if (file.exists(file_season)) {
  s10 <- read_input(file_season, c("Parameter", "n_pairs", "HL", "p_value"))
  ref <- s10[s10$Parameter == "L50", ]
  b <- paired_summary[paired_summary$Panel == "B", ]
  if (nrow(ref) == 1L && (ref$n_pairs != b$n ||
      abs(ref$HL - b$HL) > 1e-6 || abs(ref$p_value - b$p_value) > 1e-6)) {
    warning("Panel B differs from script 10: check input version and exclusions.")
  }
}
write.csv(trend_summary, file.path(cout_fig, "12_QC_synthesis_trends.csv"),
          row.names = FALSE)
write.csv(paired_summary, file.path(cout_fig, "12_QC_synthesis_paired.csv"),
          row.names = FALSE)
saveRDS(fig6, file.path(cout_fig, "12_Figure6_selectivity_synthesis.rds"))
print(trend_summary)
print(paired_summary)
