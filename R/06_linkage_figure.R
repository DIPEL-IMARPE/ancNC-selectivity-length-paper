rm(list = ls())
gc(reset = TRUE)

library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(ggplot2)
library(patchwork)
library(grid)

## =====================================================================
## 1. RUTAS Y ARCHIVOS
## =====================================================================

cin       <- "input/"
cout_data <- "output/"
cout_fig  <- "output/"

file_match   <- "survey_fishery_match.xlsx"
file_proyec  <- "survey_projection.csv"
file_seasons <- "fishing_seasons.csv"


## =====================================================================
## 2. CARGA
## =====================================================================

match_raw <- read_excel(
  paste0(cin, file_match)
)

proyec <- read.csv(
  paste0(cin, file_proyec)
) |>
  mutate(
    CRUCERO = str_trim(CRUCERO),
    FECHA   = dmy(FECHA)
  )

seasons <- read.csv(
  paste0(cin, file_seasons)
) |>
  transmute(
    YEAR_T = Anho,
    I      = dmy(temp_1_i),
    II     = dmy(temp_2_i)
  ) |>
  pivot_longer(
    cols = c(I, II),
    names_to = "SEASON",
    values_to = "INI_TEMP"
  )


## =====================================================================
## 3. PROCESAMIENTO
## =====================================================================

# Temporadas sin una vinculación utilizable para estimar selectividad
temp_no_vinculadas <- c(
  "2014-II",
  "2017-II",
  "2023-I"
)

# ---------------------------------------------------------------------
# Fecha expresada en meses decimales
# ---------------------------------------------------------------------

mes_dec <- function(d) {
  
  year(d) * 12 +
    (month(d) - 1) +
    (day(d) - 1) / days_in_month(d)
  
}


# ---------------------------------------------------------------------
# Base principal
# ---------------------------------------------------------------------

dat <- match_raw |>
  
  separate(
    TEMP,
    into = c("YEAR_T", "SEASON"),
    sep = "-",
    remove = FALSE
  ) |>
  
  mutate(
    YEAR_T  = as.integer(YEAR_T),
    FE_CRUC = as.Date(FE_CRUC)
  ) |>
  
  filter(
    YEAR_T >= 1996
  ) |>
  
  left_join(
    seasons,
    by = c("YEAR_T", "SEASON")
  ) |>
  
  mutate(
    
    SEASON = factor(
      SEASON,
      levels = c("I", "II")
    ),
    
    # Cruceros cuya estructura fue proyectada
    is_proj = str_detect(
      SURVEY,
      "\\*"
    ),
    
    # Nombre del crucero sin el asterisco
    clean_survey = str_trim(
      str_remove(
        SURVEY,
        "\\*"
      )
    )
    
  ) |>
  
  left_join(
    
    proyec |>
      select(
        CRUCERO,
        FECHA,
        PROYECCION
      ),
    
    by = c(
      "clean_survey" = "CRUCERO"
    )
    
  ) |>
  
  mutate(
    
    # -----------------------------------------------------------------
    # Tipo de vinculación
    # -----------------------------------------------------------------
    
    category = case_when(
      
      TEMP %in% temp_no_vinculadas ~ "No vinculada",
      
      is_proj ~ "Proyectada",
      
      TRUE ~ "Directa"
      
    ),
    
    category = factor(
      category,
      levels = c(
        "Directa",
        "Proyectada",
        "No vinculada"
      )
    ),
    
    
    # -----------------------------------------------------------------
    # Fecha real del crucero
    # -----------------------------------------------------------------
    
    fecha_crucero = if_else(
      
      is_proj & !is.na(FECHA),
      
      FECHA,
      
      FE_CRUC
      
    ),
    
    
    # -----------------------------------------------------------------
    # Fecha de referencia de la pesquería
    # -----------------------------------------------------------------
    
    fecha_pesca = if_else(
      
      is_proj &
        !is.na(INI_TEMP) &
        !is.na(FECHA) &
        !is.na(PROYECCION) &
        (mes_dec(INI_TEMP) - mes_dec(FECHA)) < PROYECCION,
      
      FECHA %m+% months(PROYECCION),
      
      INI_TEMP
      
    ),
    
    
    # -----------------------------------------------------------------
    # Corrección si el inicio nominal de temporada antecede al crucero
    # -----------------------------------------------------------------
    
    fecha_pesca = if_else(
      
      !is.na(fecha_pesca) &
        !is.na(fecha_crucero) &
        fecha_pesca < fecha_crucero,
      
      floor_date(
        fecha_crucero,
        "month"
      ),
      
      fecha_pesca
      
    ),
    
    
    # -----------------------------------------------------------------
    # Desfase temporal
    # -----------------------------------------------------------------
    
    lag_months =
      mes_dec(fecha_pesca) -
      mes_dec(fecha_crucero)
    
  )


## =====================================================================
## 4. DATOS PARA EL PANEL B
## =====================================================================

dat_b <- dat |>
  
  filter(
    category != "No vinculada"
  ) |>
  
  mutate(
    
    category = factor(
      as.character(category),
      levels = c(
        "Directa",
        "Proyectada"
      )
    ),
    
    # Posiciones próximas para reducir separación I-II
    x_season = case_when(
      SEASON == "I"  ~ 1.00,
      SEASON == "II" ~ 1.35
    )
    
  )


## =====================================================================
## 5. RESUMEN ROBUSTO DEL DESFASE
## =====================================================================

sum_b <- dat_b |>
  
  group_by(
    SEASON,
    x_season
  ) |>
  
  summarise(
    
    n = sum(
      !is.na(lag_months)
    ),
    
    q25 = quantile(
      lag_months,
      probs = 0.25,
      na.rm = TRUE
    ),
    
    med = median(
      lag_months,
      na.rm = TRUE
    ),
    
    q75 = quantile(
      lag_months,
      probs = 0.75,
      na.rm = TRUE
    ),
    
    .groups = "drop"
    
  )


## =====================================================================
## 6. PALETA
## =====================================================================

pal_cat <- c(
  
  "Directa"      = "#2166AC",
  
  "Proyectada"   = "#92C5DE",
  
  "No vinculada" = "#F2F2F2"
  
)


## =====================================================================
## 7. TEMA GENERAL
## =====================================================================
require(cowplot)

theme_cjfas <- theme_cowplot() + theme(
  plot.tag = element_text(face = "bold", size = 15),
  plot.tag.position = c(0.01, 0.99)
)


## =====================================================================
## 8. PANEL A
##    Tipo de vinculación crucero-temporada
## =====================================================================

fig_a <- ggplot(
  
  dat,
  
  aes(
    x = SEASON,
    y = YEAR_T,
    fill = category
  )
  
) +
  
  geom_tile(
    
    width = 0.70,
    
    height = 0.86,
    
    colour = "black",
    
    linewidth = 0.65
    
  ) +
  
  scale_fill_manual(
    
    name = NULL,
    
    values = pal_cat,
    
    breaks = c(
      "Directa",
      "Proyectada",
      "No vinculada"
    ),
    
    drop = FALSE
    
  ) +
  
  guides(
    
    fill = guide_legend(nrow = 1,
      
      override.aes = list(
        colour = "black",
        linewidth = 0.35
      ),
      
      keyheight = unit(
        0.40,
        "cm"
      ),
      
      keywidth = unit(
        0.40,
        "cm"
      )
      
    )
    
  ) +
  
  scale_x_discrete(
    
    labels = c(
      "I"  = "I",
      "II" = "II"
    ),
    
    expand = expansion(
      add = 1
    )
    
  ) +
  
  scale_y_reverse(
    
    breaks = c(
      1996,
      2000,
      2005,
      2010,
      2015,
      2020,
      2024
    ),
    
    limits = c(
      2024.7,
      1995.3
    ),
    
    expand = c(
      0,
      0
    )
    
  ) +
  
  labs(
    
    x = "Temporada de pesca",
    
    y = "Años",
    
    tag = "A"
    
  ) +
  
  theme_cjfas


## =====================================================================
## 9. PANEL B
##    Desfase temporal
##    Violín + observaciones + IQR + mediana
## =====================================================================

fig_b <- ggplot(
  dat_b,
  aes(
    x = x_season,
    y = lag_months
  )
) +
  
  # -------------------------------------------------------------------
# Violín: distribución del desfase
# -------------------------------------------------------------------

geom_violin(
  aes(
    group = SEASON
  ),
  width = 0.20,
  fill = "grey90",
  colour = "grey65",
  linewidth = 0.30,
  alpha = 0.60,
  trim = TRUE
) +
  
geom_jitter(
  aes(
    fill = category
  ),
  shape = 21,
  colour = "black",
  stroke = 1,
  width = 0.050,
  height = 0,
  size = 3,
  alpha = 0.90
) +

  
  # -------------------------------------------------------------------
# Colores: solo Directa y Proyectada
# -------------------------------------------------------------------

scale_fill_manual(
  values = c(
    "Directa"    = "#2166AC",
    "Proyectada" = "#92C5DE"
  ),
  guide = "none"
) +
  
  # -------------------------------------------------------------------
# Temporadas I y II próximas
# -------------------------------------------------------------------

scale_x_continuous(
  breaks = c(
    1.00,
    1.35
  ),
  labels = c(
    "I",
    "II"
  ),
  limits = c(
    0.82,
    1.53
  ),
  expand = c(
    0,
    0
  )
) +
  
  # -------------------------------------------------------------------
# Eje Y
# -------------------------------------------------------------------

scale_y_continuous(
  breaks = seq(
    0,
    2,
    by = 0.5
  ),
  limits = c(
    -0.05,
    2.15
  ),
  expand = expansion(
    mult = c(
      0,
      0.02
    )
  )
) +
  
  labs(
    x = "Temporada de pesca",
    y = expression(Delta*t~"(meses)"),
    tag = "B"
  ) +
  
  theme_cjfas 

## =====================================================================
## 10. COMBINAR
## =====================================================================

fig_final <- (
  
  fig_a |
    
    fig_b
  
) +
  
  plot_layout(
    
    widths = c(
      1,
      2.5
    ),
    
    guides = "collect"
    
  ) &
  
  theme(
    
    legend.position = "bottom",
    
   
    
  )


## Mostrar
fig_final


## =====================================================================
## 11. EXPORTAR
## =====================================================================

ggsave(
  
  filename = paste0(
    cout_fig,
    "06_Figure1_survey_fishery_linkage.png"
  ),
  
  plot = fig_final,
  
  width = 15*1.2,
  
  height = 10*1.2,
  
  units = "cm",  
  
  dpi = 600,
  
  bg = "white"
  
)


## =====================================================================
## 12. COMPROBACIONES
## =====================================================================

# Número de temporadas por tipo
table(
  dat$category,
  useNA = "ifany"
)


# Temporadas no vinculadas
dat |>
  
  filter(
    category == "No vinculada"
  ) |>
  
  select(
    TEMP,
    YEAR_T,
    SEASON,
    SURVEY
  )


# Resumen por temporada
dat_b |>
  
  group_by(
    SEASON
  ) |>
  
  summarise(
    
    n = sum(
      !is.na(lag_months)
    ),
    
    q25 = quantile(
      lag_months,
      0.25,
      na.rm = TRUE
    ),
    
    mediana = median(
      lag_months,
      na.rm = TRUE
    ),
    
    q75 = quantile(
      lag_months,
      0.75,
      na.rm = TRUE
    ),
    
    minimo = min(
      lag_months,
      na.rm = TRUE
    ),
    
    maximo = max(
      lag_months,
      na.rm = TRUE
    ),
    
    .groups = "drop"
    
  )

