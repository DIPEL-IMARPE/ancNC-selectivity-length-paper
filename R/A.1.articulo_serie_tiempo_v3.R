#---- limpiar entorno ----

rm(list = ls())
gc(reset = TRUE)


#---- paquetes ----

pacman::p_load(
  readxl,
  dplyr,
  tidyr,
  ggplot2,
  cowplot,
  grid
)


#---- directorios y archivo ----

cin  <- "cin/"
cout <- "cout/"

file_par <- "R4_pars_selec_anc_temporada_logistic_CE.xlsx"

datos <- read_excel(file.path(cin, file_par))


#---- verificar columnas ----

cols_req <- c(
  "Year", "Temp",
  "L50", "SD_L50",
  "SR", "SD_SR",
  "fit_comment"
)

missing_cols <- setdiff(cols_req, names(datos))

if (length(missing_cols) > 0) {
  stop(
    "Faltan columnas en el archivo: ",
    paste(missing_cols, collapse = ", ")
  )
}


#---- preparar datos ----
z99 <- qnorm(0.995)  # IC99%
z95 <- qnorm(0.975)  # IC95% 

datos_fig <- datos %>%
  mutate(
    Year = as.numeric(Year),
    Temp = factor(Temp, levels = c("I", "II"))
  ) %>%
  filter(
    Year >= 1996,
    Year <= 2024,
    fit_comment == "OK"
  ) %>%
  mutate(
    L50_lower = L50 - z99 * SD_L50,
    L50_upper = L50 + z99 * SD_L50,
    SR_lower  = SR  - z95 * SD_SR,
    SR_upper  = SR  + z95 * SD_SR
  )


#---- formato largo ----

plot_df <- bind_rows(
  datos_fig %>%
    transmute(
      Year,
      Temp,
      parametro = "L50",
      valor = L50,
      lower = L50_lower,
      upper = L50_upper
    ),
  datos_fig %>%
    transmute(
      Year,
      Temp,
      parametro = "SR",
      valor = SR,
      lower = SR_lower,
      upper = SR_upper
    )
) %>%
  mutate(
    parametro = factor(parametro, levels = c("L50", "SR")),
    x_plot = if_else(Temp == "I", Year - 0.14, Year + 0.14)
  )


#---- completar grilla temporal ----

grid_df <- expand_grid(
  Year = 1996:2024,
  Temp = factor(c("I", "II"), levels = c("I", "II")),
  parametro = factor(c("L50", "SR"), levels = c("L50", "SR"))
) %>%
  left_join(
    plot_df %>%
      select(Year, Temp, parametro, valor, lower, upper),
    by = c("Year", "Temp", "parametro")
  ) %>%
  mutate(
    x_plot = if_else(Temp == "I", Year + 0.25, Year + 0.75)
  ) %>%
  arrange(parametro, Temp, Year)


#---- datos para lineas puntos e intervalos ----

line_df <- grid_df %>%
  group_by(parametro, Temp) %>%
  mutate(
    ok = !is.na(valor),
    seg = cumsum(ok & !lag(ok, default = FALSE))
  ) %>%
  ungroup() %>%
  filter(ok) %>%
  group_by(parametro, Temp, seg) %>%
  filter(n() >= 2) %>%
  ungroup()

point_df <- grid_df %>%
  filter(!is.na(valor))

err_df <- grid_df %>%
  filter(
    !is.na(valor),
    !is.na(lower),
    !is.na(upper)
  )


#---- media y coeficiente de variacion ----

mean_df <- point_df %>%
  group_by(parametro) %>%
  summarise(
    mean_val = mean(valor, na.rm = TRUE),
    .groups = "drop"
  )

stats_df <- point_df %>%
  group_by(parametro) %>%
  summarise(
    mean_val = mean(valor, na.rm = TRUE),
    cv_val = sd(valor, na.rm = TRUE) / mean(valor, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    stat_lab = paste0(
      "\u03bc = ", round(mean_val, 2), "\n",
      "CV = ", round(cv_val, 2)
    )
  )


#---- colores formas y etiquetas ----

cols_temp <- c(
  "I"  = "firebrick3",
  "II" = "steelblue4"
)

shp_temp <- c(
  "I"  = 16,
  "II" = 17
)

labs_temp <- c(
  "I"  = "I TEMPORADA",
  "II" = "II TEMPORADA"
)


#---- tema grafico ----

theme_fig <- theme_bw(base_size = 11) +
  theme(
    panel.grid.major = element_line(
      color = "grey92",
      linewidth = 0.25
    ),
    panel.grid.minor = element_blank(),
    
    panel.border = element_rect(
      color = "black",
      fill = NA,
      linewidth = 0.50
    ),
    
    axis.text = element_text(
      color = "black",
      size = 9
    ),
    axis.title.x = element_text(
      color = "black",
      size = 10
    ),
    axis.title.y = element_text(
      color = "black",
      size = 10
    ),
    axis.ticks = element_line(
      color = "black",
      linewidth = 0.35
    ),
    
    legend.position = "top",
    legend.direction = "horizontal",
    legend.title = element_blank(),
    legend.text = element_text(size = 9),
    legend.key.width = unit(0.75, "cm"),
    legend.key.height = unit(0.35, "cm"),
    
    plot.margin = margin(2, 4, 2, 4)
  )


#---- funcion para panel individual ----
make_panel <- function(param_name,
                       y_lab,
                       show_x = TRUE,
                       y_breaks = waiver(),
                       y_labels = waiver()) {
  
  df_p <- point_df %>%
    filter(parametro == param_name)
  
  line_p <- line_df %>%
    filter(parametro == param_name)
  
  err_p <- err_df %>%
    filter(parametro == param_name)
  
  mean_p <- mean_df %>%
    filter(parametro == param_name)
  
  stats_p <- stats_df %>%
    filter(parametro == param_name)
  
  p <- ggplot() +
    
    geom_hline(
      data = mean_p,
      aes(yintercept = mean_val),
      linetype = "dashed",
      linewidth = 0.50,
      color = "grey45"
    ) +
    
    geom_errorbar(
      data = err_p,
      aes(
        x = x_plot,
        ymin = lower,
        ymax = upper,
        color = Temp
      ),
      width = 0,
      linewidth = 0.45,
      alpha = 0.90
    ) +
    
    geom_line(
      data = line_p,
      aes(
        x = x_plot,
        y = valor,
        color = Temp,
        group = interaction(Temp, seg)
      ),
      linewidth = 0.35,
      alpha = 0.95
    ) +
    
    geom_point(
      data = df_p,
      aes(
        x = x_plot,
        y = valor,
        color = Temp,
        shape = Temp
      ),
      size = 2.0
    ) +
    
    geom_text(
      data = stats_p,
      aes(
        x = Inf,
        y = Inf,
        label = stat_lab
      ),
      hjust = 1.08,
      vjust = 1.25,
      size = 3.2,
      lineheight = 0.90,
      color = "black"
    ) +
    
    scale_color_manual(
      values = cols_temp,
      labels = labs_temp,
      name = NULL
    ) +
    
    scale_shape_manual(
      values = shp_temp,
      labels = labs_temp,
      name = NULL
    ) +
    
    scale_x_continuous(
      limits = c(1995.75, 2025.25),
      breaks = seq(1996, 2025.25, by = 1),
      labels = function(x) {
        ifelse(x %in% c(1996, seq(1995, 2025, by = 5)), x, "")
      },
      expand = expansion(mult = c(0.01, 0.01))
    ) +
    
    scale_y_continuous(
      breaks = y_breaks,
      labels = y_labels,
      expand = expansion(mult = c(0.05, 0.08))
    ) +
    
    labs(
      x = NULL,
      y = y_lab
    ) +
    
    theme_fig
  
  if (!show_x) {
    p <- p +
      theme(
        axis.title.x = element_blank(),
        axis.text.x  = element_blank()
        # axis.ticks.x se mantiene visible
      )
  }
  
  p
}


#---- panel l50 ----

p_l50 <- make_panel(
  param_name = "L50",
  y_lab      = expression(L[50]~"(cm)"),
  show_x     = FALSE,
  y_breaks   = seq(8, 16, by = 1),
  y_labels   = function(x) sprintf("%.1f", x)
)


#---- panel sr ----
p_sr <- make_panel(
  param_name = "SR",
  y_lab      = "SR (cm)",
  show_x     = TRUE,
  y_breaks   = seq(0, 1.25, by = 0.25),
  y_labels   = waiver()
)


#---- extraer leyenda comun ----

legend_fig <- cowplot::get_legend(
  p_l50 +
    theme(
      legend.position = "top",
      legend.box.margin = margin(0, 0, 0, 0),
      legend.margin = margin(0, 0, 0, 0)
    )
)


#---- limpiar paneles ----

p_l50_clean <- p_l50 +
  theme(
    legend.position = "none",
    plot.margin = margin(4, 4, 4, 4)
  )

p_sr_clean <- p_sr +
  theme(
    legend.position = "none",
    plot.margin = margin(4, 4, 4, 4)
  )


#---- unir paneles con cowplot ----

p_body <- cowplot::plot_grid(
  p_l50_clean,
  p_sr_clean,
  ncol = 1, 
  labels = c("(A)", "(B)"), 
  hjust = 0.15, 
  label_size = 10,
  align = "v",
  axis = "lr",
  rel_heights = c(1, 1)
)

pp <- cowplot::plot_grid(
  p_body,
  legend_fig,
  ncol = 1,
  rel_heights = c(1, 0.07)
)

pp


#---- exportar figura ----

ggsave(
  filename = file.path(cout, "Fig1_L50_SR_errorbars_layout_Q2.png"),
  plot = pp,
  width = 16*0.95,
  height = 12*0.95,
  units = "cm",
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)
