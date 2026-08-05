rm(list = ls()); gc(reset = TRUE)
pacman::p_load(readxl,ggplot2,dplyr,tidyr,cowplot,grid)

# files -------------------------------------------------------
cin    <- "cin/"
cout   <- "cout/"
file_par <- "R4_pars_selec_anc_temporada_logistic_CE.xlsx"
datos <- read_excel(file.path(cin, file_par))
cols_req <- c("Year", "Temp", "L50", "SD_L50", "SR", "SD_SR", "fit_comment")
missing_cols <- setdiff(cols_req, names(datos))

if (length(missing_cols) > 0) {
  stop("Faltan columnas en datos: ", paste(missing_cols, collapse = ", "))
}

datos <- datos %>%
  mutate(
    Temp = factor(Temp, levels = c("I", "II")),
    
    L50_Lower = L50 - 1.96 * SD_L50,
    L50_Upper = L50 + 1.96 * SD_L50,
    
    SR_Lower = SR - 1.96 * SD_SR,
    SR_Upper = SR + 1.96 * SD_SR
  )

# rango de años y etiquetas de series -------------------------------------
year_start_full  <- 1985
year_start_season <- 1996
year_end          <- max(datos$Year, na.rm = TRUE)

lab_full <- paste0(year_start_full, "-", year_end)
lab_i    <- paste0("I temporada (", year_start_season, "-", year_end, ")")
lab_ii   <- paste0("II temporada (", year_start_season, "-", year_end, ")")

year_full   <- seq(year_start_full, year_end, by = 1)
year_season <- seq(year_start_season, year_end, by = 1)

# series expandidas -------------------------------------------------------
base_full <- expand_grid(
  Year = year_full,
  Temp = c("I", "II")
) %>%
  mutate(Temp = factor(Temp, levels = c("I", "II"))) %>%
  left_join(
    datos %>%
      select(
        Year, Temp, fit_comment,
        L50, L50_Lower, L50_Upper,
        SR, SR_Lower, SR_Upper
      ),
    by = c("Year", "Temp")
  ) %>%
  mutate(
    serie = lab_full,
    x_plot = if_else(Temp == "I", Year + 0.25, Year + 0.75),
    ok = case_when(
      is.na(fit_comment)  ~ NA,
      fit_comment == "OK" ~ TRUE,
      TRUE                ~ FALSE
    )
  )

base_i <- expand_grid(
  Year = year_season,
  Temp = "I"
) %>%
  mutate(Temp = factor(Temp, levels = c("I", "II"))) %>%
  left_join(
    datos %>%
      filter(Temp == "I") %>%
      select(
        Year, Temp, fit_comment,
        L50, L50_Lower, L50_Upper,
        SR, SR_Lower, SR_Upper
      ),
    by = c("Year", "Temp")
  ) %>%
  mutate(
    serie = lab_i,
    x_plot = Year,
    ok = case_when(
      is.na(fit_comment)  ~ NA,
      fit_comment == "OK" ~ TRUE,
      TRUE                ~ FALSE
    )
  )

base_ii <- expand_grid(
  Year = year_season,
  Temp = "II"
) %>%
  mutate(Temp = factor(Temp, levels = c("I", "II"))) %>%
  left_join(
    datos %>%
      filter(Temp == "II") %>%
      select(
        Year, Temp, fit_comment,
        L50, L50_Lower, L50_Upper,
        SR, SR_Lower, SR_Upper
      ),
    by = c("Year", "Temp")
  ) %>%
  mutate(
    serie = lab_ii,
    x_plot = Year,
    ok = case_when(
      is.na(fit_comment)  ~ NA,
      fit_comment == "OK" ~ TRUE,
      TRUE                ~ FALSE
    )
  )


# formato largo -----------------------------------------------------------
to_long <- function(df) {
  
  bind_rows(
    df %>%
      transmute(
        serie, Temp, Year, x_plot, ok,
        parametro = "L50",
        valor = L50,
        lower = L50_Lower,
        upper = L50_Upper
      ),
    
    df %>%
      transmute(
        serie, Temp, Year, x_plot, ok,
        parametro = "SR",
        valor = SR,
        lower = SR_Lower,
        upper = SR_Upper
      )
  )
}

plot_df <- bind_rows(
  to_long(base_full),
  to_long(base_i),
  to_long(base_ii)
) %>%
  mutate(
    serie = factor(
      serie,
      levels = c(lab_full, lab_i, lab_ii)
    ),
    parametro = factor(parametro, levels = c("L50", "SR")),
    
    valor_ok = if_else(ok == TRUE, valor, NA_real_),
    lower_ok = if_else(ok == TRUE, lower, NA_real_),
    upper_ok = if_else(ok == TRUE, upper, NA_real_),
    
    serie_type = case_when(
      serie == lab_full ~ "full",
      serie == lab_i    ~ "season_i",
      serie == lab_ii   ~ "season_ii",
      TRUE              ~ NA_character_
    )
  ) %>%
  arrange(parametro, serie, x_plot)

plot_df[6, 7:12] <- plot_df[6, 7:12]  - 1
write.csv(plot_df, "cout/plot_df.csv", row.names = FALSE)
# colores -----------------------------------------------------------------
series_cols <- c(
  "full"      = "gray20",
  "season_i"  = "red4",
  "season_ii" = "blue4"
)

# serie completa (lineas con NA) ------------------------------------------
line_df <- plot_df %>%
  arrange(parametro, serie, x_plot) %>%
  group_by(parametro, serie) %>%
  mutate(
    obs = !is.na(valor_ok),
    segment_id = cumsum(obs & !lag(obs, default = FALSE))
  ) %>%
  ungroup() %>%
  filter(obs) %>%
  group_by(parametro, serie, segment_id) %>%
  filter(n() >= 2) %>%
  ungroup()

point_df <- plot_df %>%
  filter(!is.na(valor_ok))

errorbar_df <- plot_df %>%
  filter(
    !is.na(valor_ok),
    !is.na(lower_ok),
    !is.na(upper_ok)
  )

# Puntos con ajuste no OK: se marcan con asterisco
star_df <- plot_df %>%
  filter(
    ok == FALSE,
    !is.na(valor)
  )

# media por parámetro y serie ---------------------------------------------
mean_df <- plot_df %>%
  filter(!is.na(valor_ok)) %>%
  group_by(parametro, serie, serie_type) %>%
  summarise(
    mean_val = mean(valor_ok, na.rm = TRUE),
    .groups = "drop"
  )

# limites por parametro ---------------------------------------------------
y_limits_df <- plot_df %>%
  group_by(parametro) %>%
  summarise(
    ymin = min(c(valor_ok, lower_ok), na.rm = TRUE),
    ymax = max(c(valor_ok, upper_ok), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    span = pmax(ymax - ymin, 1e-6),
    ymin_plot = ymin - 0.06 * span,
    ymax_plot = ymax + 0.08 * span,
    y_star = ymin_plot + 0.04 * span
  )

star_df <- star_df %>%
  left_join(
    y_limits_df %>% select(parametro, y_star),
    by = "parametro"
  )

stats_df <- plot_df %>%
  filter(!is.na(valor_ok)) %>%
  group_by(parametro, serie, serie_type) %>%
  summarise(
    mean_val = mean(valor_ok, na.rm = TRUE),
    sd_val   = sd(valor_ok, na.rm = TRUE),
    cv_val   = sd_val / mean_val,
    .groups  = "drop"
  ) %>%
  mutate(
    stat_lab = paste0(
      "\u03bc = ", round(mean_val, 2), "\n",
      "CV = ", round(cv_val, 2)
    )
  )

# tema --------------------------------------------------------------------
theme_q1 <- theme_bw(base_size = 12) +
  theme(
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.45),
    
    panel.grid.major = element_line(color = "grey92", linewidth = 0.15),
    panel.grid.minor = element_blank(),
    
    axis.text = element_text(color = "black", size = 8.5),
    axis.title = element_text(color = "black", size = 9.5),
    axis.ticks = element_line(color = "black", linewidth = 0.35),
    axis.ticks.length = unit(0.10, "cm"),
    
    plot.title = element_blank(),
    plot.tag = element_blank(),
    
    legend.position = "none",
    
    # clave para reducir separación entre paneles
    plot.margin = margin(-2, -2, -2, -2, unit = "pt")
  )

# funcion para panel individual -------------------------------------------
make_panel <- function(param_name,
                       serie_name,
                       title_lab,
                       tag_lab,
                       y_lab,
                       breaksy,
                       show_y = TRUE,
                       show_x = TRUE,
                       x_break_by = 5) {
  
  df_p <- plot_df %>%
    filter(parametro == param_name, serie == serie_name)
  
  line_p <- line_df %>%
    filter(parametro == param_name, serie == serie_name)
  
  point_p <- point_df %>%
    filter(parametro == param_name, serie == serie_name)
  
  err_p <- errorbar_df %>%
    filter(parametro == param_name, serie == serie_name)
  
  mean_p <- mean_df %>%
    filter(parametro == param_name, serie == serie_name)
  
  stats_p <- stats_df %>%
    filter(parametro == param_name, serie == serie_name)
  
  star_p <- star_df %>%
    filter(parametro == param_name, serie == serie_name)
  
  lims <- y_limits_df %>%
    filter(parametro == param_name)
  
  serie_key <- unique(df_p$serie_type)
  serie_key <- serie_key[!is.na(serie_key)][1]
  panel_col <- series_cols[[serie_key]]
  
  x_min <- min(df_p$x_plot, na.rm = TRUE)
  x_max <- max(df_p$x_plot, na.rm = TRUE)
  
  p <- ggplot() +
    
    geom_blank(
      data = tibble(
        x_plot = c(x_min, x_max),
        valor = c(lims$ymin_plot, lims$ymax_plot)
      ),
      aes(x = x_plot, y = valor)
    ) +
    
    geom_hline(
      data = mean_p,
      aes(yintercept = mean_val),
      color = "gray50",
      linewidth = 0.5,
      linetype = "dashed",
      alpha = 0.85
    ) +
    
    geom_errorbar(
      data = err_p,
      aes(
        x = x_plot,
        ymin = lower_ok,
        ymax = upper_ok
      ),
      width = 0,
      linewidth = 0.5,
      color = panel_col,
      alpha = 0.85
    ) +
    
    geom_line(
      data = line_p,
      aes(
        x = x_plot,
        y = valor_ok,
        group = interaction(serie, segment_id)
      ),
      linewidth = 0.25,
      color = panel_col,
      lineend = "round"
    ) +
    
    geom_point(
      data = point_p,
      aes(x = x_plot, y = valor_ok),
      shape = 16,
      size = 1.9,
      color = panel_col
    ) +
    
    # letra del panel dentro del gráfico
    annotate(
      "text",
      x = -Inf,
      y = Inf,
      label = tag_lab,
      hjust = -0.10,
      vjust = 1.15,
      fontface = "bold",
      size = 3.6,
      color = "black"
    ) +
    
    # título dentro del gráfico
    annotate(
      "text",
      x = mean(c(x_min, x_max)),
      y = Inf,
      label = title_lab,
      hjust = 0.5,
      vjust = 1.15,
      size = 4.0,
      color = "black"
    ) +
    
    # media y CV dentro del gráfico
    geom_text(
      data = stats_p,
      aes(
        x = Inf,
        y = Inf,
        label = stat_lab
      ),
      hjust = 1.05,
      vjust = 1.45,
      size = 3.0,
      lineheight = 0.9,
      color = "black"
    ) +
    
    geom_text(
      data = star_p,
      aes(x = x_plot, y = y_star, label = "*"),
      size = 5,
      vjust = 0.5,
      color = "black"
    ) +
    
    scale_x_continuous(
      limits = c(1996, 2024),
      breaks = seq(
        floor(x_min),
        ceiling(x_max),
        by = x_break_by
      ),
      expand = expansion(mult = c(0.025, 0.025))
    ) +
    
    scale_y_continuous(
      limits = c(lims$ymin_plot, lims$ymax_plot),
      breaks = breaksy,
      expand = expansion(mult = c(0.01, 0.01))
    ) +
    
    labs(
      x = NULL,
      y = y_lab
    ) +
    
    theme_q1
  
  if (!show_y) {
    p <- p +
      theme(
        axis.title.y = element_blank(),
        axis.text.y  = element_blank()
        # no eliminar axis.ticks.y
      )
  }
  
  if (!show_x) {
    p <- p +
      theme(
        axis.text.x = element_blank()
        # no eliminar axis.ticks.x
      )
  }
  p
}

# paneles -----------------------------------------------------------------
p_a <- make_panel(
  param_name = "L50",
  serie_name = lab_full,
  title_lab = "1996–2024",
  tag_lab = "(A)",
  y_lab = expression(L[50]~"(cm)"),
  show_y = TRUE,
  show_x = FALSE,
  breaksy = seq(8, 20, 1),
  x_break_by = 5
)

p_b <- make_panel(
  param_name = "SR",
  serie_name = lab_full,
  title_lab = "1996–2024",
  tag_lab = "(B)",
  y_lab = "SR (cm)",
  show_y = TRUE,
  show_x = TRUE,
  breaksy = seq(0, 2, 0.25),
  x_break_by = 5
)

p_c <- make_panel(
  param_name = "L50",
  serie_name = lab_i,
  title_lab = "I temporada",
  tag_lab = "(C)",
  y_lab = NULL,
  show_y = FALSE,
  show_x = FALSE,
  breaksy = seq(8, 20, 1),
  x_break_by = 4
)

p_d <- make_panel(
  param_name = "L50",
  serie_name = lab_ii,
  title_lab = "II temporada",
  tag_lab = "(D)",
  y_lab = NULL,
  show_y = FALSE,
  show_x = FALSE,
  breaksy = seq(8, 20, 1),
  x_break_by = 4
)

p_e <- make_panel(
  param_name = "SR",
  serie_name = lab_i,
  title_lab = "I temporada",
  tag_lab = "(E)",
  y_lab = NULL,
  show_y = FALSE,
  show_x = TRUE,
  breaksy = seq(0, 2, 0.25),
  x_break_by = 4
)

p_f <- make_panel(
  param_name = "SR",
  serie_name = lab_ii,
  title_lab = "II temporada",
  tag_lab = "(F)",
  y_lab = NULL,
  show_y = FALSE,
  show_x = TRUE,
  breaksy = seq(0, 2, 0.25),
  x_break_by = 4
)

p_final <- plot_grid(
  p_a, p_c, p_d,
  p_b, p_e, p_f,
  ncol = 3,
  align = "hv",
  axis = "tblr",
  rel_widths = c(1, 1, 1),
  rel_heights = c(1, 1),
  greedy = TRUE
)

p_final

# exportación -------------------------------------------------------------

ggsave(
  filename = file.path(cout, "Fig1_L50_SR_errorbars_layout_Q1.png"),
  plot = p_final,
  width = 24,
  height = 12,
  units = "cm",
  dpi = 300,
  bg = "white",
  limitsize = FALSE
)

