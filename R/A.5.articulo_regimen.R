#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Codigo para boxplot, normalidad y
# evolución parametros (variación intraanual)
#                                                        # 
#                                                        #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)

# dependencias ------------------------------------------------------------
library(readxl)   ; library(dplyr)  ; library(cowplot)
library(ggplot2)  ; library(tidyr)  ; library(car)
library(patchwork); library(tseries); library(dunn.test)

# directory ---------------------------------------------------------------
cin            <- "Articulo/cin/"
cout           <- "Articulo/cout/"
file_par       <- "R4_pars_selec_anc_temporada_logistic_CE.xlsx"
file_break_L50 <- "resultados_changepoints_L50.xlsx"
file_break_SR  <- "resultados_changepoints_SR.xlsx"

# code --------------------------------------------------------------------
data_L50           <- read_excel(paste0(cout, file_break_L50))
data_SR           <- read_excel(paste0(cout, file_break_SR))

datos    <- read_excel(paste0(cin, file_par))
datos    <- datos[datos$fit_comment == "OK",]
datos    <- datos[datos$Year >= 1996,]

datos    <- datos %>%
            complete(Year, Temp = c("I", "II")) %>%
            arrange(Year, Temp)

datos$Year_graphic <- ifelse(datos$Temp == "I", 
                             datos$Year + 0.25, 
                             datos$Year + 0.75)

datos$L50_regimen <- 
  ifelse(datos$Year >= 1996 & datos$Year <= 2001, 1,
         ifelse(datos$Year >= 2002 & datos$Year <= 2016.75, 2, 3))
datos$SR_regimen <- 
  ifelse(datos$Year >= 1996 & datos$Year <= 2003, 1,
         ifelse(datos$Year >= 2004 & datos$Year <= 2017.75, 2, 3))

# Grafica de Series -----------------------------------------------------------

# L50 ---------------------------------------------------------------------

breaks_L50 <- na.omit(data_L50$cp_year) 

plot_ts_L50 <- ggplot(datos, aes(x = Year_graphic, y = L50)) +
  #geom_vline(xintercept = breaks_L50, linetype = "dashed") +
  geom_point(aes(y = L50), color ="black", size = 2.5) +
  geom_line(aes(y = L50), color = "black", linewidth = 0.5) +
  scale_x_continuous(
    breaks = seq(1996, 2025, by = 1),
    expand = expansion(mult = c(0.019, 0.019)),
    minor_breaks = seq(1996, 2025, by = 0.5),
    guide = guide_axis(minor.ticks = TRUE)) +
  scale_y_continuous(breaks = seq(7, 18, by = 1),limits = c(7, NA),
                     minor_breaks = seq(7, 18, by = 0.5),
                     guide = guide_axis(minor.ticks = TRUE)) +
  labs(y = "L50 (cm)",
       tag = "A)") +
  theme_bw(base_size = 12) + 
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid.minor.y = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor.x = element_blank(),
    axis.ticks.length = unit(0.20, "cm"),               
    axis.ticks.length.minor = unit(0.05, "cm"),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(face = "bold"),
    axis.title.x  = element_blank(),
    axis.title.y = element_text(margin = margin(r = 1)),
    axis.text.x = element_blank(),
    plot.tag = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 8),
    legend.title = element_blank(),
    legend.position = "none")

plot_ts_L50

# Extraer el punto de mayor probabilidad en cada intervalo
# Zona 1: entre 2001.75 y 2004.75
zona1_max <- data_L50 %>%
  filter(year >= 2001.75 & year <= 2004.75) %>%
  slice_max(prob, n = 1)

# Zona 2: entre 2016.25 y 2022.75
zona2_max <- data_L50 %>%
  filter(year >= 2016.25 & year <= 2022.75) %>%
  slice_max(prob, n = 1)


plot_ts1_L50 <- plot_ts_L50 +
  # ---- línea horizontal
  annotate("segment", x = 2001.75, xend = 2004.75, y = 7.3, yend = 7.3, 
           color = "red", linewidth = 0.8) +
  
  # | extremo izquierdo
  annotate("segment", x = 2001.75, xend = 2001.75, y = 7.1, yend = 7.5, 
           color = "red", linewidth = 0.8) +
  
  # | extremo derecho
  annotate("segment", x = 2004.75, xend = 2004.75, y = 7.1, yend = 7.5, 
           color = "red", linewidth = 0.8) +
  
  # segundo intervalo ----
annotate("segment", x = 2016.25, xend = 2022.75, y = 7.3, yend = 7.3, 
         color = "red", linewidth = 0.8) +
  
  # | extremos
  annotate("segment", x = 2016.25, xend = 2016.25, y = 7.1, yend = 7.5, 
           color = "red", linewidth = 0.8) +
  
  annotate("segment", x = 2022.75, xend = 2022.75, y = 7.1, yend = 7.5, 
           color = "red", linewidth = 0.8) +

annotate("point", x = zona1_max$year, y = 7.3, color = "red", size = 3,
         shape = 16) +      
  
  annotate("point", x = zona2_max$year, y = 7.3, color = "red",  size = 3,
           shape = 16)


plot_ts1_L50 

# grafica probabilidad ----------------------------------------------------

# L50 ---------------------------------------------------------------------

P_L50 <- ggplot(data_L50, aes(x = year)) +
  
  # Probabilidad de cambio
  geom_line(aes(y = prob), linetype = "dashed", color = "black") +
  
  # Serie suavizada (media posterior)
  geom_line(aes(y = bcp), color = "black", linewidth = 0.8) +
  
  # Puntos de quiebre
  #geom_vline(xintercept = breaks_L50, color = "darkgreen", linewidth = 0.3) +
  
  scale_x_continuous(
    breaks = seq(1996, 2025, by = 2),
    minor_breaks = seq(1996, 2025, by = 0.5),
    expand = expansion(mult = c(0.019, 0.019)),
    guide = guide_axis(minor.ticks = TRUE),
    limits = c(1996, 2025)
  ) +
  
  scale_y_continuous(
    name = "Probabilidad\n posterior de cambio",
    limits = c(0, 0.5),
    breaks = seq(0, 0.5, by = 0.1),
    minor_breaks = seq(0, 0.5, by = 0.1),
    guide = guide_axis(minor.ticks = TRUE)
  ) +
  
  theme_bw(base_size = 12) + 
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid = element_blank(),
    axis.ticks.length = unit(0.20, "cm"),
    axis.ticks.length.minor = unit(0.05, "cm"),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(face = "bold"),
    axis.title.y = element_text(margin = margin(r = 3), size = 11),
    plot.tag.position = c(0.01, 1.2),
    axis.title.x  = element_blank(),
    axis.text.x = element_text(angle = 90, size = 9, vjust = 0.5),
    plot.tag = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 8),
    legend.position = "none"
  ) 
P_L50

# grafica violin -----------------------------------------------------

# L50 ---------------------------------------------------------------------

# colores -----------------------------------------------------------------
cols3 <- c("#5875A4", "#5FAEAE", "#D45C55")

# Valores ====================================================

# asegurar factor ordenado
datos$L50_regimen <- factor(datos$L50_regimen, levels = c(1,2,3))

# resumen
res_L50 <- datos %>% 
  group_by(L50_regimen) %>%
  summarise(
    u = round(mean(L50, na.rm = TRUE), 2),
    sd = round(sd(L50, na.rm = TRUE), 3)
  )

# gráfico
p_L50 <- ggplot(datos, aes(x = L50_regimen, y = L50, fill = L50_regimen)) +
  
  # violin
  geom_violin(trim = FALSE, alpha = 0.5, color = NA) +
  
  # boxplot (AHORA con color correcto)
  geom_boxplot(width = 0.2, alpha = 0.8, outlier.shape = NA) +
  
  # puntos
  geom_jitter(aes(color = L50_regimen),width = 0.08, size = 1.5, alpha = 0.6) +
  
  # facet por régimen
  facet_wrap(~L50_regimen, nrow = 1, scales = "free_x",
             labeller = labeller(L50_regimen = c(
               "1" = "R1",
               "2" = "R2",
               "3" = "R3"
             ))) +
  
  # colores
  scale_fill_manual(values = cols3) +
  scale_color_manual(values = cols3) +
  
  # media global
  geom_hline(yintercept = mean(datos$L50, na.rm = TRUE),
             linetype = "dashed", color = "red", linewidth = 0.9) +
  
  # texto (media y sd)
  #geom_text(data = res_L50,
  #        aes(x = L50_regimen, y = 17,
  #           label = paste0("u = ", u, "\nsd = ", sd)),
  #      inherit.aes = FALSE,
  #     size = 4) +
  
  labs(
    x = "",
    y = "L50 (cm)",
    tag = "B)"
  ) +
  
  scale_y_continuous(
    breaks = seq(7, 18, by = 1.5),
    limits = c(7, 18),
    minor_breaks = seq(7, 18, by = 0.5),
    guide = guide_axis(minor.ticks = TRUE)
  ) +
  
  theme_bw(base_size = 12) + 
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid = element_blank(),
    
    strip.background = element_rect(fill = "grey85", color = "black"),
    strip.text = element_text(face = "bold"),
    strip.placement = "outside",
    
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(face = "bold"),
    legend.position = "none",
    axis.text.x = element_blank(),
    panel.spacing = unit(0.3, "lines"),
    plot.tag = element_text(size = 12, face = "bold"),
    plot.tag.position = c(0.01, 0.97),
    axis.ticks.x = element_blank(),
    axis.title.x = element_blank()
  )

p_L50

fileName = paste("Regimen_L50")
dev.copy(png, filename = file.path(cout, paste0(fileName,".png")),
         width = 2700, height = 1300, res = 300)
dev.off()

# Grafica de Series -----------------------------------------------------------

# SR ---------------------------------------------------------------------

breaks_SR <- na.omit(data_SR$cp_year) 

plot_ts_SR <- ggplot(datos, aes(x = Year_graphic, y = SR)) +
  #geom_vline(xintercept = breaks_SR, linetype = "dashed") +
  geom_point(aes(y = SR), color ="black", size = 2.5) +
  geom_line(aes(y = SR), color = "black", linewidth = 0.5) +
  scale_x_continuous(
    breaks = seq(1996, 2025, by = 1),
    expand = expansion(mult = c(0.019, 0.019)),
    minor_breaks = seq(1996, 2025, by = 0.5),
    guide = guide_axis(minor.ticks = TRUE)) +
  scale_y_continuous(breaks = seq(0, 1.5, by = 0.2),limits = c(0, NA),
                     minor_breaks = seq(0, 1.5, by = 0.1),
                     guide = guide_axis(minor.ticks = TRUE)) +
  labs(y = "SR (cm)",
       tag = "C)") +
  theme_bw(base_size = 12) + 
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid.minor.y = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor.x = element_blank(),
    axis.ticks.length = unit(0.20, "cm"),               
    axis.ticks.length.minor = unit(0.05, "cm"),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(face = "bold"),
    axis.title.x  = element_blank(),
    axis.title.y = element_text(margin = margin(r = 1)),
    axis.text.x = element_blank(),
    plot.tag = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 8),
    legend.title = element_blank(),
    legend.position = "none")

plot_ts_SR

# Extraer el punto de mayor probabilidad en cada intervalo
# Zona 1: entre 2003.75 y 2006.25
zona1_max_SR <- data_SR %>%
  filter(year >= 2003.75 & year <= 2006.25) %>%
  slice_max(prob, n = 1)

# Zona 2: entre 2014.25 y 2017.75
zona2_max_SR <- data_SR %>%
  filter(year >= 2014.25 & year <= 2017.75) %>%
  slice_max(prob, n = 1)

plot_ts1_SR <- plot_ts_SR +
  # ---- línea horizontal
  annotate("segment", x = 2003.75, xend = 2006.25, y = 0.05, yend = 0.05, 
           color = "red", linewidth = 0.8) +
  
  # | extremo izquierdo
  annotate("segment", x = 2003.75, xend = 2003.75, y = 0.03, yend = 0.07, 
           color = "red", linewidth = 0.8) +
  
  # | extremo derecho
  annotate("segment", x = 2006.25, xend = 2006.25, y = 0.03, yend = 0.07, 
           color = "red", linewidth = 0.8) +
  
  # segundo intervalo ----
annotate("segment", x = 2014.25, xend = 2017.75, y = 0.05, yend = 0.05, 
         color = "red", linewidth = 0.8) +
  
  # | extremos
  annotate("segment", x = 2014.25, xend = 2014.25, y = 0.03, yend = 0.07, 
           color = "red", linewidth = 0.8) +
  
  annotate("segment", x = 2017.75, xend = 2017.75, y = 0.03, yend = 0.07, 
           color = "red", linewidth = 0.8) +
  annotate("point", x = zona1_max_SR$year, y = 0.05, color = "red",  size = 3,
           shape = 16) +
  annotate("point", x = zona2_max_SR$year, y = 0.05, color = "red", size = 3,
           shape = 16)


plot_ts1_SR


# grafica probabilidad ----------------------------------------------------

# SR ---------------------------------------------------------------------

P_SR <- ggplot(data_SR, aes(x = year)) +
  
  # Probabilidad de cambio
  geom_line(aes(y = prob), linetype = "dashed", color = "black") +
  
  # Puntos de quiebre
  #geom_vline(xintercept = breaks_SR, color = "darkgreen", linewidth = 0.3) +
  
  scale_x_continuous(
    breaks = seq(1996, 2025, by = 2),
    minor_breaks = seq(1996, 2025, by = 0.5),
    expand = expansion(mult = c(0.019, 0.019)),
    guide = guide_axis(minor.ticks = TRUE),
    limits = c(1996, 2025)
  ) +
  
  scale_y_continuous(
    name = "Probabilidad\n posterior de cambio",
    limits = c(0, 0.15),
    breaks = seq(0, 0.15, by = 0.05),
    minor_breaks = seq(0, 0.15, by = 0.05),
    guide = guide_axis(minor.ticks = TRUE)
  ) +
  
  theme_bw(base_size = 12) + 
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid = element_blank(),
    axis.ticks.length = unit(0.20, "cm"),
    axis.ticks.length.minor = unit(0.05, "cm"),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(face = "bold"),
    axis.title.y = element_text(margin = margin(r = 3), size = 11),
    plot.tag.position = c(0.01, 1.2),
    axis.title.x  = element_blank(),
    axis.text.x = element_text(angle = 90, size = 9, vjust = 0.5),
    plot.tag = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 8),
    legend.position = "none"
  ) 
P_SR
# grafica violin -----------------------------------------------------

# SR ----------------------------------------------------------------------

# colores -----------------------------------------------------------------
cols3 <- c("#5875A4", "#5FAEAE", "#D45C55")

# Valores ====================================================

# asegurar factor ordenado
datos$SR_regimen <- factor(datos$SR_regimen, levels = c(1,2,3))

# resumen
res_SR <- datos %>% 
  group_by(SR_regimen) %>%
  summarise(
    u = round(mean(SR, na.rm = TRUE), 2),
    sd = round(sd(SR, na.rm = TRUE), 3)
  )

# gráfico
p_SR <- ggplot(datos, aes(x = SR_regimen, y = SR, fill = SR_regimen)) +
  
  # violin
  geom_violin(trim = FALSE, alpha = 0.5, color = NA) +
  
  # boxplot (AHORA con color correcto)
  geom_boxplot(width = 0.2, alpha = 0.8, outlier.shape = NA) +
  
  # puntos
  geom_jitter(aes(color = SR_regimen),width = 0.08, size = 1.5, alpha = 0.6) +
  
  # facet por régimen
  facet_wrap(~SR_regimen, nrow = 1, scales = "free_x",
             labeller = labeller(SR_regimen = c(
               "1" = "R1",
               "2" = "R2",
               "3" = "R3"
             ))) +
  
  # colores
  scale_fill_manual(values = cols3) +
  scale_color_manual(values = cols3) +
  
  # media global
  geom_hline(yintercept = mean(datos$SR, na.rm = TRUE),
             linetype = "dashed", color = "red", linewidth = 0.9) +
  
  # texto (media y sd)
  #geom_text(data = res_L50,
  #        aes(x = L50_regimen, y = 17,
  #           label = paste0("u = ", u, "\nsd = ", sd)),
  #      inherit.aes = FALSE,
  #     size = 4) +
  
  labs(
    x = "",
    y = "SR (cm)",
    tag = "D)"
  ) +
  
  scale_y_continuous(
    breaks = seq(0, 1.4, by = 0.2),
    limits = c(0, 1.4),
    minor_breaks = seq(0, 1.4, by = 0.1),
    guide = guide_axis(minor.ticks = TRUE)
  ) +
  
  theme_bw(base_size = 12) + 
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid = element_blank(),
    
    strip.background = element_rect(fill = "grey85", color = "black"),
    strip.text = element_text(face = "bold"),
    strip.placement = "outside",
    
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(face = "bold"),
    legend.position = "none",
    axis.text.x = element_blank(),
    panel.spacing = unit(0.3, "lines"),
    plot.tag = element_text(size = 12, face = "bold"),
    plot.tag.position = c(0.01, 0.97),
    axis.ticks.x = element_blank(),
    axis.title.x = element_blank()
  )

p_SR

fileName = paste("Regimen_SR")
dev.copy(png, filename = file.path(cout, paste0(fileName,".png")),
         width = 2700, height = 1300, res = 300)
dev.off()

# combinación -------------------------------------------------------------

# --- Ajuste clave: eliminar margen inferior de A y superior de B ---

plot_ts1_L50_adj <- plot_ts1_L50 +
  theme(plot.margin = margin(t = 5, r = 5, b = 0, l = 5))

P_L50_adj <- P_L50 +
  theme(plot.margin = margin(t = 0, r = 5, b = 5, l = 5))

plot_ts1_SR_adj <- plot_ts1_SR +
  theme(plot.margin = margin(t = 5, r = 5, b = 0, l = 5))

P_SR_adj <- P_SR +
  theme(plot.margin = margin(t = 0, r = 5, b = 5, l = 5))

# --- columna izquierda: serie + prob pegados ---
col_L50 <- (plot_ts1_L50_adj / P_L50_adj) +
  plot_layout(heights = c(3, 1))  # serie ocupa 3/4, prob 1/4

col_SR <- (plot_ts1_SR_adj / P_SR_adj) +
  plot_layout(heights = c(3, 1))

# --- columna derecha: violins con espacio para alinearse ---
col_viol_L50 <- p_L50 + theme(plot.margin = margin(t = 5, r = 5, b = 5, l = 5))
col_viol_SR  <- p_SR  + theme(plot.margin = margin(t = 5, r = 5, b = 5, l = 5))

# --- layout general: 2 filas x 2 columnas ---
# columna izq más ancha que la derecha
figura_final <- (col_L50 | col_viol_L50) / (col_SR | col_viol_SR) +
  plot_layout(widths = c(2, 1))  # serie+prob el doble de ancho que violin

figura_final

# --- Guardar ---
ggsave(file.path(cout, "Serie_plus_changepoints_chow.png"),
       plot   = figura_final,
       width  = 14,
       height = 10,
       dpi    = 300)
