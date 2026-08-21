#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #
# Description: Combina serie temporal + changepoints y   #
# boxplots por regimen en una sola figura 2x2, agrupada   #
# por variable: A) L50-serie B) L50-boxplot               #
#               C) SR-serie  D) SR-boxplot                #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = TRUE)

library(readxl); library(ggplot2)
library(dplyr) ;  library(tidyr)
library(patchwork)

# ============================================================
# RUTAS
# ============================================================

cin_int  <- "output/data/" 
cout_fig <- "output/figures/"   # donde se guarda la figura final

# ============================================================
# FIGURA A: Serie temporal + changepoints
# ============================================================

# ---------- datos ----------------------------------------------------
fitted_L50 <- read_excel(paste0(cin_int, "resultados_changepoints_L50.xlsx"),
                         sheet = "fitted")
bp_L50     <- read_excel(paste0(cin_int, "resultados_changepoints_L50.xlsx"),
                         sheet = "breakpoints")

fitted_SR  <- read_excel(paste0(cin_int, "resultados_changepoints_SR.xlsx"),
                         sheet = "fitted")
bp_SR      <- read_excel(paste0(cin_int, "resultados_changepoints_SR.xlsx"),
                         sheet = "breakpoints")

# ---------- changepoints detectados por al menos N pruebas -----------
contar_cp <- function(bp_df) {
  metodos <- bp_df[, c("bp_breakpoints", "bp_Rbeast", "bp_mcp", "bp_tree")]
  todos   <- na.omit(unlist(metodos))
  tabla   <- as.data.frame(table(todos))
  colnames(tabla) <- c("cp_year", "n_metodos")
  tabla$cp_year   <- as.numeric(as.character(tabla$cp_year))
  tabla
}

cp_counts_L50 <- contar_cp(bp_L50)
cp_counts_SR  <- contar_cp(bp_SR)

seg_y_L50 <- min(fitted_L50$L50, na.rm = TRUE) * 0.97
seg_y_SR  <- min(fitted_SR$SR,   na.rm = TRUE) * 0.85

zonas_L50 <- data.frame(xmin = c(2001.75, 2016.75), xmax = c(2005.25, 2017.25), y = seg_y_L50)
zonas_SR  <- data.frame(xmin = c(2001.75, 2016.75), xmax = c(2005.25, 2017.25), y = seg_y_SR)

col_seg   <- "red"
col_vline <- "green4"

# ---------- panel L50 - serie temporal ---------------------------------
p_L50_ts <- ggplot(fitted_L50, aes(x = time, y = L50)) +
  geom_vline(data = cp_counts_L50, aes(xintercept = cp_year),
             linetype = "dashed", color = col_vline, linewidth = 0.4, alpha = 0.7) +
  geom_line(color = "black", linewidth = 0.5) +
  geom_point(color = "black", size = 1.8) +
  geom_segment(data = zonas_L50, aes(x = xmin, xend = xmax, y = y, yend = y),
               color = col_seg, linewidth = 1.2) +
  geom_point(data = zonas_L50, aes(x = xmin, y = y), color = col_seg, size = 2.5) +
  geom_point(data = zonas_L50, aes(x = xmax, y = y), color = col_seg, size = 2.5) +
  scale_x_continuous(breaks = seq(1996, 2024, by = 2), limits = c(1995.5, 2025)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(hjust = 0.5, size = 9),
        axis.title  = element_text(size = 10),
        plot.tag    = element_text(face = "bold", size = 11)) +
  labs(x = NULL, y = expression(L[50]~"(cm)"))   # <- sin tag manual

# ---------- panel SR - serie temporal -----------------------------------
p_SR_ts <- ggplot(fitted_SR, aes(x = time, y = SR)) +
  geom_vline(data = cp_counts_L50, aes(xintercept = cp_year),
             linetype = "dashed", color = col_vline, linewidth = 0.4, alpha = 0.7) +
  geom_line(color = "black", linewidth = 0.5) +
  geom_point(color = "black", size = 1.8) +
  geom_segment(data = zonas_SR, aes(x = xmin, xend = xmax, y = y, yend = y),
               color = col_seg, linewidth = 1.2) +
  geom_point(data = zonas_SR, aes(x = xmin, y = y), color = col_seg, size = 2.5) +
  geom_point(data = zonas_SR, aes(x = xmax, y = y), color = col_seg, size = 2.5) +
  scale_x_continuous(breaks = seq(1996, 2024, by = 2), limits = c(1995.5, 2025)) +
  theme_bw() +
  theme(panel.grid   = element_blank(),
        axis.text.x  = element_text(hjust = 0.5, size = 9),
        axis.title   = element_text(size = 10),
        axis.title.x = element_blank(),
        plot.tag     = element_text(face = "bold", size = 11)) +
  labs(x = "Año", y = "SR (cm)")   # <- sin tag manual

# ============================================================
# FIGURA B: Boxplots por regimen
# ============================================================

file_par <- "R4_pars_selec_anc_temporada_logistic.xlsx"

datos <- read_excel(paste0(cin_int, file_par))
datos <- datos[datos$fit_comment == "OK", ]
datos$Year_graphic <- ifelse(datos$Temp == "I", 
                             datos$Year + 0.25, 
                             datos$Year + 0.75)
datos <- datos[datos$Temp_label != "2017-II", ]
datos <- datos[datos$Temp_label != "2023-I", ]

datos$L50_regimen <- ifelse(datos$Year >= 1996 & datos$Year <= 2001, 1,
                            ifelse(datos$Year >= 2002 & datos$Year <= 2016.75, 2, 3))
datos$SR_regimen  <- ifelse(datos$Year >= 1996 & datos$Year <= 2001, 1,
                            ifelse(datos$Year >= 2002 & datos$Year <= 2016.75, 2, 3))

datos$L50_regimen <- factor(datos$L50_regimen)
datos$SR_regimen  <- factor(datos$SR_regimen)

cols3 <- c("#5875A4", "#5FAEAE", "#D45C55")

res_L50 <- datos %>% group_by(L50_regimen) %>%
  summarise(u = round(mean(L50, na.rm = TRUE), 2),
            sd = round(sd(L50, na.rm = TRUE), 3),
            ymin = min(L50))
res_L50 <- left_join(res_L50, datos %>% group_by(L50_regimen) %>%
                       summarise(center = mean(Year)), by = "L50_regimen")

res_SR <- datos %>% group_by(SR_regimen) %>%
  summarise(u = round(median(SR, na.rm = TRUE), 2),
            sd = round(sd(SR, na.rm = TRUE), 3),
            ymin = min(SR))
res_SR <- left_join(res_SR, datos %>% group_by(SR_regimen) %>%
                      summarise(center = mean(Year)), by = "SR_regimen")

# ---------- panel L50 - boxplot -----------------------------------------
p_L50_box <- ggplot(datos, aes(x = L50_regimen, y = L50, fill = L50_regimen)) +
  geom_violin(trim = FALSE, alpha = 0.5, color = NA) +
  geom_boxplot(width = 0.2, alpha = 0.8, outlier.shape = NA) +
  geom_jitter(aes(color = L50_regimen), width = 0.08, size = 1.5, alpha = 0.6) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2, fill = "gray28", color = "black") +
  facet_wrap(~L50_regimen, nrow = 1, scales = "free_x",
             labeller = labeller(L50_regimen = c("1" = "1996-I - 2001-II",
                                                 "2" = "2002-I - 2016-II",
                                                 "3" = "2017-I - 2024-II"))) +
  scale_fill_manual(values = cols3) +
  scale_color_manual(values = cols3) +
  labs(x = "", y = expression(bold(L[50] (cm)))) +   # <- sin tag manual
  scale_y_continuous(breaks = seq(8.5, 17, by = 1.5), limits = c(8.5, 17),
                     minor_breaks = seq(8.5, 17, by = 0.5),
                     guide = guide_axis(minor.ticks = TRUE)) +
  theme_bw(base_size = 12) +
  theme(panel.border     = element_rect(color = "black", fill = NA),
        panel.grid       = element_blank(),
        strip.background = element_rect(fill = "grey85", color = "black"),
        strip.text       = element_text(face = "bold"),
        strip.placement  = "outside",
        axis.text        = element_text(color = "black", size = 10),
        axis.title       = element_text(face = "bold"),
        legend.position  = "none",
        axis.text.x      = element_blank(),
        axis.ticks.x     = element_blank(),
        axis.title.x     = element_blank(),
        panel.spacing    = unit(0.3, "lines"),
        plot.tag         = element_text(size = 12, face = "bold"),
        plot.tag.position = c(0.01, 0.97))

# ---------- panel SR - boxplot -------------------------------------------
p_SR_box <- ggplot(datos, aes(x = SR_regimen, y = SR, fill = SR_regimen)) +
  geom_violin(trim = FALSE, alpha = 0.5, color = NA) +
  geom_boxplot(width = 0.2, alpha = 0.8, outlier.shape = NA) +
  geom_jitter(aes(color = SR_regimen), width = 0.08, size = 1.5, alpha = 0.6) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2, fill = "gray28", color = "black") +
  facet_wrap(~SR_regimen, nrow = 1, scales = "free_x",
             labeller = labeller(SR_regimen = c("1" = "1996-I - 2003-II",
                                                "2" = "2004-I - 2017-II",
                                                "3" = "2018-I - 2024-II"))) +
  scale_fill_manual(values = cols3) +
  scale_color_manual(values = cols3) +
  labs(x = "", y = "SR (cm)") +   # <- sin tag manual
  scale_y_continuous(breaks = seq(0, 1.4, by = 0.2), limits = c(0, 1.4),
                     minor_breaks = seq(0, 1.4, by = 0.1),
                     guide = guide_axis(minor.ticks = TRUE)) +
  theme_bw(base_size = 12) +
  theme(panel.border     = element_rect(color = "black", fill = NA),
        panel.grid       = element_blank(),
        strip.background = element_rect(fill = "grey85", color = "black"),
        strip.text       = element_text(face = "bold"),
        strip.placement  = "outside",
        axis.text        = element_text(color = "black", size = 10),
        axis.title       = element_text(face = "bold"),
        legend.position  = "none",
        axis.text.x      = element_blank(),
        axis.ticks.x     = element_blank(),
        axis.title.x     = element_blank(),
        panel.spacing    = unit(0.3, "lines"),
        plot.tag         = element_text(size = 12, face = "bold"),
        plot.tag.position = c(0.01, 0.97))

# ============================================================
# COMBINAR: fila 1 = L50 (serie + boxplot) -> A) B)
#           fila 2 = SR  (serie + boxplot) -> C) D)
# ============================================================

fig_final <- (p_L50_ts | p_L50_box) / (p_SR_ts | p_SR_box) +
  plot_annotation(tag_levels = "A", tag_suffix = ")") &
  theme(plot.tag = element_text(face = "bold", size = 12))

fig_final

ggsave(paste0(cout_fig, "Figura_combinada_AB.png"),
       plot   = fig_final,
       width  = 34, height = 14, units = "cm", dpi = 180)

message("Figura guardada en: ", cout_fig, "Figura_combinada_AB.png")
