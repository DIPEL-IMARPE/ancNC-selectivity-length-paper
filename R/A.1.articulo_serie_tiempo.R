#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Codigo para plots de serie de tiempo      #                                                        # 
# PENDING TASKS:                                         #
#   - function (file1, file2, file3, global, sel)        #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)

# dependencias ------------------------------------------------------------
library(readxl); library(ggplot2)
library(car); library(dplyr); 
library(patchwork);library(gridExtra)
library(tidyr)

# directory & files  ---------------------------------------------------------------
cin    <- "Articulo/cin/"
cout   <- "Articulo/cout/"
file_par <- "R4_pars_selec_anc_temporada_logistic_CE.xlsx"

# datos -----------------------------------------------------------------
 
datos <- read_excel(paste0(cin, file_par))
#datos <- datos[datos$fit_comment == "OK",]

datos$Year_graphic <- ifelse(datos$Temp == "I", 
                             datos$Year + 0.25, 
                             datos$Year + 0.75)

data <- datos[datos$Year >= 1996,]

# grafica -----------------------------------------------------------------
str(datos)

plot1 <- ggplot(datos, aes(x = Year_graphic)) +
  #geom_line(aes(y = L50), color = "black", linewidth = 0.5) +
  geom_point(aes(y = L50), color = "black", size = 3) +
  #geom_vline(xintercept = 1996, linetype = "dashed", color = "black") +
  geom_errorbar(aes(ymin = L50_Lower, ymax = L50_Upper), 
                width = 0, color = "black", alpha = 0.8,
                linewidth = 0.75) +
  geom_text(
    data = subset(datos, fit_comment != "OK"),
    aes(x = Year_graphic, y = 6.8, label = "*"),  # 👈 valor fijo
    vjust = 0,
    size = 7,
    color = "red"
  ) +
  scale_x_continuous(
    breaks = seq(1985, 2025, by = 3),
    expand = expansion(mult = c(0.019, 0.019)),
    minor_breaks = seq(1985, 2025, by = 0.5),
    guide = guide_axis(minor.ticks = TRUE)) +
  scale_y_continuous(breaks = seq(7, 18.5, by = 2),limits = c(6.8, NA),
                     minor_breaks = seq(7, 18.5, by = 0.5),
                     expand = expansion(mult = c(0.0005, 0.05)),
                     guide = guide_axis(minor.ticks = TRUE)) +
  labs(title = NULL, y = "L50 (cm)", tag = "A)") +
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
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = 8),
    plot.tag = element_text(size = 12, face = "bold"),
    plot.tag.position = c(0.005, 1),  # (x, y)
    legend.title = element_blank(),
    legend.position = "none")

plot1

plot2 <- ggplot(datos, aes(x = Year_graphic)) +
  #geom_line(aes(y = SR), color = "black", linewidth = 0.5) +
  geom_point(aes(y = SR), color = "black", size = 3) +
  #geom_vline(xintercept = 1996, linetype = "dashed", color = "black") +
  geom_errorbar(aes(ymin = SR_Lower, ymax = SR_Upper), 
                width = 0, color = "black", alpha = 0.8, 
                linewidth = 0.75 ) +
  geom_text(
    data = subset(datos, fit_comment != "OK"),
    aes(x = Year_graphic, y = -0.4, label = "*"),  # 👈 valor fijo
    vjust = 0,
    size = 7,
    color = "red"
  ) +
  scale_x_continuous(
    breaks = seq(1985, 2025, by = 3),
    expand = expansion(mult = c(0.019, 0.019)),
    minor_breaks = seq(1985, 2025, by = 0.5),
    guide = guide_axis(minor.ticks = TRUE)) +
  scale_y_continuous(breaks = seq(0, 3, by = 1),limits = c(-0.4, NA),
                     minor_breaks = seq(0, 3, by = 0.5),
                     expand = expansion(mult = c(0.0005, 0.05)),
                     guide = guide_axis(minor.ticks = TRUE)) +
  labs(title = NULL, y = "SR (cm)", tag = "B)") +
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
    axis.text.x = element_text(angle = 90, size = 9, vjust = 0.5),
    axis.text.y = element_text(size = 8),
    plot.tag = element_text(size = 12, face = "bold"),
    plot.tag.position = c(0.005, 1), 
    legend.title = element_blank(),
    legend.position = "none")


plot2

plot1/plot2

fileName = paste("Serie_completa_param")
dev.copy(png, filename = file.path(cout, paste0(fileName,".png")),
         width = 2700, height = 2000, res = 300)
dev.off()
