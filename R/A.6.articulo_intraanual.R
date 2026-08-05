#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Codigo para boxplot, normalidad y         #
# evolución parametros (variación intraanual)            #
#                                                        # 
#                                                        #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)


# dependencias ------------------------------------------------------------
library(readxl) ; library(dplyr) ; library(cowplot)
library(ggplot2) ; library(tidyr) ; library(car)
library(patchwork); library(tseries)

# directory ---------------------------------------------------------------
cin         <- "Articulo/cin/"
cout        <- "Articulo/cout/"
file_par    <- "R4_pars_selec_anc_temporada_logistic_CE.xlsx" 

# code --------------------------------------------------------------------

datos <- read_excel(paste0(cin, file_par))
datos <- datos[datos$fit_comment == "OK",]
datos <- datos[datos$Year >= 1996,]

datos <- datos[datos$Temp_label != "2017-II",]
datos <- datos[datos$Temp_label != "2023-I",]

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

medias_por_regimen_L50 <- datos %>%
  group_by(L50_regimen) %>%
  summarise(media_regimen_L50 = mean(L50, na.rm = TRUE),
            sd_regimen_L50 = sd(L50, na.rm = TRUE))

datos <- datos %>%
  left_join(medias_por_regimen_L50, by = "L50_regimen")

datos$est_L50 <- (datos$L50 - datos$media_regimen_L50)/datos$sd_regimen_L50

# SR ----------------------------------------------------------------------

medianas_por_regimen_SR <- datos %>%
  group_by(SR_regimen) %>%
  summarise(mediana_regimen_SR = median(SR, na.rm = TRUE), 
            Q1 = quantile(SR, 0.25, na.rm = TRUE),
            Q3 = quantile(SR, 0.75, na.rm = TRUE))

datos <- datos %>%
  left_join(medianas_por_regimen_SR, by = "SR_regimen")

datos$est_SR <- (datos$SR - datos$mediana_regimen_SR) / (datos$Q3 - datos$Q1)

# normalidad --------------------------------------------------------------

# 1. Shapiro-Wilk_L50
shapiro_test <- shapiro.test(datos$L50)
print(shapiro_test) #p value < 0.05, no distribucion normal

# 2. Levene_L50
levene_test <- leveneTest(L50 ~ Temp, data = datos)
print(levene_test) #p value < 0.05, desiguales varianzas

# 1. Shapiro-Wilk_SR
shapiro_test <- shapiro.test(datos$SR)
print(shapiro_test)

# 2. Levene_SR
levene_test <- leveneTest(SR ~ Temp, data = datos)
print(levene_test)

# Pruebas-Wicolxon --------------------------------------------------------------

# L50 ----------------------------------------------------------

pares <- datos %>%
  select(Year, Temp, L50, est_L50, L50_regimen) %>%
  pivot_wider(
    names_from = Temp,
    values_from = c(L50, est_L50)  # ambas columnas a la vez
  ) %>%
  drop_na()

# ── PRUEBA GLOBAL: usar L50 estandarizado ──────────────────────────
wilcox_pareado <- wilcox.test(pares$est_L50_I, pares$est_L50_II,
                              paired = TRUE, exact = FALSE)
print(wilcox_pareado)
median(pares$est_L50_I - pares$est_L50_II)

# ── PRUEBAS POR RÉGIMEN: usar L50 original ─────────────────────────
resultados_L50 <- lapply(1:3, function(r) {
  sub <- pares[pares$L50_regimen == r, ]
  wilcox.test(sub$L50_I, sub$L50_II, paired = TRUE, exact = FALSE)
})
names(resultados_L50) <- paste0("regimen_", 1:3)

resultados_L50$regimen_1
resultados_L50$regimen_2
resultados_L50$regimen_3

# SR --------------------------------------------------------

pares1 <- datos %>%
  select(Year, Temp, SR, est_SR, SR_regimen) %>%
  pivot_wider(
    names_from = Temp,
    values_from = c(SR, est_SR)  # ambas columnas a la vez
  ) %>%
  drop_na()

# ── PRUEBA GLOBAL: usar SR estandarizado ──────────────────────────
wilcox_pareado1 <- wilcox.test(pares1$est_SR_I, pares1$est_SR_II,
                              paired = TRUE, exact = FALSE)
print(wilcox_pareado1)
median(pares1$est_SR_I - pares1$est_SR_II)
       
# ── PRUEBAS POR RÉGIMEN: usar L50 original ─────────────────────────
resultados_SR <- lapply(1:3, function(r) {
  sub <- pares1[pares1$SR_regimen == r, ]
  wilcox.test(sub$SR_I, sub$SR_II, paired = TRUE, exact = FALSE)
})
names(resultados_SR) <- paste0("regimen_", 1:3)

resultados_SR$regimen_1
resultados_SR$regimen_2
resultados_SR$regimen_3

# boxplot -----------------------------------------------------------------

# L50 ---------------------------------------------------------------------

L50_1 <- ggplot(data = datos, aes(x = Temp, y = est_L50, fill = Temp)) + 
  geom_boxplot(width = 0.2, alpha = 0.6, outlier.shape = NA) +  # sin outliers duplicados
  geom_violin(trim = FALSE, alpha = 0.5, color = NA) +
  geom_jitter(aes(color = Temp), width = 0.1, size = 1.5, alpha = 0.7) +  # puntos individuales
  stat_summary(fun = mean, geom = "point", shape = 23,          # media como diamante
               size = 2, fill = "gray28", color = "black") +
  scale_fill_manual(values = c("I" = "firebrick", "II" = "steelblue")) +
  scale_color_manual(values = c("I" = "firebrick", "II" = "steelblue")) +
  scale_x_discrete(labels = c("I" = "I Temporada", "II" = "II Temporada")) +
  labs(x = NULL, y = expression(bold(L[50](cm))), tag = "A)") +
  theme_bw() +
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid = element_blank(),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(face = "bold"),
    plot.tag = element_text(size = 12, face = "bold"),
    legend.position = "none",
    plot.tag.position = c(0.01, 1))

L50_1

# SR ----------------------------------------------------------------------

SR_1 <- ggplot(data = datos, aes(x = Temp, y = est_SR, fill = Temp)) + 
  geom_boxplot(width = 0.2, alpha = 0.6, outlier.shape = NA) +
  geom_violin(trim = FALSE, alpha = 0.5, color = NA) +
  geom_jitter(aes(color = Temp), width = 0.1, size = 1.5, alpha = 0.7) +
  stat_summary(fun = mean, geom = "point", shape = 23,
               size = 2, fill = "gray28", color = "black") +
  scale_fill_manual(values = c("I" = "firebrick", "II" = "steelblue")) +
  scale_color_manual(values = c("I" = "firebrick", "II" = "steelblue")) +
  scale_x_discrete(labels = c("I" = "I Temporada", "II" = "II Temporada")) +
  labs(x = NULL, y = "SR (cm)", tag = "B)") +
  theme_bw() +
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid = element_blank(),
    axis.text = element_text(color = "black", size = 10),
    axis.title = element_text(face = "bold"),
    plot.tag = element_text(size = 12, face = "bold"),
    legend.position = "none",
    plot.tag.position = c(0.01, 1))

SR_1

combined <- (L50_1 | SR_1)
combined

# guardar
ggsave(
  file.path(cout, "Variab_temp.png"),
  plot = combined,
  width = 17,
  height = 9,
  units = "cm",
  dpi = 300
)


# L50 ---------------------------------------------------------------------

L50_2 <- ggplot(data = datos, aes(x = Temp, y = est_L50, fill = Temp)) + 
  geom_boxplot(width = 0.3, alpha = 0.6, outlier.shape = NA) +  # sin outliers duplicados
  geom_violin(trim = FALSE, alpha = 0.5, color = NA) +
  geom_jitter(aes(color = Temp), width = 0.1, size = 1.5, alpha = 0.7) +  # puntos individuales
  facet_wrap(~L50_regimen, nrow = 1,
             labeller = labeller(L50_regimen = c(
               "1" = "R1 (1996-I a 2001-II)",
               "2" = "R2 (2002-I a 2016-II)",
               "3" = "R3 (2017-I a 2024-II)"
             ))) +
  stat_summary(fun = mean, geom = "point", shape = 23,          # media como diamante
               size = 1.5, fill = "gray28", color = "black") +
  scale_fill_manual(values = c("I" = "firebrick", "II" = "steelblue")) +
  scale_color_manual(values = c("I" = "firebrick", "II" = "steelblue")) +
  #scale_x_discrete(labels = c("I" = "I\n Temporada", "II" = "II\n Temporada")) +
  labs(x = NULL, y = "L50 (cm)", tag = "A)") +
  theme_bw() +
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid = element_blank(),
    axis.text = element_text(color = "black", size = 9),
    axis.text.x = element_blank(),
    axis.title = element_text(face = "bold"),
    plot.tag = element_text(size = 12, face = "bold"),
    legend.position = "none",
    plot.tag.position = c(0.01, 1))

L50_2


# SR ----------------------------------------------------------------------

SR_2 <- ggplot(data = datos, aes(x = Temp, y = est_SR, fill = Temp)) + 
  geom_boxplot(width = 0.3, alpha = 0.6, outlier.shape = NA) +
  geom_violin(trim = FALSE, alpha = 0.5, color = NA) +
  geom_jitter(aes(color = Temp), width = 0.1, size = 1.5, alpha = 0.7) +
  facet_wrap(~SR_regimen, nrow = 1,
             labeller = labeller(SR_regimen = c(
               "1" = "R1 (1996-I a 2001-II)",
               "2" = "R2 (2002-I a 2016-II)",
               "3" = "R3 (2017-I a 2024-II)"
             ))) +
  stat_summary(fun = mean, geom = "point", shape = 23,
               size = 1.5, fill = "gray28", color = "black") +
  scale_fill_manual(values = c("I" = "firebrick", "II" = "steelblue")) +
  scale_color_manual(values = c("I" = "firebrick", "II" = "steelblue")) +
  #scale_x_discrete(labels = c("I" = "I\n Temporada", "II" = "II\n Temporada")) +
  labs(x = NULL, y = "SR (cm)", tag = "B)") +
  theme_bw() +
  theme(
    panel.border = element_rect(color = "black", fill = NA),
    panel.grid = element_blank(),
    axis.text = element_text(color = "black", size = 9),
    axis.title = element_text(face = "bold"),
    plot.tag = element_text(size = 12, face = "bold"),
    legend.position = "none",
    plot.tag.position = c(0.01, 1))

SR_2

combined <- L50_2 /  SR_2

combined

# guardar
ggsave(
  file.path(cout, "Variab_param_temp_reg.png"),
  plot = combined,
  width = 17,
  height = 9,
  units = "cm",
  dpi = 300
)
