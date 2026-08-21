#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Codigo para analisis de tendencia y su    #
#                grafica                                 # 
# PENDING TASKS:                                         #
#   -                                                    #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)

# dependencias ------------------------------------------------------------
library(readxl)    ; library(ggplot2) 
library(dplyr)     ; library(patchwork)
library(gridExtra) ; library(purrr)
library(tidyr)     ; library(cowplot)
library(trend)

# directory & files  ---------------------------------------------------------------
cin_int  <- "output/data/"
cout_fig <- "output/figures/"

file_par <- "R4_pars_selec_anc_temporada_logistic.xlsx"

# datos -----------------------------------------------------------------

df <- read_excel(paste0(cin_int, file_par))
df <- df[df$fit_comment == "OK",]
df$Year_graphic <- ifelse(df$Temp == "I", 
                             df$Year + 0.25, 
                             df$Year + 0.75)

# analisis series de tiempo -----------------------------------------------

L50 <- ts(data = df$L50, start = 1996, frequency = 2)
SR <- ts(data = df$SR, start = 1996, frequency = 2)

# Caracterización ---------------------------------------------------------

ts_L50 <- decompose(L50)
ts_SR <- decompose(SR)

# tendencia ---------------------------------------------------------------

# Mann Kendall ------------------------------------------------------------

mk_L50 <- mk.test(L50)
mk_L50
mk_SR <- mk.test(SR)
mk_SR

# just_trend --------------------------------------------------------------

ajustar_spline <- function(x, y, lambda, n_boot = 200) {
  
  # spline principal
  fit <- smooth.spline(x, y, spar = lambda)
  
  pred_year <- seq(min(x), max(x), length.out = 300)
  pred_fit  <- predict(fit, pred_year)$y
  
  # bootstrap para banda de confianza
  boot_mat <- matrix(NA, nrow = n_boot, ncol = length(pred_year))
  
  for (b in 1:n_boot) {
    yb <- y + sample(residuals(lm(y ~ x)), replace = TRUE)
    fit_b <- smooth.spline(x, yb, spar = lambda)
    boot_mat[b, ] <- predict(fit_b, pred_year)$y
  }
  
  df_out <- data.frame(
    year = pred_year,
    fit = pred_fit,
    lo  = apply(boot_mat, 2, quantile, 0.025),
    hi  = apply(boot_mat, 2, quantile, 0.975)
  )
  
  df_out$lambda <- lambda
  return(df_out)
}

#----------------------------------------------------------
# APLICAR A TUS DOS PARÁMETROS
#----------------------------------------------------------

lambdas <- c(0.01, 0.1, 1)

res_param1 <- map_df(lambdas, ~ ajustar_spline(df$Year, df$L50, .x))
res_param2 <- map_df(lambdas, ~ ajustar_spline(df$Year, df$SR, .x))

# etiquetas
res_param1$param <- "Parámetro 1"
res_param2$param <- "Parámetro 2"

res <- rbind(res_param1, res_param2)

#----------------------------------------------------------
# GRÁFICO FINAL 
#----------------------------------------------------------

# --- PARAM 1 (L50) ---
p1 <- ggplot() +
  # serie de tiempo original (debajo)
  geom_line(data = df, aes(x = Year_graphic, y = L50), 
            color = "gray50", linewidth = 0.4, alpha = 0.6) +
  geom_point(data = df, aes(x = Year_graphic, y = L50), 
             color = "gray40", size = 1.5, alpha = 0.7) +
  # tendencia (encima)
  geom_ribbon(data = res_param1[res_param1$lambda == 1,],
              aes(x = year, ymin = lo, ymax = hi),
              fill = "mediumpurple4", alpha = 0.3) +
  geom_line(data = res_param1[res_param1$lambda == 1,],
            aes(x = year, y = fit),
            color = "mediumpurple4", linewidth = 1) +
  facet_grid(. ~ "1") +  # o quita el facet si ya no lo necesitas
  scale_x_continuous(breaks = seq(1995, 2025, by = 2), limits = c(1995, 2025)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        strip.background = element_blank(),
        strip.text = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10)) +
  labs(y = expression(L[50]), x = "Año")

# --- PARAM 2 (SR) ---
p2 <- ggplot() +
  geom_line(data = df, aes(x = Year_graphic, y = SR), 
            color = "gray50", linewidth = 0.4, alpha = 0.6) +
  geom_point(data = df, aes(x = Year_graphic, y = SR), 
             color = "gray40", size = 1.5, alpha = 0.7) +
  geom_ribbon(data = res_param2[res_param2$lambda == 1,],
              aes(x = year, ymin = lo, ymax = hi),
              fill = "green4", alpha = 0.3) +
  geom_line(data = res_param2[res_param2$lambda == 1,],
            aes(x = year, y = fit),
            color = "green4", linewidth = 1) +
  scale_x_continuous(breaks = seq(1995, 2025, by = 2), limits = c(1995, 2025)) +
  theme_bw() +
  theme(panel.grid = element_blank(),
        strip.background = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, size = 10)) +
  labs(y = "SR", x = "Año")

plot_grid(p1, p2, ncol = 2, align = "h")

filepng <- paste0(cout_fig, "tendencia_param.png")
dev.copy(png, filename = filepng,  width = 1800, height = 700, res = 180)
dev.off()


