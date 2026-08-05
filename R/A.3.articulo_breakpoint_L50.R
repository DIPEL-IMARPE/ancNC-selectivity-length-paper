#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #
# Description: Codigo para estimar puntos de quiebre     #
# para el parámetro L50                                  #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)

# dependencies -------------------------------------------------------------
require(lubridate) ; require(readxl)
require(bcp)       ; library(writexl)
library(tidyr)     ; library(dplyr)
library(ggplot2)   ; library(tidyselect)
library(purrr)
source("R/functions.R")

# Directory & config -------------------------------------------------------
sp       <- "anchoveta"
stock    <- "nc"
cin      <- "Articulo/cin/"
cout     <- "Articulo/cout/"
file_par <- "R4_pars_selec_anc_temporada_logistic_CE.xlsx"
grid     <- FALSE
iniTime  <- 1985
finTime  <- 2024.75
xcol     <- c("red", "blue", "darkgreen")
prob     <- 0.1
use_ts   <- FALSE  # TRUE = bcp sobre ts_L50, FALSE = bcp sobre datos$L50 directo

# Carga y limpieza de datos ------------------------------------------------
datos <- read_excel(paste0(cin, file_par))
datos <- datos[datos$fit_comment == "OK", ]
datos <- datos[datos$Year >= 1996, ]
#datos <- datos[datos$Temp_label != "2017-II",]
#datos <- datos[datos$Temp_label != "2023-I",]
datos$Year <- ifelse(datos$Temp == "I",
                     datos$Year + 0.25,
                     datos$Year + 0.75)

ts_L50 <- ts(data = datos$L50, start = 1996, frequency = 2)

# Función principal --------------------------------------------------------
run_bcp <- function(datos, ts_L50, prob, cout, grid, iniTime, finTime,
                    xcol, use_ts = TRUE) {
  
  # Serie a usar -----------------------------------------------------------
  x      <- ts_L50
  x_vec  <- as.numeric(time(x))
  x_data <- if (use_ts) as.numeric(x) else datos$L50
  
  # BCP --------------------------------------------------------------------
  set.seed(42)
  bcp_x <- bcp(x_data, p0 = 0.1, return.mcmc = FALSE)
  
  # Plot -------------------------------------------------------------------
  plot(x_vec, x, type = "p", lwd = 1, pch = 16, cex = 0.75,
       col = 1, axes = F, xlab = "", ylab = "", ylim = c(0.5, 1.3))
  
  if (grid) abline(h = seq(0, max(x), 4), v = seq(1996, 2025, 5),
                   lty = 1, col = "gray90", lwd = 0.75)
  
  fun.axis(iniTime = iniTime, finTime = finTime)
  lines(x_vec, bcp_x$posterior.mean, col = 1, lwd = 2)
  
  par(new = T)
  plot(x_vec, bcp_x$posterior.prob, type = "l", lwd = 1, lty = 3,
       axes = F, xlab = "", ylab = "", col = xcol[3], ylim = c(0.5, 0))
  
  abline(h = prob, lwd = 1, col = xcol[3])
  axis(4, las = 2, col = xcol[3], col.axis = xcol[3], labels = F, tcl = -0.2)
  
  # Changepoints -----------------------------------------------------------
  bcp_sum <- as.data.frame(summary(bcp_x))
  bcp_sum$id <- 1:length(x)
  bcp_sum$Probability <- round(bcp_sum$Probability, 2)
  
  sel   <- bcp_sum[which(bcp_x$posterior.prob >= prob), ]
  txt.t <- time(x)[sel$id]
  
  txt.lwd <- table(txt.t)
  abline(v = as.numeric(names(txt.lwd)), lwd = txt.lwd * 2, col = xcol[3])
  box()
  
  grouped_txt <- sapply(seq(1, length(txt.t), by = 2), function(i)
    paste(txt.t[i:min(i + 1, length(txt.t))], collapse = " "))
  txt.t_label <- paste(grouped_txt, collapse = "\n")
  mtext(text = txt.t_label, side = 3, adj = 0.95, line = -3,
        cex = 1, font = 1, col = xcol[1])
  
  # Resultados -------------------------------------------------------------
  n        <- length(x_vec)
  cp_years <- datos$Year[bcp_x$posterior.prob >= prob]
  
  df <- tibble(
    bcp      = as.numeric(bcp_x$posterior.mean),
    prob     = as.numeric(bcp_x$posterior.prob),
    year     = datos$Year,
    cp_year  = c(cp_years, rep(NA, n - length(cp_years)))
  )
  
  fill_name <- file.path(cout, "resultados_changepoints_L50.xlsx")
  write_xlsx(df, fill_name)
  message("Guardado: ", fill_name)
  
  invisible(list(df = df, changepoints = txt.t))
}

# Ejecución ----------------------------------------------------------------
resultados <- run_bcp(
  datos   = datos,
  ts_L50  = ts_L50,
  prob    = prob,
  cout    = cout,
  grid    = grid,
  iniTime = iniTime,
  finTime = finTime,
  xcol    = xcol,
  use_ts  = use_ts
)
