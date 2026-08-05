rm(list = ls()); gc(reset = T)

# dependencies -------------------------------------------------------------
require(lubridate) ; require(readxl)
require(bcp)       ; library(writexl)
library(tidyr)     ; library(dplyr)
library(ggplot2)   ; library(tidyselect)
library(purrr)
source("R/functions.R")

# Directory & config -------------------------------------------------------
cin      <- "Articulo/cin/"
cout     <- "Articulo/cout/"
file_par <- "R4_pars_selec_anc_temporada_logistic_CE.xlsx"
grid     <- F
iniTime  <- 1985
finTime  <- 2024.75
xcol     <- c("red", "blue", "darkgreen")
use_ts   <- TRUE  # TRUE = usa ts(), FALSE = usa datos$L50 directo

# Parámetros por temporada -------------------------------------------------
config_temporadas <- list(
  "I"  = list(prob = 0.1, output = "resultados_changepoints_L50_I.xlsx"),
  "II" = list(prob = 0.1, output = "resultados_changepoints_L50_II.xlsx")
)

# Carga y limpieza de datos (una sola vez) ---------------------------------
datos_raw <- read_excel(paste0(cin, file_par))
datos_raw <- datos_raw[datos_raw$fit_comment == "OK", ]
datos_raw <- datos_raw[datos_raw$Year >= 1996, ]
datos_raw$Year <- ifelse(datos_raw$Temp == "I",
                         datos_raw$Year + 0.25,
                         datos_raw$Year + 0.75)

# Función principal --------------------------------------------------------
run_bcp_temporada <- function(datos_raw, temporada, prob, cout, output_file,
                              grid, iniTime, finTime, xcol, use_ts = FALSE) {
  
  # Selección de serie según use_ts ----------------------------------------
  if (use_ts) {
    ts_L50 <- ts(data = datos_raw$L50, start = 1996, frequency = 2)
    idx    <- cycle(ts_L50) == ifelse(temporada == "I", 1, 2)
    x      <- as.numeric(ts_L50[idx])
    x_time <- as.numeric(time(ts_L50))[idx]  # <-- extrae el tiempo ANTES de filtrar
  } else {
    datos_T <- datos_raw[datos_raw$Temp == temporada, ]
    x       <- datos_T$L50
    x_time  <- datos_T$Year
  }
  
  # BCP --------------------------------------------------------------------
  set.seed(42)
  bcp_x <- bcp(x, p0 = 0.1, return.mcmc = FALSE)
  
  # Plot -------------------------------------------------------------------
  x_range <- c(min(x_time), finTime)  # rango real de los datos
  
  plot(x_time, x, type = "p", lwd = 1, pch = 16, cex = 0.75,
       col = 1, axes = F, xlab = "", ylab = "", 
       ylim = c(0.5, 1.3), xlim = x_range)
  
  if (grid) abline(h = seq(0, max(x), 4), v = seq(1996, 2025, 5),
                   lty = 1, col = "gray90", lwd = 0.75)
  
  fun.axis(iniTime = min(x_time), finTime = finTime)
  lines(x_time, bcp_x$posterior.mean, col = 1, lwd = 2)
  
  par(new = T)
  plot(x_time, bcp_x$posterior.prob, type = "l", lwd = 1, lty = 3,
       axes = F, xlab = "", ylab = "", col = xcol[3], 
       ylim = c(0.5, 0), xlim = x_range)
  # Changepoints -----------------------------------------------------------
  bcp_sum <- as.data.frame(summary(bcp_x))
  bcp_sum$id <- 1:length(x)
  bcp_sum$Probability <- round(bcp_sum$Probability, 2)
  
  sel   <- bcp_sum[which(bcp_x$posterior.prob >= prob), ]
  txt.t <- x_time[sel$id]
  
  txt.lwd <- table(txt.t)
  abline(v = as.numeric(names(txt.lwd)), lwd = txt.lwd * 2, col = xcol[3])
  box()
  title(main = paste("Temporada", temporada), 
        cex.main = 1.2, font.main = 2, col.main = "black")
  
  grouped_txt <- sapply(seq(1, length(txt.t), by = 2), function(i)
    paste(txt.t[i:min(i + 1, length(txt.t))], collapse = " "))
  txt.t_label <- paste(grouped_txt, collapse = "\n")
  mtext(text = txt.t_label, side = 3, adj = 0.95, line = -3,
        cex = 1, font = 1, col = xcol[1])
  
  # Resultados -------------------------------------------------------------
  df <- tibble(
    bcp      = as.numeric(bcp_x$posterior.mean),
    prob     = as.numeric(bcp_x$posterior.prob),
    time_bcp = x_time,
    year     = as.numeric(x_time)
  )
  
  fill_name <- file.path(cout, output_file)
  write_xlsx(df, fill_name)
  message("Guardado: ", fill_name)
  
  invisible(list(df = df, changepoints = txt.t))
}

# Ejecución para todas las temporadas --------------------------------------
resultados <- imap(config_temporadas, function(cfg, temporada) {
  message("\n=== Temporada ", temporada, " ===")
  run_bcp_temporada(
    datos_raw   = datos_raw,
    temporada   = temporada,
    prob        = cfg$prob,
    cout        = cout,
    output_file = cfg$output,
    grid        = grid,
    iniTime     = iniTime,
    finTime     = finTime,
    xcol        = xcol,
    use_ts      = use_ts
  )
})
