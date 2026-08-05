#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Codigo para análisis de selectividad      #
# con prueba de chow para breakpoint y medidas           #
#                                                        # 
#                                                        #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()) ; gc(reset = T)
library(ggplot2); library(readxl)
library(dplyr)  ; library(readr)
library(trend)  ; library(strucchange)
library(writexl)

# Directory -----------------------------------------------------------------
cin_int        <- "output/data/"
cout_data      <- "output/data/"
file_par       <- "R4_pars_selec_anc_temporada_logistic.xlsx"
file_break_L50 <- "resultados_changepoints_L50.xlsx"
file_break_SR  <- "resultados_changepoints_SR.xlsx"

# Datos base ----------------------------------------------------------------
datos <- read_excel(paste0(cin_int, file_par))
datos <- datos[datos$fit_comment == "OK", ]
datos <- datos[datos$Year >= 1996, ]
datos$Year_graphic <- ifelse(datos$Temp == "I",
                             datos$Year + 0.25,
                             datos$Year + 0.75)

# Función principal ---------------------------------------------------------
run_chow <- function(serie, year_graphic, file_break, cin_int, var_name, 
                     extra_years = NULL) {
  
  breaks   <- read_excel(file.path(cin_int, file_break), sheet = "breakpoints")
  cp_years <- na.omit(breaks$cp_year)
  
  # Combina los del bcp con los extras sin duplicados
  if (!is.null(extra_years)) {
    cp_years <- sort(unique(c(cp_years, extra_years)))
  }
  
  bp_idx <- sapply(cp_years, function(yr) which.min(abs(year_graphic - yr)))
  
  resultados <- lapply(seq_along(bp_idx), function(i) {
    test <- sctest(serie ~ 1, type = "Chow", point = bp_idx[i])
    data.frame(
      variable  = var_name,
      cp_year   = cp_years[i],
      bp_index  = bp_idx[i],
      statistic = round(test$statistic, 4),
      p_value   = round(test$p.value,   4),
      sig       = ifelse(test$p.value < 0.05, "*", "")
    )
  })
  
  do.call(rbind, resultados)
}

# Ejecución -----------------------------------------------------------------
extras <- c(2008.75, 2016.75)

chow_L50 <- run_chow(datos$L50, datos$Year_graphic, 
                     file_break_L50, cin_int, "L50", extra_years = extras)
chow_SR  <- run_chow(datos$SR,  datos$Year_graphic, 
                     file_break_SR,  cin_int, "SR",  extra_years = extras)

cat("\n--- Chow L50 ---\n"); print(chow_L50)
cat("\n--- Chow SR  ---\n"); print(chow_SR)

# Guardar -------------------------------------------------------------------
write_xlsx(list(L50 = chow_L50, SR = chow_SR),
           file.path(cout_data, "chow_resultados.xlsx"))

message("Guardado: chow_resultados.xlsx")
