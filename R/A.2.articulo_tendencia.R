#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Codigo para plots de figuras
#                                                        # 
# PENDING TASKS:                                         #
#   - function (file1, file2, file3, global, sel)        #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)

# dependencias ------------------------------------------------------------
library(readxl)
library(trend)

# directory & files  ---------------------------------------------------------------
cin      <- "Articulo/cin/"
cout     <- "Articulo/cout/"
file_par <- "R4_pars_selec_anc_temporada_logistic_CE.xlsx"

# datos -----------------------------------------------------------------

data <- read_excel(paste0(cin, file_par))

data <- data[data$fit_comment == "OK", ]
data <- data[data$Year >= 1996, ]

# analisis series de tiempo -----------------------------------------------

L50 <- ts(data = data$L50, start = 1996, frequency = 2)
SR <- ts(data = data$SR, start = 1996, frequency = 2)

# Mann Kendall ------------------------------------------------------------

mk_L50 <- mk.test(L50)
mk_L50

mk_SR <- mk.test(SR)
mk_SR
  
plot(L50, type = "o", col = "blue", xlab = "Year", ylab = "L50")
plot(SR, type = "o", col = "red", xlab = "Year", ylab = "SR")
