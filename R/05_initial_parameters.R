#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>><>><>><>#
# Author: Andrea                                                  #
# Description: Estimación de parámetros iniciales para L50 & SR   #
# 2026/07/03                                                      #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><#
rm(list = ls()); gc(reset = T)

library(readxl)
library(tidyverse)
source("R/functions.R")
# Directory -------------------------------------------------------------------------
cin       <- "input/"
cin_int   <- "output/"
cout_data <- "output/"
file_sel <- "03_selectivity_data.xlsx"

logistic_select <- function(Size, L50, SR) {
  1 / (1 + exp((L50 * log(3) / SR) - (Size * log(3) / SR)))}

# Code -------------------------------------------------------------------------

DataLong        <- read_excel(file.path(cin_int, file_sel))
DataLong$Survey <- as.character(DataLong$Survey)
DataLong$Year   <- as.numeric(DataLong$Year)
DataLong$Month  <- as.numeric(DataLong$Month)

survey <- unique(DataLong$Survey)
temp <- unique(DataLong$Temp_label)

out <- data.frame(temp = temp, Survey = survey, 
                  L50_0 = NA, SR_0 = NA,
                  L50 = NA, SR = NA, 
                  L50_Lower = NA, L50_Upper = NA,
                  SR_Lower = NA, SR_Upper = NA)


for (s in seq_along(survey)) {
  set.seed(1234 + s)
  print(survey[s])
  tmp <- DataLong[DataLong$Survey == survey[s], ]
  tallas <- tmp$Size
  catch <- tmp$CatchAbundance/sum(tmp$CatchAbundance)
  abun  <- tmp$SurveyAbundance/sum(tmp$SurveyAbundance)

  id_val  <- which(abun > 0 & catch > 0)
  tallas_val <- tallas[id_val]
  catch_val  <- catch[id_val]
  abun_val   <- abun[id_val]
  ratio_val  <- catch_val/abun_val
  
  ratio_val <- pmin(pmax(ratio_val, 0.001), 1.00)
  percentiles <- quantile(rep(tallas_val, round(catch_val*1000)), 
                          probs = c(0.25, 0.5, 0.75))
  
  L50_init <- percentiles["50%"] 
  L75_init <- percentiles["75%"]
  SR_init <-  0.2
  
  start = list(L50 = L50_init, SR = SR_init)
  lower = list(L50 = 8, SR = 0.01)
  upper = list(L50 = 17.5, SR = 2.2)
  
  modelo_inicial <- nls(
    ratio_val ~ 1 / (1 + exp((log(3)*(L50 - tallas_val)) / SR)),
    start = start, lower = lower,  upper = upper, algorithm = "port")
  
  coefs          <- coef(modelo_inicial)
  L50_init2 <- coefs["L50"]
  SR_init2  <- coefs["SR"]
  
  out$L50_0[s] <- L50_init
  out$SR_0[s]  <- SR_init
  out$L50[s] <- L50_init2
  out$SR[s]  <- SR_init2
  out$L50_Upper[s] <- upper$L50
  out$L50_Lower[s] <- lower$L50
  out$SR_Upper[s] <- upper$SR
  out$SR_Lower[s] <- lower$SR
}

write.csv(
  out,
  file = file.path(
    cout_data,
    "04_selectivity_initial_parameters.csv"
  ),
  row.names = FALSE
)


