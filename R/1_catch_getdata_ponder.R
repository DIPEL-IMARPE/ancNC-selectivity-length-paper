#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Codigo para la ponderación de la captura  #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = T)

# Dependencies ----------------------------------------------------------------------------------------------------
source("R/functions.R")

# Directory -------------------------------------------------------------------------------------------------------
cin  <- "cin/"
file <- "raw-catch-length-2302.csv"
cout <- "couts/"

# Code -------------------------------------------------------------------------
data <- read.csv(file.path(cin, file), header = T)
names(data)
fx <- rep(NA, nrow(data))

for(v in 1:nrow(data)){
  print(v)
  fx[v] <- weighing(vector = data[v,10:40], marks = seq(5, 20, 0.5), 
                    ab =  list(a = data$aWL[v], b = data$bWL[v]), 
                    wgt = data$catch[v])
  if(!is.na(fx[v])){
    data[v,10:40] <- data[v,10:40]*(fx[v])
  }
}


write.table(data, file.path(cin, file), sep = ",", 
            row.names = F)
