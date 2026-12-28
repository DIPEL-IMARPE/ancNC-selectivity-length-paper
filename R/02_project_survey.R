#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Proyecta vectores de crucero a pesca      #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = TRUE)

#install.packages("remotes")

# remotes::install_github(
#   "imarpe/popeProjection",
#   auth_token = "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"
# )

# Dependencies -----------------------------------------------------------------------------------------------------------------
require(lubridate) ; require(TropFishR)
require(stringr)   ; require(popeProjection)

# Directory ---------------------------------------------------------------

cin       <- "input/"
cout_data <- "output/"

file_proy   <- "survey_projection.csv"
file_survey <- "survey_length.csv"
file_catch  <- "catch_length.csv"

dir.create(cout_data, recursive = TRUE, showWarnings = FALSE)

# -----------------------------------------------------------------------------------------------------------------
dat_proy <- read.csv(
  file.path(cin, file_proy)
)

dat_survey <- read.csv(
  file.path(cin, file_survey)
)

dat_catch <- read.csv(
  file.path(cin, file_catch),
  check.names = FALSE
)

survey         <- (dat_proy$CRUCERO)
ab             <- list(a = 0.0036,  b = 3.2380)
marks_pesca    <- seq(5, 20, .5)
marks_survey   <- seq(2, 20, .5)
peso_pesca     <- ab$a*(marks_pesca^ab$b)
dat_proy$FECHA <- as.Date(dat_proy$FECHA, format = "%d/%m/%Y")

# pesca unit: 1e6

# -----------------------------------------------------------------------------------------------------------------
pop_out <- NULL
for(s in seq_along(survey)){
  print(survey[s])
  temp       <- dat_proy[dat_proy$CRUCERO == survey[s],]
  month      <- temp$PROYECCION
  seq_month  <- month
  time_pesca <- (temp$FECHA -  days(1)) %m+%  months(seq_month)
  time_pesca <- round(year(time_pesca) + (month(time_pesca))/12, 2)
  temp_pesca <- dat_catch[dat_catch$calDate %in% time_pesca,]
  if (length(month) != nrow(temp_pesca))  stop(paste("Error month: ", survey[s]))
  temp_pesca <- t(as.matrix(temp_pesca[, as.character(marks_pesca), drop = FALSE]))
  temp_pesca <- rbind(matrix(rep(0, 6), ncol = 1), temp_pesca)
  temp_survey <- dat_survey[str_detect( dat_survey$uniqName, survey[s]), ]
  if (nrow(temp_survey) == 0)  stop(paste("Error survey: ", survey[s]))
  temp_survey <- t( as.matrix(temp_survey[, paste0("N", marks_survey)]))
  
  pop <- projectPOPE(N = temp_survey, 
                     catch = t(temp_pesca), 
                     a     = ab$a, 
                     b     = ab$b, 
                     k     = 0.84, 
                     Linf  = 20.59 , 
                     sizeM = c(0, 8, 12), 
                     vectorM = c(0.83, 0.91, 1.29), 
                     freq = 12, 
                     sp = "anchoveta", 
                     Ts = 1)
  pop <- pop$N
  pop[pop < 0] <- 0
  matplot(t(pop), type = "l"); 
  mtext(survey[s], side = 3, cex = 3); 
  mtext(month, side = 1, cex = 3)
  pop_out <- rbind(pop_out, pop[nrow(pop),])
}

pop_out <- as.data.frame.matrix(pop_out)
colnames(pop_out) <- marks_survey
df_out <- data.frame(survey_poject = paste0(dat_proy$CRUCERO, "_", dat_proy$PROYECCION))
df_out <- cbind(df_out, pop_out)


filename <- file.path(cout_data, "01_survey_length_projected.csv")
write.csv(df_out, filename, row.names = FALSE)
