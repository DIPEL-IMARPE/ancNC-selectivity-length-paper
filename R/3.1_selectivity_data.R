#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #
# Description: Codigo para la construcción de base de    #
#              datos                                     #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()) ; gc(reset = T)

# Dependencies -------------------------------------------------------------------------
library(readxl)    ; library(writexl)  ; library(ggplot2)
library(cowplot)   ; library(reshape2) ; library(stringr)
library(lubridate) ; library(tidyr)    ; library(dplyr)
source("R/functions.R")

# Directory -------------------------------------------------------------------------
cin        <- "input/"
cin_int    <- "output/data/"
cout_data  <- "output/data/"
cout_fig   <- "output/figures/"

file_sample <- "tabla_match_selectivity.xlsx"
file_catch  <- "raw-catch-length-2302.xlsx"
file_survey <- "in2-AbundanceAtSize.xlsx"
file_proyec <- "tabla_proyecciones.csv"

marks_c <- seq(5, 20, 0.5) #marks

logistic_select <- function(Size, L50, SR) {
  1 / (1 + exp((L50 * log(3) / SR) - (Size * log(3) / SR)))}
# Code -------------------------------------------------------------------------

SamplesToFit  <- read_excel(file.path(cin, file_sample))
AbundanceData <- read_excel(file.path(cin_int, file_survey))
CatchSizeData <- read_excel(file.path(cin, file_catch))

#Samples
SamplesToFit$FE_CRUC <- as.Date(SamplesToFit$FE_CRUC, format = "%d/%m/%Y")
# head(SamplesToFit)
SamplesToFit <- SamplesToFit[SamplesToFit$USE == "TRUE", ]
SamplesToFit$Ano <- year(SamplesToFit$FE_CRUC)
SamplesToFit$Mes <- month(SamplesToFit$FE_CRUC)
SamplesToFit$Key <- paste(SamplesToFit$Ano, SamplesToFit$Mes, sep = "-")

# Catch
CatchSizeData$Key <- paste(CatchSizeData$YEAR, CatchSizeData$MONTH, sep = "-")
CatchDataLong <- melt(
  data = CatchSizeData[, c(as.character(marks_c), "Key")],
  id.vars = "Key"
)
names(CatchDataLong) <- c("Key", "Size", "Abundance")
id <- which(CatchDataLong$Key %in% SamplesToFit$Key)
DataObs <- CatchDataLong[id, ]
DataObs$IdToMatch <- paste(DataObs$Size, DataObs$Key, sep = "-")
tail(DataObs)

# Cruceros
IdSelect <- match(SamplesToFit$SURVEY, names(AbundanceData))
SamplesToFit$SURVEY[!SamplesToFit$SURVEY %in% names(AbundanceData)]
DataAbund <- AbundanceData[, c(1, IdSelect)]
DataLong <- melt(data = DataAbund, id.vars = "SIZE")
names(DataLong) <- c("Size", "Survey", "SurveyAbundance")
DataLong$Key <- SamplesToFit$Key[match(DataLong$Survey, SamplesToFit$SURVEY)]
DataLong$IdToMatch <- paste(DataLong$Size, DataLong$Key, sep = "-")
tail(DataLong)

# vinculacion
DataLong$CatchAbundance <- 0
DataLong$CatchAbundance[match(
  DataObs$IdToMatch,
  DataLong$IdToMatch
)] <- DataObs$Abundance
tail(DataLong)

DataLong <- separate(DataLong, Key, into = c("Year", "Month"), sep = "-")
DataLong$Temp_label <- SamplesToFit$TEMP[match(
  DataLong$Survey,
  SamplesToFit$SURVEY
)]
DataLong$Temp <- gsub(".*-(I{1,2})", "\\1", DataLong$Temp_label)


DataLong <- DataLong[, c("Size","Survey",
  "Temp_label", "Temp", "Year",
  "Month", "SurveyAbundance",
  "CatchAbundance"
)]

proyec <- read.csv(paste0(cin,file_proyec), sep = ",")
DataLong$proyec <- 0
DataLong$proyec[(DataLong$Survey %in% proyec$CRUCERO)] <- 1

filename <- file.path(cout_data, "R3_data_selectivity.xlsx")
write_xlsx(DataLong, path = filename)

# plot
data <- DataLong
data$Survey <- as.character(data$Survey)
data$Survey <- ifelse(data$proyec == 1, paste0(data$Survey, "*"), data$Survey)
data$Survey <- factor(data$Survey, levels = unique(data$Survey))

data <- data %>%
  group_by(Survey) %>%
  mutate(
    SurveyAbundance_rel = SurveyAbundance *
      100 /
      max(SurveyAbundance, na.rm = TRUE),
    CatchAbundance_rel = CatchAbundance *
      100 /
      max(CatchAbundance, na.rm = TRUE)
  ) %>%
  ungroup()

data_smooth <- data %>%
  group_by(Survey) %>%
  arrange(Size) %>%
  mutate(
    SurveySmooth = predict(loess(SurveyAbundance_rel ~ Size, span = 0.2))
  ) %>%
  mutate(SurveySmooth = ifelse(SurveySmooth < 0, 0, SurveySmooth)) %>%
  ungroup()

temp <- ggplot(data_smooth, aes(x = Size)) +
  geom_area(aes(y = SurveySmooth), color = "gray43" , alpha = 0.4) +
  geom_line(aes(y = SurveySmooth), color = "gray43", lwd = 1) +
  geom_smooth(
    aes(y = CatchAbundance_rel),
    color = "black",
    lwd = 0.8,
    se = FALSE,
    method = "loess",
    span = 0.2,
    alpha = 0.5
  ) +
  geom_vline(xintercept = 12, color = "gray10", linetype = 3, lwd = 0.4) +
  facet_wrap(~Survey, scales = "fixed", ncol = 8) +
  labs(x = "Longitud total (cm)", 
       y = "Frecuencia relativa (%)", 
       caption = "* Cruceros proyectados" ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.05)),
    limits = c(0, NA),
    breaks = seq(0, 100, 50)
  ) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.01)), limits = c(2, NA)) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 8.3),
    axis.text = element_text(size = 8),
    plot.caption = element_text(size = 9, hjust = 0, face = "italic"),
    # legend.position = "none"
  )

temp

ggsave(
  file.path(cout_fig, "R3_data_selectivity.png"),
  plot = temp,
  width = 12 * 1.8,
  height = 10 * 1.8,
  bg = "white",
  units = "cm",
  dpi = 300
)

unique(data$Survey)
