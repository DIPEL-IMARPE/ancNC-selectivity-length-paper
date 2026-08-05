#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #
# Description: Codigo para estimar par L50 & SR          #
#               por flota                                #
#                                                        #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()) ; gc(reset = T)

# Dependencies -------------------------------------------------------------------------
library(tidyr)  ; library(dplyr); library(writexl)
library(ggplot2); library(readxl)

# Directory -------------------------------------------------------------------------
cin_flota <- "input/flota/"
cout_data <- "output/data/"
cout_fig  <- "output/figures/"
cin_int   <- "output/data/"

Catch_2023_2  <- "data_pond_Flota_dia_2024-01-13.csv"
Catch_2024_1  <- "data_pond_Flota_dia_2024-06-27.csv"
Catch_2024_2  <- "data_pond_Flota_dia_2025-01-24.csv"
Catch_2025_1  <- "data_pond_Flota_dia_2025-07-21.csv"
Catch_2025_2  <- "data_pond_Flota_dia_2026-01-12.csv"

file_survey   <- "in2-AbundanceAtSize.xlsx"
Survey_2025_1 <- "boot-2502-04-hf2-N&B.csv"
Survey_2025_2 <- "boot-2509-10-s4-N&B.csv"

# datos -------------------------------------------------------------------

Survey_2025_1 <- read.csv(file.path(cin_flota, Survey_2025_1), sep = ",")
Survey_2025_2 <- read.csv(file.path(cin_flota, Survey_2025_2), sep = ",")
Survey_total  <- read_excel(paste0(cin_int, file_survey))

Catch2023_2       <- read.csv(file.path(cin_flota, Catch_2023_2), sep = ",")
Catch2024_1       <- read.csv(file.path(cin_flota, Catch_2024_1), sep = ",")
Catch2024_2       <- read.csv(file.path(cin_flota, Catch_2024_2), sep = ",")
Catch2025_1       <- read.csv(file.path(cin_flota, Catch_2025_1), sep = ",")
Catch2025_2       <- read.csv(file.path(cin_flota, Catch_2025_2), sep = ",")

# survey ------------------------------------------------------------------

survey_old <- Survey_total %>%
  pivot_longer(
    cols = -SIZE,
    names_to = "Survey",
    values_to = "Survey_abundance"
  )

survey_2025_I <- Survey_2025_1 %>%
  transmute(
    SIZE = length,
    Survey = "CR.2502-04",        
    Survey_abundance = abundance_boot
  )

survey_2025_II <- Survey_2025_2 %>%
  transmute(
    SIZE = length,
    Survey = "CR.2509-10",        
    Survey_abundance = abundance_boot
  )

survey_all <- bind_rows(survey_old, survey_2025_I, survey_2025_II)

# catch -------------------------------------------------------------------

procesar_pesca <- function(df, flota, temporada) {
  df %>%
    slice_head(n = 30) %>%                     # siempre primeros 30
    summarise(across(X5:X20, sum)) %>%
    pivot_longer(
      cols = X5:X20,
      names_to = "SIZE",
      values_to = "abundance"
    ) %>%
    mutate(
      SIZE = as.numeric(sub("X", "", SIZE)),
      flota = flota
    )
}

pesca_long <- bind_rows(
  procesar_pesca(filter(Catch2023_2, tipo.de.flota == "ind"),
                 "CR. 2309-10_Acero"),
  procesar_pesca(filter(Catch2023_2, tipo.de.flota == "ind mad"),
                 "CR. 2309-10_Madera"),
  procesar_pesca(filter(Catch2024_1, tipo.de.flota == "ind"),
                 "CR. 2402-04_Acero"),
  procesar_pesca(filter(Catch2024_1, tipo.de.flota == "ind mad"),
                 "CR. 2402-04_Madera"),
  procesar_pesca(filter(Catch2024_2, tipo.de.flota == "ind"),
                 "CR. 2409-10*_Acero"),
  procesar_pesca(filter(Catch2024_2, tipo.de.flota == "ind mad"),
                 "CR. 2409-10*_Madera"),
  procesar_pesca(filter(Catch2025_1, tipo.de.flota == "ind"),
                 "CR.2502-04_Acero"),
  procesar_pesca(filter(Catch2025_1, tipo.de.flota == "ind mad"),
                 "CR.2502-04_Madera"),
  procesar_pesca(filter(Catch2025_2, tipo.de.flota == "ind"),
                 "CR.2509-10_Acero"),
  procesar_pesca(filter(Catch2025_2, tipo.de.flota == "ind mad"),
                 "CR.2509-10_Madera")
)

Catch_total <- pesca_long %>%
  separate(
    flota,
    into = c("Survey", "Arte"),
    sep = "_"
  ) %>%
  pivot_wider(
    names_from  = Arte,
    values_from = abundance,
    values_fill = 0
  )

# match -------------------------------------------------------------------

data_final <- survey_all %>%
  left_join(Catch_total, by = c("SIZE", "Survey"))

data_final_filtrada <- data_final %>%
  semi_join(
    Catch_total %>% distinct(Survey),
    by = "Survey"
  )

filename <- file.path(cout_data, "Data_flota.xlsx")
write_xlsx(data_final_filtrada, path = filename)

# relativización ----------------------------------------------------------

Datalong <- data_final_filtrada %>%
  group_by(Survey) %>%
  mutate(
    Survey_rel = 100 * Survey_abundance / sum(Survey_abundance, na.rm = TRUE)
  ) %>%
  ungroup()

Datalong <- Datalong %>%
  group_by(Survey) %>%
  mutate(
    Catch_Acero_rel  = 100 * Acero  / sum(Acero,  na.rm = TRUE),
    Catch_Madera_rel = 100 * Madera / sum(Madera, na.rm = TRUE)
  ) %>%
  ungroup()

# grafico -----------------------------------------------------------------

temp <- ggplot(Datalong, aes(x = SIZE)) +
  geom_area(aes(y = Survey_rel, fill = "prop"), alpha = 0.4) +
  geom_line(aes(y = Survey_rel, color = "prop"),linewidth = 1) +
  geom_smooth(aes(y = Catch_Acero_rel, color = "Pesca_Acero", 
                  fill = "Pesca_Acero"), linewidth = 0.8, se = FALSE, 
                  method = "loess", span = 0.2) +
  geom_smooth(aes(y = Catch_Madera_rel, color = "Pesca_Madera", 
                  fill = "Pesca_Madera"), linewidth = 0.8, se = FALSE, 
                  method = "loess", span = 0.2, linetype = "dashed") +
  geom_vline(xintercept = 12, color = "gray10", linetype = 3,
    linewidth = 0.4
  ) +
  facet_wrap(~ Survey, scales = "free_y") +
  labs(
    x = "Longitud total (cm)",
    y = "Frecuencia relativa (%)"
  ) +
  scale_fill_manual(
    values = c("prop" = "steelblue", "Pesca_Acero" = NA, "Pesca_Madera" = NA),
    breaks = c( "prop", "Pesca_Acero", "Pesca_Madera"),
    labels = c("Crucero", "Temporada \nde pesca - Acero",
               "Temporada \nde pesca - Madera"),
    name = NULL
  ) +
  
  scale_color_manual(
    values = c("prop" = "steelblue", "Pesca_Acero"  = "#191970", 
               "Pesca_Madera" = "#cd0000"),
    breaks = c( "prop", "Pesca_Acero", "Pesca_Madera"),
    labels = c(
      "Crucero",
      "Temporada \nde pesca - Acero",
      "Temporada \nde pesca - Madera"
    ),
    name = NULL
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.05)),
    limits = c(0, NA)
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.01)),
    limits = c(2, NA)
  ) +
  theme_bw() +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 8.3),
    axis.text = element_text(size = 8)
  )

temp

ggsave(file.path(cout_fig, "Tipo_flota.png"), plot = temp,
       width = 20, height = 7, units = "cm", dpi = 300)
