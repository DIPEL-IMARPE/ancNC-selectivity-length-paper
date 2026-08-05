#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
# Author: Andrea                                         #  
# Description: Union de bases de tallas crucero          #  
#                  general y proyectados                 #
#<><><><><><><><><><><><><><><><><><><><><><><><><><><><>#
rm(list = ls()); gc(reset = TRUE)


# Dependencies ------------------------------------------------------------

library(readr); library(writexl); library(readxl); library(dplyr)
library(tidyr); library(stringr); library(purrr) 

# Directory ---------------------------------------------------------------

cin       <- "input/"
cin_int   <- "output/data/"
cout_data <- "output/data/"

file_match  <- "tabla_match_selectivity.xlsx"
file_survey <- "anchovetaNC-baseTallas-Ver24-12-14.csv"
file_proyec <- "R2_cruceros_proyecciones.csv"

# Lectura de datos --------------------------------------------------------

base_match   <- read_excel(paste0(cin, file_match))
base_survey  <- read.csv(paste0(cin, file_survey), encoding = "latin1")
base_proyec  <- read.csv(paste0(cin_int, file_proyec), sep = ",") 

# Tallas de referencia (filas de la base final) ------------------------------
tallas_seq  <- seq(2, 20, by = 0.5)
cols_surv   <- paste0("N", tallas_seq)          
cols_proy <- paste0("X", as.character(tallas_seq))         

# Limpiar sufijo "_1"/"_2" de survey_poject en base proyectada --------------
base_proyec <- base_proyec %>%
  mutate(survey_clean = str_remove(survey_poject, "_[12]$"))

# Cruceros a trabajar (filtro == 1 en tabla_match_selectivity) ---------------
cruceros_trabajo <- base_match %>%
  filter(filtro == 1) %>%
  pull(SURVEY)

# Función que extrae el vector de tallas para un código dado -----------------
extraer_tallas <- function(codigo) {
  
  es_proyectado <- str_detect(codigo, "\\*$")
  codigo_limpio <- str_remove(codigo, "\\*$")
  
  if (es_proyectado) {
    fila      <- base_proyec %>% filter(survey_clean == codigo_limpio)
    cols_usar <- cols_proy
  } else {
    fila      <- base_survey %>% filter(name == codigo_limpio, filter == 1)
    cols_usar <- cols_surv
  }
  
  if (nrow(fila) == 0) {
    warning(paste("No se encontro data para:", codigo))
    return(rep(NA_real_, length(tallas_seq)))
  }
  if (nrow(fila) > 1) {
    warning(paste("Hay mas de una fila para:", codigo, "- se toma la primera"))
    fila <- fila[1, ]
  }
  
  as.numeric(fila[cols_usar])
}

# Construir base final --------------------------------------------------------
resultado <- map(cruceros_trabajo, extraer_tallas) %>%
  set_names(cruceros_trabajo) %>%
  as_tibble()

base_final <- bind_cols(tibble(SIZE = tallas_seq), resultado)

# Chequeo rapido: ningun crucero de trabajo quedo fuera -----------------------
faltantes <- setdiff(cruceros_trabajo, names(base_final)[-1])
if (length(faltantes) > 0) {
  warning(paste("Cruceros no encontrados en ninguna base:",
                paste(faltantes, collapse = ", ")))
}

# Guardar -----------------------------------------------------------------
write_xlsx(base_final, paste0(cout_data, "in2-AbundanceAtSize.xlsx"))


