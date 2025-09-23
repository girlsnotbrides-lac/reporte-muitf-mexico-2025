#Mariell Gutiérrez Herrera Julio 2025, Girls Not Brides

#nacimientos 2024 por localidad

library(tidyverse)
library(janitor)

#Importar base

nacimientos2 <- read_csv("Nacimientos_2024.csv")

#Limpiar base

nacimientos2 <- nacimientos2 %>%
  clean_names()


variables_interes <- c(
  "edad", "estadoconyugal", "entidadresidencia", "edadpadre", "localidadresidencia", "municipioresidencia")

nacimientos2 <- nacimientos2 %>%
  select(all_of(variables_interes))

localidades <- read_csv("AGEEML_20257132048353.csv")
head(localidades)

library(dplyr)
library(janitor)

# Limpiar nombres por si no lo has hecho aún
localidades <- localidades %>% clean_names()

# Filtrar duplicados solo con las columnas necesarias
localidades_filtradas <- localidades %>%
  distinct(cve_ent, cve_mun, cve_loc, .keep_all = TRUE)

# Unir usando las tres columnas clave
nacimientos2 <- nacimientos2 %>%
  left_join(localidades_filtradas,
            by = c("entidadresidencia" = "cve_ent",
                   "municipioresidencia" = "cve_mun",
                   "localidadresidencia" = "cve_loc"))

library(dplyr)

# Tabla de nacimientos de menores por ámbito (Urbano o Rural)
tabla_ambito_menores <- nacimientos2 %>%
  filter(edad < 18, ambito %in% c("U", "R")) %>%
  count(ambito, name = "total") %>%
  mutate(
    porcentaje = round(100 * total / 100635, 1),
    ambito = recode(ambito, "U" = "Urbano", "R" = "Rural")
  )

