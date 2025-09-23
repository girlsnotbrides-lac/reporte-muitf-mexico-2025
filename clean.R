#Mariell Gutiérrez Herrera 27 de Junio 2025, Girls Not Brides

install.packages("janitor")
install.packages("readxl")
library(tidyverse)
library(janitor)

 #Importar base

nacimientos <- read_csv("Nacimientos_2024.csv")

#Limpiar base

nacimientos <- nacimientos %>%
  clean_names()


variables_interes <- c(
  "edad", "seconsideraindigena", "hablalenguaindigena", "estadoconyugal", 
  "resideextranjero", "entidadresidencia", 
  "numeroembarazos", "hijossobrevivientes", "sobrevivioparto", "escolaridad", "interrumpioestudios", 
  "claveocupacionhabitual", "trabajaactualmente", "edadpadre", 
  "lugarnacimiento", "entidadfederativaparto")

nacimientos <- nacimientos %>%
  select(all_of(variables_interes))

#rango de edad
nacimientos <- nacimientos %>%
  mutate(
    rango_edad = case_when(
      edad < 10 ~ "menores de 10",
      edad >= 10 & edad <= 14 ~ "10 a 14 años",
      edad >= 15 & edad <= 17 ~ "15 a 17 años",
      edad >= 18 & edad <= 22 ~ "18 a 22 años",
      edad >= 23 & edad <= 26 ~ "23 a 26 años",
      edad >= 27 & edad <= 30 ~ "27 a 30 años",
      edad > 30 ~ "mayores de 30",
      TRUE ~ NA_character_
    ),
    rango_edad = factor(rango_edad, levels = c(
      "menores de 10", "10 a 14 años", "15 a 17 años",
      "18 a 22 años", "23 a 26 años", "27 a 30 años", "mayores de 30"
    ))
  )

#limpiar sis y nos

vars_binarias <- c(
  "seconsideraindigena",
  "hablalenguaindigena",
  "resideextranjero",
  "sobrevivioparto",
  "interrumpioestudios",
  "trabajaactualmente"
)

nacimientos <- nacimientos %>%
  mutate(across(
    all_of(vars_binarias),
    ~ case_when(
      .x == 1 ~ "sí",
      .x == 2 ~ "no",
      TRUE ~ NA_character_
    )
  ))

#entidades
library(readxl)

entidades <- read_excel("catalogos/ENTIDADES.xlsx", skip = 4) %>%
  rename(clave = 1, descripcion = 2)


nacimientos <- nacimientos %>%
  mutate(
    entidadresidencia = as.integer(entidadresidencia),
    entidadfederativaparto = as.integer(entidadfederativaparto)
  ) %>%
  left_join(entidades, by = c("entidadresidencia" = "clave")) %>%
  select(-entidadresidencia) %>%
  rename(entidadresidencia = descripcion) %>%
  left_join(entidades, by = c("entidadfederativaparto" = "clave")) %>%
  select(-entidadfederativaparto) %>%
  rename(entidadfederativaparto = descripcion)

#municipios

nacimientos <- nacimientos %>%
  select(-municipioresidencia, -municipioparto)

#estado conyugal
estado_conyugal <- read_excel("catalogos/ESTADO_CONYUGAL.xlsx", skip = 3) %>%
  rename(clave = 1, descripcion = 2) %>%
  mutate(clave = as.integer(clave))

nacimientos <- nacimientos %>%
  left_join(estado_conyugal, by = c("estadoconyugal" = "clave")) %>%
  select(-estadoconyugal) %>%
  rename(estadoconyugal = descripcion)

#escolaridad
escolaridad_cat <- read_excel("catalogos/ESCOLARIDAD.xlsx", skip = 3) %>%
  rename(clave = 1, descripcion = 2) %>%
  mutate(clave = as.integer(clave))

nacimientos <- nacimientos %>%
  mutate(
    escolaridad = as.integer(escolaridad),  # Por si aún está como texto
    escolaridad_rango = case_when(
      escolaridad %in% c(1) ~ "sin educación",
      escolaridad %in% c(31, 32) ~ "básica",
      escolaridad %in% c(51, 52) ~ "secundaria",
      escolaridad %in% c(71, 72, 81, 82, 101, 102) ~ "superior",
      escolaridad %in% c(111, 112, 131, 132) ~ "técnica",
      escolaridad == 0 ~ NA_character_,
      TRUE ~ NA_character_
    )
  )

nacimientos <- nacimientos %>%
  select(-escolaridad) %>%
  rename(escolaridad = escolaridad_rango)

#ocupacion

# Leer y limpiar el catálogo de ocupación habitual
ocupacion <- read_excel("catalogos/OCUPACION_HABITUAL.xlsx", skip = 3) %>%
  rename(clave = 1, descripcion = 2) %>%
  mutate(clave = as.integer(clave))

# Asegurar tipo numérico en la base principal
nacimientos <- nacimientos %>%
  mutate(claveocupacionhabitual = as.integer(claveocupacionhabitual))

# Reemplazar y renombrar la variable como "ocupacion"
nacimientos <- nacimientos %>%
  left_join(ocupacion, by = c("claveocupacionhabitual" = "clave")) %>%
  select(-claveocupacionhabitual) %>%
  rename(ocupacion = descripcion)

#rango de edad del padre

nacimientos <- nacimientos %>%
  mutate(
    edadpadre = as.integer(edadpadre),  # Por si acaso viene como texto
    rango_edad_padre = case_when(
      edadpadre < 10 ~ "menores de 10",
      edadpadre >= 10 & edadpadre <= 14 ~ "10 a 14 años",
      edadpadre >= 15 & edadpadre <= 17 ~ "15 a 17 años",
      edadpadre >= 18 & edadpadre <= 25 ~ "18 a 25 años",
      edadpadre >= 26 & edadpadre <= 30 ~ "26 a 30 años",
      edadpadre >= 31 & edadpadre <= 40 ~ "31 a 40 años",
      edadpadre >= 41 & edadpadre <= 50 ~ "40 a 50 años",
      edadpadre >= 51 & edadpadre <= 60 ~ "50 a 60 años",
      edadpadre > 60 ~ "mayores de 60",
      TRUE ~ NA_character_
    ),
    rango_edad_padre = factor(rango_edad_padre, levels = c(
      "menores de 10", "10 a 14 años", "15 a 17 años", "18 a 25 años",
      "26 a 30 años", "31 a 40 años", "40 a 50 años", "50 a 60 años", "mayores de 60"
    ))
  )

#LUGAR NACIMIENTO

# Leer y limpiar el catálogo de lugar de nacimiento
lugarnacimiento_cat <- read_excel("catalogos/LUGAR_NACIMIENTO.xlsx", skip = 2) %>%
  rename(
    clave = 1,
    descripcion = 2
  ) %>%
  mutate(clave = as.integer(clave))


# Asegurar tipo numérico en la base principal
nacimientos <- nacimientos %>%
  mutate(lugarnacimiento = as.integer(lugarnacimiento))

# Reemplazar con nombres legibles
nacimientos <- nacimientos %>%
  left_join(lugarnacimiento_cat, by = c("lugarnacimiento" = "clave")) %>%
  select(-lugarnacimiento) %>%
  rename(lugarnacimiento = descripcion)

#GUARDAR#

write_csv(nacimientos, "nacimientos_limpio_2024.csv")
write_rds(nacimientos, "nacimientos_limpio_2024.rds")
