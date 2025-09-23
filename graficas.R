
library(tidyverse)
library(janitor)
library(ggplot2)
library(readxl)
install.packages("writexl")


nacimientos <- read_rds("nacimientos_limpio_2024.rds")

paleta_gnb_contraste <- c(
  "Mustard"     = "#FAA819",
  "Cerise"      = "#AE4C90",
  "Scarlet"     = "#DD3626",
  "Teal Dark"   = "#27414E",
  "Teal Medium" = "#1A6473",
  "Salmon"      = "#FA6152",
  "8M Purple"   = "#6B1E7D",
  "Sky Blue"    = "#66CBE1",
  "Bright Jade" = "#A7D6A6",
  "Slate Grey"  = "#303844"
)
#Mariell Gutierrez, Girls Not Brides, Junio 2025

# Total de nacimientos

# Total general
total_nacimientos <- nacimientos %>%
  summarise(total = n()) %>%
  pull(total)

# Tabla con acumulados
tabla_por_edad <- nacimientos %>%
  count(edad) %>%
  arrange(edad) %>%
  mutate(
    porcentaje = round((n / total_nacimientos) * 100, 2),
    acumulado_n = cumsum(n),
    acumulado_porcentaje = round(cumsum(porcentaje), 2)
  )

#tabla por rango de edad

tabla_por_rango <- nacimientos %>%
  count(rango_edad) %>%
  mutate(
    porcentaje = round((n / total_nacimientos) * 100, 2)
  ) %>%
  arrange(rango_edad)

#tasa de embarazos# 

poblacion <- read_csv("poblacion_ent.csv")

library(dplyr)

poblacion <- poblacion %>%
  rename(
    year = AÑO,
    entidad = ENTIDAD,
    cve_ent = CVE_GEO,
    edad = EDAD,
    sexo = SEXO,
    pob_ent = POBLACION
  ) %>%
  mutate(
    cve_ent = stringr::str_pad(as.character(cve_ent), width = 2, pad = "0")
  )


poblacion_menores_18 <- poblacion %>%
  filter(year == 2024, sexo == "Mujeres", edad < 18) %>%
  group_by(cve_ent) %>%
  summarise(poblacion_mujeres_menores_18 = sum(pob_ent, na.rm = TRUE))

# Leer el catálogo si no lo has leído aún en este script
entidades <- read_excel("catalogos/ENTIDADES.xlsx", skip = 3) %>%
  rename(cve_ent = Clave, entidad_nombre = Descripción) %>%
  mutate(cve_ent = str_pad(as.character(cve_ent), 2, pad = "0"))

# Vincular los nombres a la clave de entidad
nacimientos_menores_18 <- nacimientos %>%
  filter(edad < 18) %>%
  count(entidadresidencia) %>%
  left_join(entidades, by = c("entidadresidencia" = "entidad_nombre")) %>%
  rename(nacimientos_menores_18 = n)

# Asegúrate de que cve_ent esté con padding
nacimientos_menores_18 <- nacimientos_menores_18 %>%
  mutate(cve_ent = str_pad(cve_ent, 2, pad = "0"))

# Unir con población y calcular tasa
tasa_menores_18 <- nacimientos_menores_18 %>%
  left_join(poblacion_menores_18, by = "cve_ent") %>%
  mutate(tasa_por_1000 = round((nacimientos_menores_18 / poblacion_mujeres_menores_18) * 10000, 2))

# Total nacional de nacimientos en menores de edad
total_nac_menores_18 <- sum(nacimientos_menores_18$nacimientos_menores_18, na.rm = TRUE)

# Total nacional de mujeres menores de 18
total_pob_menores_18 <- sum(poblacion_menores_18$poblacion_mujeres_menores_18, na.rm = TRUE)

# Tasa por 1,000
tasa_nacional_menores_18 <- round((total_nac_menores_18/ total_pob_menores_18) * 10000, 2)

#Tasa rangos de edad por estado

nacimientos_rangos <- nacimientos %>%
  filter(!is.na(rango_edad)) %>%
  count(entidadresidencia, rango_edad) %>%
  left_join(entidades, by = c("entidadresidencia" = "entidad_nombre")) %>%
  mutate(cve_ent = str_pad(cve_ent, 2, pad = "0"))

nacimientos_rangos <- nacimientos_rangos %>%
  filter(rango_edad %in% c("10 a 14 años", "15 a 17 años"))


poblacion_rangos <- poblacion %>%
  filter(year == 2024, sexo == "Mujeres", edad >= 10, edad <= 17) %>%
  mutate(grupo_edad_menor = case_when(
    edad >= 10 & edad <= 14 ~ "10 a 14 años",
    edad >= 15 & edad <= 17 ~ "15 a 17 años"
  )) %>%
  group_by(cve_ent, grupo_edad_menor) %>%
  summarise(poblacion = sum(pob_ent), .groups = "drop")

poblacion_rangos <- poblacion_rangos %>%
  rename(rango_edad = grupo_edad_menor)


tasa_menores_rangos <- nacimientos_rangos %>%
  filter(rango_edad %in% c("10 a 14 años", "15 a 17 años")) %>%
  left_join(poblacion_rangos, by = c("cve_ent", "rango_edad")) %>%
  mutate(tasa_por_1000 = round((n / poblacion) * 1000, 2)) %>%
  select(cve_ent, entidadresidencia, rango_edad, n, poblacion, tasa_por_1000)

library(writexl)

write_xlsx(tasa_menores_rangos, "tasa_menores_rangos_2024.xlsx")


write_csv(tasa_menores_18, "tasa_menores_18.csv")

tabla_por_rango %>% count(rango_edad)

poblacion_rango_nacional <- poblacion %>%
  filter(year == 2024, sexo == "Mujeres", edad %in% 10:17) %>%
  mutate(rango_edad = case_when(
    edad >= 10 & edad <= 14 ~ "10 a 14 años",
    edad >= 15 & edad <= 17 ~ "15 a 17 años"
  )) %>%
  group_by(rango_edad) %>%
  summarise(poblacion = sum(pob_ent), .groups = "drop")

tabla_nacional_filtrada <- tabla_por_rango %>%
  filter(rango_edad %in% c("10 a 14 años", "15 a 17 años")) %>%
  select(rango_edad, nacimientos = n)

tasa_nacional_por_rango <- tabla_nacional_filtrada %>%
  left_join(poblacion_rango_nacional, by = "rango_edad") %>%
  mutate(tasa_por_1000 = round((nacimientos / poblacion) * 1000, 2))

#Tabla de casos y diferencias de edad menores de edad

nacimientos_dif_edad <- nacimientos %>%
  filter(between(edad, 10, 17)) %>%  # Solo madres de 10 a 17 años
  filter(!is.na(edadpadre), edadpadre > 0) %>%  # Solo casos válidos (sin NA, sin ceros)
  select(entidadresidencia, edad, edadpadre) %>%
  mutate(diferencia_edad = edadpadre - edad)



#promedio 

# Por entidad
promedio_por_entidad <- nacimientos_dif_edad %>%
  filter(edadpadre != 999) %>%
  group_by(entidadresidencia) %>%
  summarise(
    promedio_diferencia = round(mean(diferencia_edad, na.rm = TRUE), 2),
    total_casos = n()
  ) %>%
  arrange(desc(promedio_diferencia))

# Nacional
promedio_nacional <- nacimientos_dif_edad %>%
  filter(edadpadre != 999) %>%
  summarise(
    promedio_diferencia = round(mean(diferencia_edad, na.rm = TRUE), 2),
    total_casos = n()
  )

promedio_nacional <- nacimientos_dif_edad %>%
  summarise(
    promedio_diferencia = round(mean(diferencia_edad), 2),
    total_casos = n()
  )

write_csv(nacimientos_dif_edad, "nacimientos_dif_edad.csv")

write_csv(nacimientos_menores, "nacimientos_menores.csv")

##graficas## waaa

library(sf)
library(janitor)
library(dplyr)

library(sf)
library(janitor)

# Leer el shapefile y limpiar nombres
geo_estados <- st_read("geos/estados/Entidades_2010_5.shp") %>%
  janitor::clean_names()




tasa_menores_18 <- tasa_menores_18 %>%
  mutate(cve_ent = stringr::str_pad(as.character(cve_ent), 2, pad = "0"))

mapa_datos <- geo_estados %>%
  left_join(tasa_menores_18, by = "cve_ent")

library(ggplot2)
library(sf)
library(dplyr)
library(scales) # para usar format

# Usar una variante monocromática de la paleta GNB
color_monocromatico <- paleta_gnb_contraste[6]  # Elige el que prefieras

ggplot(mapa_datos) +
  geom_sf(aes(fill = nacimientos_menores_18), colour = "white", size = 0.2) +
  geom_sf_text(aes(label = scales::comma(nacimientos_menores_18)), 
               size = 3, color = "black", family = "sans") +
  scale_fill_gradient(low = "#f3e5f5", high = color_monocromatico,
                      name = "Nacimientos en\nmenores de 18 años") +
  labs(
    title = "Registro de nacimientos en niñas y adolescentes menores de 18 años",
    subtitle = "México 2024 por entidad federativa",
    caption = "Elaboración propia con datos de la base de nacimientos"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9),
    legend.position = "right"
  )
ggsave("mapa_nacimientos_menores.svg", width = 10, height = 8, dpi = 300, device = "svg")

