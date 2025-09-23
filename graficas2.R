#
# Author: Mariell Gutiérrez
# Maintainer(s): Mariell Gutiérrez
# License: (c) Girls Not Brides LAC 2025
#
# -----------------------------------------------
# 

require(pacman)
p_load(tidyverse, here, janitor, srvyr, survey)

install.packages("survey")
library(survey)



tema <- theme_minimal() +
  theme(plot.title = element_text(size = 18, family = "Adelle Lt", hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(size = 14, family = "Adelle Lt", hjust = 0.5),
        plot.caption = element_text(size = 12, family = "Adelle Lt", hjust = 0, face = "italic"),
        axis.text = element_text(size = 12, family = "Adelle Lt", face = "bold"),
        axis.title = element_text(size = 14, family = "Adelle Lt"),
        legend.text = element_text(size = 12, family = "Adelle Lt", hjust = 0.5),
        legend.title = element_text(size = 12, family = "Adelle Lt", hjust = 0.5),
        strip.text = element_text(size = 14, face = "bold", family = "Adelle Lt"),
        legend.position="top")

colores <- c("#A7D6A6", "#AE4C90", "#FAA819", "#27414E", "#DD3626")

####violencia escolar adolescentes, jovenes y prevalencia ####

files <- list(data = here("clean_data/output/endireh_clean.rds"))

# Cargar datos limpios directamente
data <- readRDS(files$data)

# Configurar opciones generales
Sys.setlocale("LC_ALL", "es_ES.UTF-8") 
options(scipen = 9999)
options(survey.lonely.psu = "adjust")

# Diseñar objeto de encuesta

encuesta <- as_survey_design(
  data,
  ids = upm_dis,
  strata = est_dis,
  weights = fac_muj,
  nest = TRUE
)

####MUITF####

## MUITF nacional que reporta la endireh, el total y la prevalencia (20-24)

muitf <- encuesta %>%
  filter(!is.na(edad_union)) %>%
  group_by(edad_union) %>%
  summarize(
    total = survey_total(na.rm = TRUE, vartype = "ci", level = 0.90, df = Inf),
    .groups = "drop"
  ) %>%
  mutate(
    den = sum(total, na.rm = TRUE),
    den_low = sum(total_low, na.rm = TRUE),
    den_upp = sum(total_upp, na.rm = TRUE),
    per = total / den * 100,
    per_low = total_low / den_low * 100,
    per_upp = total_upp / den_upp * 100
  )

## prevalencia nacional ##

muitf_prevalencia <- encuesta %>%
  filter(!is.na(grupo_edad)) %>%
  mutate(muitf = case_when(
    edad_union %in% c("Menores de 10", "10 a 14 años", "15 a 17 años") ~ "Sí",
    edad_union %in% c("18 a 21 años", "Mayores de 21", "No esp/recuerda") ~ "No",
    TRUE ~ NA_character_
  )) %>%
  group_by(grupo_edad, muitf) %>%
  summarize(total = survey_total(na.rm = TRUE, vartype = "ci", level = 0.90, df = Inf),
            .groups = "drop_last") %>%
  group_by(grupo_edad) %>%
  mutate(
    den = sum(total, na.rm = TRUE),
    den_low = sum(total_low, na.rm = TRUE),
    den_upp = sum(total_upp, na.rm = TRUE),
    per = total / den * 100,
    per_low = total_low / den_low * 100,
    per_upp = total_upp / den_upp * 100
  ) %>%
  filter(muitf == "Sí")


## mapa de estados total de las mujeres ##

# Creamos la variable muitf (unión antes de los 18 años)
muitf_estados <- encuesta %>%
  mutate(muitf = case_when(
    edad_union %in% c("Menores de 10", "10 a 14 años", "15 a 17 años") ~ "Sí",
    edad_union %in% c("18 a 21 años", "Mayores de 21", "No esp/recuerda") ~ "No",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(cve_ent), !is.na(muitf)) %>%
  group_by(cve_ent, muitf) %>%
  summarize(total = survey_total(na.rm = TRUE, vartype = "ci", level = 0.90, df = Inf),
            .groups = "drop_last") %>%
  group_by(cve_ent) %>%
  mutate(
    den = sum(total, na.rm = TRUE),
    den_low = sum(total_low, na.rm = TRUE),
    den_upp = sum(total_upp, na.rm = TRUE),
    per = total / den * 100,
    per_low = total_low / den_low * 100,
    per_upp = total_upp / den_upp * 100
  ) %>%
  filter(muitf == "Sí")


library(sf)

# Cargar el shapefile
entidades <- st_read("C:/Users/mariell.gutierrez/OneDrive - Girls Not Brides/LAC/8M/MEXICO/ENDIREH/Entidades_2010_5.shp")


# Revisamos nombre del código de entidad en shapefile
names(entidades)  # Debería tener algo como "CVE_ENT" o "cve_ent"

# Aseguramos que cve_ent esté en mismo formato (numérico o caracter)
# En tu dataframe de datos
muitf_estados <- muitf_estados %>%
  mutate(cve_ent = str_pad(as.character(cve_ent), width = 2, pad = "0"))

entidades <- entidades %>%
  mutate(cve_ent = as.character(CVE_ENT))  # ajusta si tu columna tiene otro nombre

# Unión espacial
mapa_muitf <- entidades %>%
  left_join(muitf_estados, by = "cve_ent")

library(ggplot2)
library(sf)

library(ggplot2)
library(sf)
library(scales)

ggplot(mapa_muitf) +
  geom_sf(aes(fill = per), color = "white", size = 0.3) +
  scale_fill_gradientn(
    name = "% MUITF",
    colours = c("#FCE5CD", "#F4B183", "#C00000"),  
    limits = c(0, 40),
    breaks = seq(0, 40, 10),
    labels = function(x) paste0(x, "%"),
    na.value = "grey90"
  ) +
  geom_sf_text(
    aes(label = ifelse(!is.na(per), paste0(round(per, 0), "%"), "")),
    color = "black", size = 3.3, family = "Adelle Lt"
  ) +
  labs(
    title = "Porcentaje de mujeres que se casaron o unieron antes de los 18 años",
    subtitle = "Por entidad federativa",
    fill = "% MUITF"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold", family = "Adelle Lt"),
    plot.subtitle = element_text(hjust = 0.5, size = 13, family = "Adelle Lt"),
    legend.title = element_text(family = "Adelle Lt"),
    legend.text = element_text(family = "Adelle Lt")
  )

dir.create("output", recursive = TRUE, showWarnings = FALSE)

ggsave(here("output/output/mapa_muitf.svg"), width = 10, height = 6, dpi = 300)


## mapa de muitf por prevalencia 20 a 24 ##

edos_prevalencia <- encuesta %>%
  filter(grupo_edad == "20 a 24 años") %>%
  mutate(muitf = if_else(edad_union %in% c("Menores de 10", "10 a 14 años", "15 a 17 años"), "Sí", "No")) %>%
  group_by(cve_ent, muitf) %>%
  summarize(total = survey_total(na.rm = TRUE)) %>%
  ungroup() %>%
  group_by(cve_ent) %>%
  mutate(den = sum(total, na.rm = TRUE),
         porcentaje = total / den * 100) %>%
  filter(muitf == "Sí") %>%
  mutate(cve_ent = str_pad(cve_ent, 2, pad = "0"))  # ¡clave para unir con shapefile!

mapa_prevalencia <- entidades %>%
  left_join(edos_prevalencia, by = c("CVE_ENT" = "cve_ent"))

library(ggplot2)

ggplot(mapa_prevalencia) +
  geom_sf(aes(fill = porcentaje), color = "white", size = 0.2) +
  geom_sf_text(aes(label = paste0(round(porcentaje), "%")), size = 3, color = "black") +
  scale_fill_gradient(
    name = "% MUITF",
    low = "#D0BFFF",       # lila claro
    high = "#7209B7",      # morado intenso
    na.value = "grey90"
  ) +
  labs(
    title = "Porcentaje de mujeres de 20 a 24 años que se unieron antes de los 18",
    subtitle = "Por entidad federativa",
    fill = "% MUITF"
  ) +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14, family = "Adelle Lt"),
    plot.subtitle = element_text(hjust = 0.5, size = 12, family = "Adelle Lt"),
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 9)
  )

dir.create("output", recursive = TRUE, showWarnings = FALSE)

ggsave(here("output/output/mapa_prev_muitf.svg"), width = 10, height = 6, dpi = 300)


## razones ##

# Asegúrate de tener la encuesta ya creada
# encuesta <- as_survey_design(...)

razones_union_por_edad <- encuesta %>%
  filter(!is.na(edad_union), !is.na(razon_union)) %>%
  group_by(edad_union, razon_union) %>%
  summarize(total = survey_total(na.rm = TRUE,
                                 vartype = c("ci"),
                                 level = 0.90, df = Inf)) %>%
  ungroup() %>%
  group_by(edad_union) %>%
  mutate(den = sum(total, na.rm = TRUE),
         per = total / den * 100,
         per_low = total_low / den * 100,
         per_upp = total_upp / den * 100) %>%
  arrange(edad_union, desc(per))

## edad union vs edad de la pareja union ##

library(tidyverse)
library(survey)
library(srvyr)

# Agrupar y calcular proporciones por edad de la mujer y de la pareja
library(tidyverse)
library(survey)
library(srvyr)

colores8 <- c("#A7D6A6", "#AE4C90", "#FAA819", "#27414E",
              "#DD3626", "#8ECAE6", "#FFB4A2", "#6A4C93")


# Calcular proporciones
edad_union_pareja <- encuesta %>%
  filter(!is.na(edad_union), !is.na(edad_pareja_rangos)) %>%
  group_by(edad_union, edad_pareja_rangos) %>%
  summarize(
    total = survey_total(na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(edad_union) %>%
  mutate(
    den = sum(total, na.rm = TRUE),
    porcentaje = total / den * 100,
    label = ifelse(porcentaje > 4, paste0(round(porcentaje, 0), "%"), NA)  # solo mostrar si >4%
  )

# Gráfico de barras apiladas con etiquetas
ggplot(edad_union_pareja, aes(x = edad_union, y = porcentaje, fill = edad_pareja_rangos)) +
  geom_bar(stat = "identity", position = "stack", width = 0.8) +
  geom_text(aes(label = label), 
            position = position_stack(vjust = 0.5), 
            size = 4, family = "Adelle Lt", color = "white") +
  scale_fill_manual(values = colores8, name = "Edad de la pareja") +
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +
  labs(
    title = "Edad de las parejas según edad de unión de las mujeres",
    subtitle = "Porcentaje de mujeres por edad de su pareja al momento de la unión",
    x = "Edad de la mujer al momento de la unión",
    y = "Porcentaje (%)"
  ) +
  tema

ggsave(here("output/output/edades_union.svg"), width = 10, height = 6, dpi = 300)


## diferencia de edad ###

data <- data %>%
  mutate(
    # Solo calcular si ambas variables tienen valores válidos
    dif_edad = case_when(
      !is.na(edad_pareja) & !is.na(edad_union_valor) ~ edad_pareja - edad_union_valor,
      TRUE ~ NA_real_
    )
  )
encuesta <- as_survey_design(
  data,
  ids = upm_dis,
  strata = est_dis,
  weights = fac_muj,
  nest = TRUE
)


library(survey)
library(dplyr)


# Promedio para todas las que se unieron antes de los 18
dif_todas <- encuesta %>%
  filter(edad_union_valor < 18, !is.na(dif_edad)) %>%
  summarise(
    promedio = survey_mean(dif_edad, na.rm = TRUE, vartype = "ci", level = 0.90)
  )

# Promedio para las de 20-24 que se unieron antes de los 18
dif_jovenes <- encuesta %>%
  filter(grupo_edad == "20 a 24 años", edad_union_valor < 18, !is.na(dif_edad)) %>%
  summarise(
    promedio = survey_mean(dif_edad, na.rm = TRUE, vartype = "ci", level = 0.90)
  )

# Filtrar solo las de 20 a 24
stack_2024 <- encuesta %>%
  filter(grupo_edad == "20 a 24 años", !is.na(edad_union), !is.na(edad_pareja_rangos)) %>%
  group_by(edad_union, edad_pareja_rangos) %>%
  summarise(total = survey_total(na.rm = TRUE), .groups = "drop") %>%
  group_by(edad_union) %>%
  mutate(
    total_union = sum(total),
    porcentaje = total / total_union * 100,
    label = ifelse(porcentaje >= 5, paste0(round(porcentaje), "%"), "")
  )

# Elegir colores contrastantes
colores_edad_pareja <- c(
  "10 a 14 años" = "#bcb4df",
  "15 a 17 años" = "#9875aa",
  "18 a 25 años" = "#f7c5cc",
  "26 a 30 años" = "#e38b9e",
  "31 a 40 años" = "#c83349",
  "40 a 50 años" = "#850c30",
  "50 a 60 años" = "#39002c",
  "mayores de 60" = "#080101"
)

# Graficar
ggplot(stack_2024, aes(x = edad_union, y = porcentaje, fill = edad_pareja_rangos)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = label), position = position_stack(vjust = 0.5), color = "white", size = 3.5) +
  scale_fill_manual(values = colores_edad_pareja, name = "Edad de la pareja") +
  labs(
    title = "Edad de las parejas según edad de unión (mujeres 20-24 años)",
    subtitle = "Porcentaje de mujeres por edad de su pareja al momento de la unión",
    x = "Edad de la mujer al momento de la unión",
    y = "Porcentaje (%)"
  ) +
  tema

ggsave(here("output/output/edades_union_20a24.svg"), width = 10, height = 6, dpi = 300)

dif_por_rango <- encuesta %>%
  filter(grupo_edad == "20 a 24 años", edad_union_valor < 18, !is.na(dif_edad)) %>%
  mutate(edad_union_rango = case_when(
    edad_union_valor %in% 10:14 ~ "10 a 14 años",
    edad_union_valor %in% 15:17 ~ "15 a 17 años",
    TRUE ~ "Otro"
  )) %>%
  group_by(edad_union_rango) %>%
  summarise(prom = survey_mean(dif_edad, na.rm = TRUE, vartype = "ci"))

### violencias y muitf ###

data <- data %>%
  mutate(muitf = case_when(
    edad_union_valor < 18 ~ "Antes de los 18",
    edad_union_valor >= 18 ~ "18 o más",
    TRUE ~ NA_character_
  ))

# Convertimos nuevamente a encuesta
encuesta <- as_survey_design(
  data,
  ids = upm_dis,
  strata = est_dis,
  weights = fac_muj,
  nest = TRUE
)

violencias <- c("vio_edu", "vio_com", "vio_obs", "vio_fam", "vio_par", "vio_inf")

tabla_vio <- lapply(violencias, function(v) {
  encuesta %>%
    filter(!is.na(muitf)) %>%
    group_by(muitf, !!sym(v)) %>%
    summarize(total = survey_total(na.rm = TRUE)) %>%
    ungroup() %>%
    group_by(muitf) %>%
    mutate(
      per = total / sum(total, na.rm = TRUE) * 100
    ) %>%
    filter(!!sym(v) == "Sí") %>%
    mutate(violencia = v)
}) %>%
  bind_rows() %>%
  mutate(violencia = recode(violencia,
                            vio_edu = "Escuela",
                            vio_com = "Comunitaria",
                            vio_obs = "Obstétrica",
                            vio_fam = "Familiar",
                            vio_par = "Pareja",
                            vio_inf = "Infancia"))

library(ggplot2)

ggplot(tabla_vio, aes(x = violencia, y = per, fill = muitf)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = paste0(round(per, 1), "%")),
            position = position_dodge(width = 0.9),
            hjust = -0.1, size = 3.5, family = "Adelle Lt") +
  coord_flip() +
  scale_fill_manual(values = c("#AE4C90", "#FAA819")) +
  labs(
    title = "Porcentaje de mujeres que vivieron violencias",
    subtitle = "Comparación entre quienes se unieron antes o después de los 18 años",
    x = "", y = "Porcentaje (%)",
    fill = "Edad al momento de la unión"
  ) +
  tema

ggsave(here("output/output/violencias_muitf.svg"), width = 10, height = 6, dpi = 300)

violencias_sex <- c("sex_edu", "sex_com", "sex_fam", "sex_inf", "sex_par")

tabla_sex <- lapply(violencias_sex, function(v) {
  encuesta %>%
    filter(!is.na(muitf)) %>%
    group_by(muitf, !!sym(v)) %>%
    summarize(total = survey_total(na.rm = TRUE)) %>%
    ungroup() %>%
    group_by(muitf) %>%
    mutate(
      per = total / sum(total, na.rm = TRUE) * 100
    ) %>%
    filter(!!sym(v) == "Sí") %>%
    mutate(violencia = v)
}) %>%
  bind_rows() %>%
  mutate(violencia = recode(violencia,
                            sex_edu = "Escuela",
                            sex_com = "Comunitaria",
                            sex_fam = "Familiar",
                            sex_inf = "Infancia",
                            sex_par = "Pareja"))

ggplot(tabla_sex, aes(x = violencia, y = per, fill = muitf)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = paste0(round(per, 1), "%")),
            position = position_dodge(width = 0.9),
            hjust = -0.1, size = 3.5, family = "Adelle Lt") +
  coord_flip() +
  scale_fill_manual(values = c("#AE4C90", "#FAA819")) +
  labs(
    title = "Porcentaje de mujeres que vivieron violencias sexuales",
    subtitle = "Comparación entre quienes se unieron antes o después de los 18 años",
    x = "", y = "Porcentaje (%)",
    fill = "Edad al momento de la unión"
  ) +
  tema

ggsave(here("output/output/violencias_sex_muitf.svg"), width = 10, height = 6, dpi = 300)

### indigenas muitf ####

prev_indigena <- encuesta %>%
  filter(ind == "Sí") %>%
  mutate(muitf_ind = if_else(edad_union %in% c("Menores de 10", "10 a 14 años", "15 a 17 años"), "Sí", "No")) %>%
  group_by(muitf_ind) %>%
  summarize(total = survey_total(na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    den = sum(total, na.rm = TRUE),
    porcentaje = total / den * 100
  ) %>%
  filter(muitf_ind == "Sí")

prev_indigena_joven <- encuesta %>%
  filter(ind == "Sí", grupo_edad == "20 a 24 años") %>%
  mutate(muitf_ind = if_else(edad_union %in% c("Menores de 10", "10 a 14 años", "15 a 17 años"), "Sí", "No")) %>%
  group_by(muitf_ind) %>%
  summarize(total = survey_total(na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(
    den = sum(total, na.rm = TRUE),
    porcentaje = total / den * 100
  ) %>%
  filter(muitf_ind == "Sí")

# Lista de variables de interés
indicadores <- c("vio_edu", "vio_com", "vio_obs", "vio_fam", "vio_inf", "vio_par",
                 "sex_edu", "sex_com", "sex_fam", "sex_inf", "sex_par",
                 "decisiones", "niv")

# Tabla: prevalencias solo entre mujeres indígenas con MUITF
encuesta <- encuesta %>%
  mutate(muitf_ind = case_when(
    ind == "Sí" & edad_union_valor < 18 ~ "Sí",
    ind == "Sí" & edad_union_valor >= 18 ~ "No",
    TRUE ~ NA_character_
  ))

violencias_sex <- c("sex_edu", "sex_com", "sex_fam", "sex_inf", "sex_par")

tabla_ind_muitf_solo <- lapply(indicadores, function(var) {
  encuesta %>%
    filter(muitf_ind == "Sí", !is.na(.data[[var]])) %>%
    group_by(.data[[var]]) %>%
    summarize(total = survey_total(na.rm = TRUE)) %>%
    mutate(variable = var) %>%
    rename(valor = 1)
}) %>%
  bind_rows() %>%
  group_by(variable) %>%
  mutate(porcentaje = total / sum(total) * 100) %>%
  filter(valor == "Sí" | valor %in% c("Primaria", "Sin escolaridad", "Decisiones autónomas"))
