#Mariell Gutierrez Herrera Julio 2025 Girls Not Brides

#Nacimientos México 2024 Secretaria de Salud

#Otras variables, % indigenas, habla indigena, abandono escuela

library(dplyr)


tabla_ind_est <- nacimientos %>%
  filter(edad >= 10 & edad <= 17) %>%
  summarise(
    total = n(),
    considera_indigena = sum(seconsideraindigena == "sí", na.rm = TRUE),
    habla_lengua = sum(hablalenguaindigena == "sí", na.rm = TRUE),
    interrumpio_estudios = sum(interrumpioestudios == "sí", na.rm = TRUE),
    trabaja = sum(trabajaactualmente == "sí", na.rm = TRUE) 
  ) %>%
  mutate(
    pct_indigena = round((considera_indigena / 100635) * 100, 1),
    pct_lengua = round((habla_lengua / 100635) * 100, 1),
    pct_interrumpio = round((interrumpio_estudios / 100635) * 100, 1),
    pct_trabaja = round((trabaja / 100635) * 100, 1) 
  ) %>%
  select(pct_indigena, pct_lengua, pct_interrumpio, pct_trabaja)


#numero de embarazos previo
library(dplyr)

tabla_embarazos_menores <- nacimientos %>%
  filter(edad < 18) %>%
  count(numeroembarazos, name = "total") %>%
  mutate(
    porcentaje = round((total / 100635) * 100, 1)
  )




#Jitter con diferencia de edad

library(ggplot2)
library(dplyr)
library(readr)

# Cargar el CSV
nacimientos_dif_edad <- read_csv("nacimientos_dif_edad.csv")

# Limpiar datos (quitar los 999)
nacimientos_dif_edad_limpio <- nacimientos_dif_edad %>%
  filter(edadpadre != 999)

# Calcular diferencia promedio
promedio_dif <- mean(nacimientos_dif_edad_limpio$diferencia_edad, na.rm = TRUE)
mediana_dif <- median(nacimientos_dif_edad_limpio$diferencia_edad, na.rm = TRUE)

install.packages("viridis")
library(viridis)

ggplot(nacimientos_dif_edad_limpio, aes(x = factor(edad), y = diferencia_edad, color = factor(edad))) +
  geom_jitter(width = 0.2, alpha = 0.3, size = 2) +
  geom_hline(yintercept = mean(nacimientos_dif_edad_limpio$diferencia_edad, na.rm = TRUE),
             linetype = "dashed", color = "#F85A3E", linewidth = 1) +
  scale_color_viridis_d(option = "plasma", name = "Edad madre") +
  labs(
    title = "Diferencia de edad entre madres menores de edad y padres",
    subtitle = "Cada punto representa un nacimiento en México 2024\nLínea punteada: promedio nacional",
    x = "Edad de la madre",
    y = "Diferencia de edad (padre - madre)",
    caption = "Fuente: Base de nacimientos 2024"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

ggsave("jitter_diferencia_edad.svg", width = 10, height = 7, dpi = 300, device = "svg")

#Rango de edad y diferencia

install.packages("ggtext")

library(tidyverse)
library(scales)
library(ggtext)
library(ggplot2)


# Calcular porcentaje por grupo
tabla_rango_edad_padre <- nacimientos %>%
  filter(edad < 18, edadpadre != 999, !is.na(rango_edad_padre)) %>%
  count(edad, rango_edad_padre) %>%
  group_by(edad) %>%
  mutate(pct = n / sum(n) * 100) %>%
  ungroup()

library(tidyverse)
library(scales)

# Reordenar los niveles para asegurar orden correcto en el eje y en la leyenda
rangos_ordenados <- c(
  "menores de 10", "10 a 14 años", "15 a 17 años", "18 a 25 años",
  "26 a 30 años", "31 a 40 años", "40 a 50 años", "50 a 60 años", "mayores de 60"
)

# Paleta de colores con contraste GNB
paleta_rangos_padre <- c(
  "menores de 10"    = "#FF6978",
  "10 a 14 años"     = "#FAA819",
  "15 a 17 años"     = "#AE4C90",
  "18 a 25 años"     = "#6B1E7D",
  "26 a 30 años"     = "#27414E",
  "31 a 40 años"     = "#66CBE1",
  "40 a 50 años"     = "#A7D6A6",
  "50 a 60 años"     = "#FFB5C9",
  "mayores de 60"    = "#E05858"
)

# Prepara los datos
grafico_rangos <- nacimientos %>%
  filter(!is.na(rango_edad_padre), !is.na(edad), edadpadre != 999, edad < 18) %>%
  mutate(rango_edad_padre = factor(rango_edad_padre, levels = rangos_ordenados)) %>%
  count(edad, rango_edad_padre, name = "total") %>%
  group_by(edad) %>%
  mutate(
    porcentaje = total / sum(total) * 100,
    etiqueta = ifelse(porcentaje > 2, paste0(round(porcentaje, 1), "%"), NA)
  ) %>%
  ungroup()

# Graficar
ggplot(grafico_rangos, aes(x = factor(edad), y = porcentaje, fill = rango_edad_padre)) +
  geom_col(position = "stack", color = "white", width = 0.8) +
  geom_text(aes(label = etiqueta), position = position_stack(vjust = 0.5), size = 3, color = "white") +
  scale_fill_manual(values = paleta_rangos_padre) +
  labs(
    title = "Distribución del rango de edad de los padres según edad de la madre",
    subtitle = "Madres menores de 18 años, México 2024",
    x = "Edad de la madre",
    y = "Porcentaje",
    fill = "Rango de edad del padre",
    caption = "Fuente: Base de nacimientos 2024"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold")
  )

# Guardar en SVG
ggsave("stacked_rangos_padre.svg", width = 12, height = 7, dpi = 300, device = "svg")
