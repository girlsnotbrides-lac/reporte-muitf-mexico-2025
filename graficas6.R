#Mariell Gutierrez Herrera Julio 2025 Girls Not Brides

#Nacimientos México 2024 Secretaria de Salud

#Hombres menores

library(tidyverse)

# Filtrar casos donde el padre es menor de edad
padres_menores <- nacimientos %>%
  filter(!is.na(edadpadre), !is.na(edad), edadpadre < 18)

library(ggplot2)

# Scatter plot de padres menores
ggplot(padres_menores, aes(x = edadpadre, y = edad)) +
  geom_jitter(width = 0.3, height = 0.3, alpha = 0.5, color = "#FA6152", size = 2) +
  labs(
    title = "Relación de edad entre padres menores de 18 años y madres",
    x = "Edad del padre",
    y = "Edad de la madre",
    caption = "Fuente: Base de nacimientos 2024"
  ) +
  theme_minimal(base_size = 13)

# Guardar en SVG
ggsave("scatter_padres_menores.svg", width = 8, height = 6, dpi = 300, device = "svg")

#tabla de rangos del padre con menores madre

library(dplyr)
library(ggplot2)
library(scales)

# Crear tabla resumida
padres_por_rango <- nacimientos %>%
  filter(edad < 18, !is.na(rango_edad_padre), edadpadre != 999, rango_edad_padre != "SE IGNORA") %>%
  count(rango_edad_padre, name = "total") %>%
  mutate(
    porcentaje = round(100 * total / sum(total), 1),
    etiqueta = paste0(porcentaje, "%")
  )

# Visualización
ggplot(padres_por_rango, aes(x = rango_edad_padre, porcentaje, y = porcentaje)) +
  geom_col(fill = "#AE4C90") +
  geom_text(aes(label = etiqueta), hjust = -0.2, size = 4, color = "black")  +
  labs(
    title = "Edad del padre en nacimientos de madres menores de 18 años",
    subtitle = "Porcentaje por rango de edad",
    x = "Rango de edad del padre",
    y = "Porcentaje",
    caption = "Fuente: Base de nacimientos 2024"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))

# Guardar como SVG
ggsave("edades_padre.svg", width = 9, height = 6, dpi = 300, device = "svg")

sin_edad_padre <- nacimientos %>%
  filter(edad < 18) %>%
  summarise(
    total = n(),
    desconocidos = sum(is.na(edadpadre) | edadpadre == 999),
    porcentaje = round((desconocidos / total) * 100, 1)
  )

