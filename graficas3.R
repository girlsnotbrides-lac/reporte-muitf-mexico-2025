#Mariell Gutierrez Herrera Girls Not Brides Julio 2025

#Fuente:Nacimientos Secretaria de Salud

#Estado Civil

nacimientos_estado_civil <- nacimientos %>%
  filter(edad < 18) %>%
  count(estadoconyugal, name = "total") %>%
  mutate(
    porcentaje = round((total / sum(total)) * 100, 1)
  ) %>%
  arrange(desc(porcentaje))

write.csv(nacimientos_estado_civil, "nac_estadocivil.csv")

install.packages("treemapify")


library(dplyr)
library(ggplot2)
library(treemapify)

# Crear tabla con agrupación
estado_civil_menores <- nacimientos %>%
  filter(edad < 18, !estadoconyugal %in% c(NA, "SE IGNORA", "NO APLICA")) %>%
  mutate(estadoconyugal = case_when(
    estadoconyugal %in% c("CASADO(A)", "UNION LIBRE") ~ "CASADAS O EN UNIÓN",
    TRUE ~ estadoconyugal
  )) %>%
  count(estadoconyugal, name = "total") %>%
  mutate(
    porcentaje = round((total / sum(total)) * 100, 1),
    etiqueta = paste0(estadoconyugal, "\n", format(total, big.mark = ","), "\n", porcentaje, "%")
  )

# Actualizar paleta de colores
colores_estado_civil <- c(
  "CASADAS O EN UNIÓN" = "#FAA819",  # Mustard (puedes cambiarlo si quieres otro tono para destacar)
  "SOLTERO(A)"         = "#FA6152",  # Salmon
  "SEPARADO(A)"        = "#66CBE1",  # Sky Blue
  "DIVORCIADO(A)"      = "#6B1E7D",  # 8M Purple
  "VIUDO(A)"           = "#27414E",  # Teal Dark
  "NO ESPECIFICADO"    = "#A7D6A6"   # Bright Jade
)

# Graficar treemap
ggplot(estado_civil_menores, aes(
  area = total,
  fill = estadoconyugal,
  label = etiqueta
)) +
  geom_treemap(color = "white") +
  geom_treemap_text(
    colour = "white",
    place = "center",
    grow = TRUE,
    reflow = TRUE
  ) +
  scale_fill_manual(values = colores_estado_civil) +
  labs(
    title = "Estado conyugal de niñas y adolescentes que fueron madres",
    subtitle = "Menores de 18 años, México 2024",
    caption = "Fuente: Base de nacimientos 2024",
    fill = "Estado conyugal"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

# Guardar en SVG
ggsave("treemap_estado_conyugal.svg", width = 10, height = 7, dpi = 300, device = "svg")


 #por edades

library(dplyr)

# Total de nacimientos de menores
total_menores <- nacimientos %>%
  filter(edad >= 10, edad <= 17, !is.na(estadoconyugal)) %>%
  nrow()

# Tabla por edad y estado conyugal con porcentaje sobre el total nacional
tabla_edad_estado <- nacimientos %>%
  filter(edad >= 10, edad <= 17, !is.na(estadoconyugal)) %>%
  count(edad, estadoconyugal, name = "total") %>%
  mutate(
    porcentaje = round((total / total_menores) * 100, 1)
  ) %>%
  arrange(edad, desc(total))

write_csv(tabla_edad_estado, "tabla_edad_estado.csv")


#grafica de espejos#

library(tidyverse)

# Supongamos que tu tabla se llama tabla_edad_estado
# Agrupamos las categorías
tabla_edad_estado <- tabla_edad_estado %>%
  mutate(grupo = case_when(
    estadoconyugal %in% c("CASADO(A)", "UNION LIBRE") ~ "Casada o unión libre",
    estadoconyugal == "SOLTERO(A)" ~ "Soltera",
    TRUE ~ "Otro"
  )) %>%
  group_by(edad, grupo) %>%
  summarise(total = sum(total), .groups = "drop") %>%
  mutate(
    valor_plot = if_else(grupo %in% c("Soltera", "Otro"), -total, total),
    edad = as.character(edad)  # para que el eje X sea discreto
  )

# Colores según tu paleta GNB
colores_gnb <- c(
  "Casada o unión libre" = "#FAA819", # Mustard
  "Soltera" = "#6B1E7D",              # 8M Purple
  "Otro" = "#66CBE1"                  # Sky Blue
)

# Gráfico
ggplot(tabla_edad_estado, aes(x = edad, y = valor_plot, fill = grupo)) +
  geom_col() +
  geom_hline(yintercept = 0, color = "black", size = 0.5) +
  scale_fill_manual(values = colores_gnb, name = "Estado conyugal") +
  scale_y_continuous(labels = function(x) scales::comma(abs(x))) +
  labs(
    title = "Estado conyugal de niñas y adolescentes que tuvieron un nacimiento",
    subtitle = "México, 2024 (10 a 17 años)",
    x = "Edad",
    y = "Número de nacimientos"
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text.y = element_text(size = 10),
    axis.text.x = element_text(size = 10)
  )

ggsave("estado_espejo.svg", width = 10, height = 6, units = "in", dpi = 300)

 