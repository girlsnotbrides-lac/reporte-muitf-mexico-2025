#Mariell Gutierrez Herrera Julio 2025

# Fuente: Nacimientos Secretaria de Salud 2024

library(dplyr)
library(readr)

# Asumiendo que tu dataframe se llama 'nacimientos'
tabla_totales_por_edad <- nacimientos %>%
  filter(edad >= 10, edad <= 17) %>%
  count(edad, name = "total") %>%
  mutate(
    porcentaje = round((total / sum(total)) * 100, 2)
  )

# Ver la tabla
print(tabla_totales_por_edad)

# Guardar como CSV
write_csv(tabla_totales_por_edad, "totales_por_edad.csv")

#Tasas por estado total menores

library(ggplot2)
library(dplyr)

# Asegúrate de que la tasa esté nombrada correctamente y ordenamos
tasa_menores_18 <- tasa_menores_18 %>%
  rename(tasa_por_10000 = tasa_por_1000) %>%
  arrange(desc(tasa_por_10000)) %>%
  mutate(entidadresidencia = factor(entidadresidencia, levels = rev(entidadresidencia)))

# Crear gráfica
ggplot(tasa_menores_18, aes(x = tasa_por_10000, y = entidadresidencia)) +
  geom_segment(aes(x = 0, xend = tasa_por_10000, y = entidadresidencia, yend = entidadresidencia),
               color = "#b04a4a", size = 1.2) +
  geom_point(color = "#8b0000", size = 4) +
  geom_vline(xintercept = 52.76, linetype = "dashed", color = "black", linewidth = 0.8) +
  annotate("text", x = 53, y = 1, label = "Tasa nacional", hjust = 0, color = "navy", fontface = "italic") +
  labs(
    title = "Tasa de nacimientos en menores de 18 años",
    subtitle = "Por cada 10,000 mujeres de 10 a 17 años. México, 2024",
    x = "Tasa por 10,000",
    y = NULL
  ) +
  theme_minimal(base_family = "Arial") +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank()
  )

ggsave("barras_tasa_estados.svg", width = 8, height = 10)

#Dumbbell de tasas por rango y estado

library(ggplot2)
library(dplyr)
library(tidyr)

# Preparamos la data como antes
dumbbell_data <- nacimientos_heatmap %>%
  select(entidadresidencia, rango_edad, tasa_por_10000, nacimientos) %>%
  pivot_wider(names_from = rango_edad, 
              values_from = c(tasa_por_10000, nacimientos),
              names_sep = "_") %>%
  rename(
    tasa_10_14 = `tasa_por_10000_10 a 14 años`,
    tasa_15_17 = `tasa_por_10000_15 a 17 años`,
    nac_10_14 = `nacimientos_10 a 14 años`
  ) %>%
  drop_na() %>%
  arrange(desc(tasa_15_17)) %>%
  mutate(entidadresidencia = factor(entidadresidencia, levels = rev(entidadresidencia)))

# Graficamos
ggplot(dumbbell_data, aes(y = entidadresidencia)) +
  geom_segment(aes(x = tasa_10_14, xend = tasa_15_17, yend = entidadresidencia),
               color = "#f4a261", size = 1.5) +
  geom_point(aes(x = tasa_10_14, color = "10 a 14 años"), size = 3) +
  geom_point(aes(x = tasa_15_17, color = "15 a 17 años"), size = 3) +
  geom_text(aes(x = tasa_10_14 - 10, label = tasa_10_14),
            size = 3, hjust = 1, color = "gray30") +
  geom_text(aes(x = tasa_15_17 + 10, label = tasa_15_17),
            size = 3, hjust = 1, color = "gray30") + # etiquetas suaves
  scale_color_manual(
    name = "Rango de edad",
    values = c("10 a 14 años" = "#f4a261", "15 a 17 años" = "#264653")
  ) +
  labs(
    title = "Comparativo de tasas de nacimientos por rango de edad",
    subtitle = "Tasa por cada 10,000 mujeres de 10 a 17 años por entidad. México, 2024",
    x = "Tasa por 10,000",
    y = NULL
  ) +
  theme_minimal(base_family = "Arial") +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank(),
    legend.position = "top"
  )

ggsave("dumbbell_tasas_rangos.svg",
       width = 10,
       height = 8,
       dpi = 300,
       device = "svg")

#barras stacked nacimientos por estado

library(dplyr)
library(ggplot2)

# Ordenar entidades por total de nacimientos
entidades_ordenadas <- nacimientos_menores_18 %>%
  arrange((nacimientos_menores_18)) %>%
  pull(entidadresidencia)

# Unir bases y preparar factor para orden
nacimientos_stacked <- nacimientos_heatmap %>%
  left_join(nacimientos_menores_18, by = c("entidadresidencia", "cve_ent")) %>%
  mutate(entidadresidencia = factor(entidadresidencia, levels = entidades_ordenadas))

# Gráfica
ggplot(nacimientos_stacked, aes(x = entidadresidencia,
                                y = nacimientos,
                                fill = rango_edad)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = nacimientos),
            position = position_stack(vjust = 0.5),
            size = 3,
            color = "white") +
  coord_flip() +
  scale_fill_manual(
    values = c("10 a 14 años" = "#F9844A", "15 a 17 años" = "#440154")
  ) +
  labs(
    title = "Nacimientos de niñas y adolescentes por entidad federativa",
    subtitle = "México, 2024 (10 a 17 años)",
    x = NULL,
    y = "Número de nacimientos",
    fill = "Rango de edad"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    panel.grid.major.y = element_blank()
  )

ggsave("nacimientos_stack_estados.svg", width = 10, height = 8, dpi = 300)
