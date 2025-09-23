#Mariell Gutierrez Julio 2025 Girls Not Brides

#Nacimientos Mexico 2024 Fuente:Secretaria de Salud

library(tidyverse)
library(readxl)
library(janitor)

# Cargar bases
nacimientos <- read_rds("nacimientos_limpio_2024.rds")
poblacion <- read_csv("poblacion_ent.csv")
entidades <- read_excel("catalogos/ENTIDADES.xlsx", skip = 3) %>%
  rename(cve_ent = Clave, entidad_nombre = Descripción) %>%
  mutate(cve_ent = str_pad(as.character(cve_ent), 2, pad = "0"))

nacimientos <- nacimientos %>%
  left_join(entidades, by = c("entidadresidencia" = "entidad_nombre")) %>%
  mutate(cve_ent = str_pad(as.character(cve_ent), 2, pad = "0"))

write_rds(nacimientos, "nacimientos_limpio_2024.rds")


# Crear tabla final con mutate sin separar pasos
nacimientos_heatmap <- nacimientos %>%
  filter(rango_edad %in% c("10 a 14 años", "15 a 17 años")) %>%
  count(entidadresidencia, rango_edad, name = "nacimientos") %>%
  left_join(entidades, by = c("entidadresidencia" = "entidad_nombre")) %>%
  mutate(cve_ent = str_pad(as.character(cve_ent), 2, pad = "0")) %>%
  left_join(
    poblacion %>%
      filter(AÑO == 2024, SEXO == "Mujeres", EDAD %in% 10:17) %>%
      mutate(
        cve_ent = str_pad(as.character(CVE_GEO), 2, pad = "0"),
        rango_edad = case_when(
          EDAD <= 14 ~ "10 a 14 años",
          EDAD >= 15 ~ "15 a 17 años"
        )
      ) %>%
      group_by(cve_ent, rango_edad) %>%
      summarise(poblacion = sum(POBLACION, na.rm = TRUE), .groups = "drop"),
    by = c("cve_ent", "rango_edad")
  ) %>%
  mutate(tasa_por_10000 = round((nacimientos / poblacion) * 10000, 1)) %>%
  filter(!is.na(tasa_por_10000))  # quitar entidades con NA o que no aplican

library(ggplot2)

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

orden_estados <- nacimientos_heatmap %>%
  distinct(entidadresidencia) %>%
  arrange(entidadresidencia) %>%
  pull(entidadresidencia)

nacimientos_heatmap <- nacimientos_heatmap %>%
  mutate(entidadresidencia = factor(entidadresidencia, levels = rev(orden_estados)))


heatmap_nacimientos <- ggplot(nacimientos_heatmap, aes(x = rango_edad, y = reorder(entidadresidencia, entidadresidencia), fill = nacimientos)) +
  geom_tile(color = "white") +
  geom_text(aes(label = scales::comma(nacimientos)), size = 3, color = "black") +
  scale_fill_gradient(low = "#fdecea", high = paleta_gnb_contraste["Salmon"], name = "Total") +
  labs(
    title = "Nacimientos en niñas y adolescentes por entidad",
    subtitle = "Totales por grupo de edad, México 2024",
    x = "", y = ""
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 11),
    axis.text.y = element_text(size = 9),
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

heatmap_tasa <-ggplot(nacimientos_heatmap, aes(x = rango_edad, y = reorder(entidadresidencia, entidadresidencia), fill = tasa_por_10000)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(tasa_por_10000, 1)), size = 3, color = "black") +
  scale_fill_gradient(low = "#e0f7fa", high = paleta_gnb_contraste["Teal Medium"], name = "Tasa por\n10,000") +
  labs(
    title = "Tasa de nacimientos en menores por entidad",
    subtitle = "Por cada 10,000 mujeres de la misma edad, México 2024",
    x = "", y = ""
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 11),
    axis.text.y = element_text(size = 9),
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

write_csv(nacimientos_heatmap, "nacimientos_heatmap.csv")


# Guardar heatmap de nacimientos
ggsave("heatmap_nacimientos.svg", plot = heatmap_nacimientos, width = 10, height = 8, device = "svg", dpi = 300)

# Guardar heatmap de tasa
ggsave("heatmap_tasa.svg", plot = heatmap_tasa, width = 10, height = 8, device = "svg", dpi = 300)

