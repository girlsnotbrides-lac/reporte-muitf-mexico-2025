#### Mariell Gutierrez Girls Not Brides 2025####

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


violencias <- c("vio_edu", "vio_com", "vio_obs", "vio_fam", "vio_par", "vio_inf")

listas_vio <- lapply(violencias, function(vio) {
  encuesta %>%
    filter(!is.na(grupo_edad)) %>%
    filter(grupo_edad %in% c("15 a 17 años", "18 a 19 años", "20 a 24 años")) %>%
    mutate(grupo_edad = as.character(grupo_edad)) %>%
    mutate(grupo_edad = recode(grupo_edad,
                               "15 a 17 años" = "15-19",
                               "18 a 19 años" = "15-19",
                               "20 a 24 años" = "20-24")) %>%
    group_by(!!sym(vio), grupo_edad) %>%
    summarize(total = survey_total(na.rm = TRUE,
                                   vartype = c("ci"),
                                   level = 0.90, df = Inf)) %>%
    ungroup() %>%
    group_by(grupo_edad) %>%
    mutate(den = sum(total, na.rm = TRUE),
           den_low = sum(total_low, na.rm = TRUE),
           den_upp = sum(total_upp, na.rm = TRUE),
           per = total / den * 100,
           per_low = total_low / den_low * 100,
           per_upp = total_upp / den_upp * 100) %>%
    filter(!!sym(vio) == "Sí") %>%
    mutate(violencia = case_when(
      vio == "vio_edu" ~ "Escuela",
      vio == "vio_com" ~ "Comunitaria",
      vio == "vio_obs" ~ "Obstétrica",
      vio == "vio_fam" ~ "Familiar",
      vio == "vio_par" ~ "Pareja",
      vio == "vio_inf" ~ "Infancia",
    ))
})
violencias_bind <- bind_rows(listas_vio)



ggplot(violencias_bind, aes(x = violencia, y = per, fill = grupo_edad)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  geom_text(aes(label = paste0(round(per, 0), "%")),
            position = position_dodge(width = 0.9),
            vjust = -0.3, size = 4, family = "Adelle Lt") +
  scale_fill_manual(values = c("#AE4C90", "#FAA819")) +
  labs(
    title = "Porcentaje de mujeres de 15 a 24 años que vivieron violencia",
    subtitle = "Por tipo de violencia y grupo de edad",
    x = "Tipo de violencia", y = "Porcentaje (%)",
    fill = "Edad"
  ) +
  tema

library(here)
dir.create(here("output", "output"), recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = here::here("output", "output", "violencias_15a24.svg"),
  plot = last_plot(),
  device = "svg",
  width = 10,
  height = 6
)

#### violencia sexual ####


violencias <- c("sex_edu", "sex_com", "sex_fam", "sex_inf", "sex_par")

listas_sex <- lapply(violencias, function(vio) {
  encuesta %>%
    filter(!is.na(grupo_edad)) %>%
    filter(grupo_edad %in% c("15 a 17 años", "18 a 19 años", "20 a 24 años")) %>%
    mutate(grupo_edad = as.character(grupo_edad)) %>%
    mutate(grupo_edad = recode(grupo_edad,
                               "15 a 17 años" = "15-19",
                               "18 a 19 años" = "15-19",
                               "20 a 24 años" = "20-24")) %>%
    group_by(!!sym(vio), grupo_edad) %>%
    summarize(total = survey_total(na.rm = TRUE,
                                   vartype = c("ci"),
                                   level = 0.90, df = Inf)) %>%
    ungroup() %>%
    group_by(grupo_edad) %>%
    mutate(den = sum(total, na.rm = TRUE),
           den_low = sum(total_low, na.rm = TRUE),
           den_upp = sum(total_upp, na.rm = TRUE),
           per = total / den * 100,
           per_low = total_low / den_low * 100,
           per_upp = total_upp / den_upp * 100) %>%
    filter(!!sym(vio) == "Sí") %>%
    mutate(violencia = case_when(
      vio == "sex_edu" ~ "Escuela",
      vio == "sex_com" ~ "Comunitaria",
      vio == "sex_fam" ~ "Familiar",
      vio == "sex_inf" ~ "Infancia",
      vio == "sex_par" ~ "Pareja"
    ))
})

violencias_sexuales <- bind_rows(listas_sex)

grafico_vs <- ggplot(violencias_sexuales, aes(x = violencia, y = per, fill = grupo_edad)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9)) +
  geom_text(aes(label = paste0(round(per, 0), "%")),
            position = position_dodge(width = 0.9),
            vjust = -0.3, size = 4, family = "Adelle Lt") +
  scale_fill_manual(values = c("#5B8E7D", "#F3B23A")) +
  labs(
    title = "Porcentaje de mujeres de 15 a 24 años que vivieron violencia sexual",
    subtitle = "Por ámbito y grupo de edad",
    x = "Ámbito de violencia sexual", y = "Porcentaje (%)",
    fill = "Edad"
  ) +
  tema


dir.create(here::here("output", "graficas"), recursive = TRUE, showWarnings = FALSE)


ggsave(
  filename = here::here("output", "graficas", "violencias_sexuales.svg"),
  plot = grafico_vs,
  device = "svg",
  width = 10,
  height = 6,
  dpi = 300
)

