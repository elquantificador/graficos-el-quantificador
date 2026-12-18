# ============================================================
# Experiencia exigida en ofertas de empleo: resumen para el gráfico 63
# Author: Daniel Sánchez Pazmiño
# Purpose: Resumir cuántas ofertas exigen experiencia (con o sin años),
#   cuántas aceptan sin experiencia y cuántas no la mencionan, por grupo
#   de nivel del cargo, y cuántos años piden los puestos de entrada que dan
#   una cifra. Viene del análisis del repo experiencia-exigida-ofertas.
# Inputs:  data/processed/jobs_ofertas_experiencia.rds
# Outputs: outputs/tables/jobs_experiencia_resumen.csv y
#   outputs/tables/jobs_experiencia_anios_entrada.csv
# ============================================================

# 0. Setup ----

library(dplyr)
library(forcats)
library(readr)
library(stringr)
library(tidyr)

dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)

# Un puesto de entrada es el que el portal marca Junior o Trainee, o el que
# lo dice en el título.
entry_title <- "pasante|practicante|trainee|junior|\\bjr\\b|auxiliar|ayudante"

category_levels <- c(
  "Exige experiencia, con años",
  "Exige experiencia, sin años",
  "No menciona experiencia",
  "Acepta sin experiencia"
)


# 1. Read inputs ----

offers <- readRDS("data/processed/jobs_ofertas_experiencia.rds") |>
  filter(all_cut) |>
  mutate(
    title_lower = str_to_lower(
      stringi::stri_trans_general(title, "Latin-ASCII")
    ),
    entry_level = seniority_level %in% c("Junior", "Trainee o pasante") |
      str_detect(title_lower, entry_title)
  )

# 2. Prepare data ----

# Cada oferta entra en los grupos que le corresponden; un puesto de entrada
# también cuenta en su nivel del portal.

groups <- bind_rows(
  offers |> mutate(group = "Todas las ofertas"),
  offers |>
    filter(entry_level) |>
    mutate(group = "Puestos de entrada (junior, pasante, auxiliar)"),
  offers |>
    filter(seniority_level == "Junior") |>
    mutate(group = "Junior (nivel del portal)"),
  offers |>
    filter(str_detect(title_lower, "pasante|practicante|trainee")) |>
    mutate(group = "Pasantes y practicantes (por título)"),
  offers |>
    filter(seniority_level %in% c("Semi senior", "Senior o semi senior")) |>
    mutate(group = "Semi senior"),
  offers |>
    filter(seniority_level == "Senior") |>
    mutate(group = "Senior"),
  offers |>
    filter(seniority_level == "Jefatura o gerencia") |>
    mutate(group = "Jefatura o gerencia")
)

# 3. Calculate estimates ----

# share_demanda cuenta todas las ofertas; share_con_postura deja fuera las que
# no mencionan experiencia y compara quienes la exigen con quienes la aceptan
# sin ella.

headlines <- groups |>
  summarise(
    offers_total = n(),
    offers_con_anios = sum(exp_category == category_levels[1]),
    offers_sin_anios = sum(exp_category == category_levels[2]),
    offers_no_menciona = sum(exp_category == category_levels[3]),
    offers_acepta_sin = sum(exp_category == category_levels[4]),
    offers_2_anios_o_mas = sum(exp_years_first >= 2, na.rm = TRUE),
    .by = group
  ) |>
  mutate(
    offers_exigen = offers_con_anios + offers_sin_anios,
    share_exigen = offers_exigen / offers_total,
    share_acepta_sin = offers_acepta_sin / offers_total,
    share_no_menciona = offers_no_menciona / offers_total,
    offers_con_postura = offers_exigen + offers_acepta_sin,
    share_exigen_con_postura = offers_exigen / offers_con_postura,
    share_acepta_con_postura = offers_acepta_sin / offers_con_postura,
    share_2_anios_entre_exigen = offers_2_anios_o_mas / offers_exigen,
    share_2_anios_entre_con_anios = offers_2_anios_o_mas / offers_con_anios,
    group = fct_relevel(
      group,
      "Todas las ofertas",
      "Puestos de entrada (junior, pasante, auxiliar)"
    )
  ) |>
  arrange(group)

# Entre los puestos de entrada que piden una cifra, cuántos años exigen. Se
# usa la primera cifra del texto; los tramos van por intervalos para no
# comparar decimales con ==. Menos de 1 año reúne los pedidos en meses.

entry_years <- offers |>
  filter(entry_level, !is.na(exp_years_first)) |>
  mutate(
    years_group = case_when(
      exp_years_first < 1 ~ "Menos de 1 año",
      exp_years_first < 2 ~ "1 año",
      exp_years_first < 3 ~ "2 años",
      .default = "3 años o más"
    ),
    years_group = factor(
      years_group,
      levels = c("Menos de 1 año", "1 año", "2 años", "3 años o más")
    )
  ) |>
  count(years_group, name = "offers") |>
  mutate(share = offers / sum(offers))

# 4. Write outputs ----

write_csv(headlines, "outputs/tables/jobs_experiencia_resumen.csv")
write_csv(entry_years, "outputs/tables/jobs_experiencia_anios_entrada.csv")

message("Resumen de experiencia exigida escrito en outputs/tables/")
