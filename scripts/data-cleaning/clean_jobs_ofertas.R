# ============================================================
# Limpiar ofertas de empleo
# Author: Daniel Sánchez Pazmiño
# Purpose: Apilar los cortes de ofertas de 2026, eliminar duplicados por
#   portal y anuncio, y separar dos universos: todas las ocupaciones de
#   Ecuador (ofertas_2026-*.csv son cortes de datos y tecnología;
#   ofertas_todas_2026-*.csv recoge todas las ocupaciones) y, dentro de ellas,
#   las de datos y tecnología (data_universe), que son las de los cortes
#   recogidos por términos de datos.
# Inputs:  data/raw/jobs_scrape/ofertas_2026-*.csv y data/raw/jobs_scrape/ofertas_todas_2026-*.csv
# Outputs: data/processed/jobs_ofertas_unicas.rds, jobs_ofertas_todas.rds y
#   jobs_ofertas_universo.rds (no se versionan: traen el texto de las ofertas)
# ============================================================

# 0. Setup ----

library(dplyr)
library(readr)
library(stringr)

raw_pattern <- "^ofertas_(?:todas_)?2026-[0-9]{2}-[0-9]{2}\\.csv$"

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

# 1. Read inputs ----

raw_files <- list.files("data/raw/jobs_scrape", pattern = raw_pattern, full.names = TRUE)

# Los cortes salen del mismo scraper y ya traen nombres en snake_case, así que
# no hace falta clean_names(). Se leen como texto y se apilan guardando la
# fecha del corte, que viene en el nombre del archivo.

ofertas_brutas <- read_csv(
  raw_files,
  col_types = cols(.default = "c"),
  id = "cut_path"
) |>
  mutate(
    cut_date = str_extract(cut_path, "[0-9]{4}-[0-9]{2}-[0-9]{2}"),
    cut_corpus = if_else(
      str_detect(cut_path, "ofertas_todas_"), "todas", "datos"
    )
  ) |>
  select(-cut_path)

# 2. Prepare data ----

# Una oferta que aparece en varios cortes se conserva una vez: la del corte
# más reciente y, a igualdad de fecha, la de descripción más larga.

ofertas_unicas <- ofertas_brutas |>
  mutate(description_length = str_length(coalesce(description, ""))) |>
  arrange(source, job_id, desc(cut_date), desc(description_length)) |>
  distinct(source, job_id, .keep_all = TRUE) |>
  select(-description_length)

# in_universe marca las ofertas de Ecuador. data_universe marca las de datos y
# tecnología: las que aparecieron en alguno de los cortes que el scraper
# recoge por términos de datos. No se usa job_family para esto: con todas las
# ocupaciones, la familia data_adjacent también cae en cargos como jefe de
# bodega, porque sus descripciones mencionan datos.

data_keys <- ofertas_brutas |>
  filter(cut_corpus == "datos", in_universe == "TRUE") |>
  distinct(source, job_id) |>
  mutate(data_universe = TRUE)

# all_cut marca las ofertas que estaban en el corte de todas las ocupaciones,
# una foto de un solo día con los sitemaps completos de Multitrabajos y Mipleo.

all_keys <- ofertas_brutas |>
  filter(cut_corpus == "todas", in_universe == "TRUE") |>
  distinct(source, job_id) |>
  mutate(all_cut = TRUE)

ofertas_todas <- ofertas_unicas |>
  filter(in_universe == "TRUE") |>
  left_join(data_keys, by = join_by(source, job_id)) |>
  left_join(all_keys, by = join_by(source, job_id)) |>
  mutate(
    data_universe = coalesce(data_universe, FALSE),
    all_cut = coalesce(all_cut, FALSE)
  )

ofertas_universo <- ofertas_todas |>
  filter(data_universe)

# 3. Write outputs ----

saveRDS(ofertas_unicas, "data/processed/jobs_ofertas_unicas.rds")
saveRDS(ofertas_todas, "data/processed/jobs_ofertas_todas.rds")
saveRDS(ofertas_universo, "data/processed/jobs_ofertas_universo.rds")

message(
  "Ofertas únicas: ", nrow(ofertas_unicas),
  "; de todas las ocupaciones: ", nrow(ofertas_todas),
  "; en datos y tecnología: ", nrow(ofertas_universo)
)
