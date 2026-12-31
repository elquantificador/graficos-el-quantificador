# ============================================================
# clean_google_trends_provincias.R
# Ordena el índice de interés por provincia y limpia los nombres.
# Requiere: data/raw/google_trends/gasolina_ecuador_provincias.csv
# Guarda:   data/processed/google_trends_provincias.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_google_trends_provincias.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "stringr"))

out_path <- "data/processed/google_trends_provincias.rds"

# Galápagos no tiene volumen suficiente y Google no le asigna índice.

provincias <- read.csv("data/raw/google_trends/gasolina_ecuador_provincias.csv") |>
  filter(!is.na(hits)) |>
  mutate(
    provincia = str_remove(location, " Province$|^Provincia de "),
    indice = as.numeric(hits)
  ) |>
  select(provincia, indice)

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(provincias, out_path)
message("Guardado: ", out_path)
