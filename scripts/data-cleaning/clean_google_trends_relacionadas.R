# ============================================================
# clean_google_trends_relacionadas.R
# Ordena las consultas relacionadas con "gasolina" que más subieron.
# Requiere: data/raw/google_trends/gasolina_ecuador_relacionadas.csv
# Guarda:   data/processed/google_trends_relacionadas.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_google_trends_relacionadas.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr"))

data_path <- "data/raw/google_trends/gasolina_ecuador_relacionadas.csv"
out_path <- "data/processed/google_trends_relacionadas.rds"

# Las consultas con "Breakout" no traen porcentaje.

subidas <- read_csv(data_path, col_types = "cccD") |>
  filter(tipo == "rising") |>
  mutate(
    nueva = valor == "Breakout",
    aumento = parse_number(if_else(nueva, NA_character_, valor))
  )

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(subidas, out_path)
message("Guardado: ", out_path)
