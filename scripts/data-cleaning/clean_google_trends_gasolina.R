# ============================================================
# clean_google_trends_gasolina.R
# Prepara la serie diaria de búsquedas de "gasolina" y quita el día de la
# descarga, que todavía está incompleto.
# Requiere: data/raw/google_trends/gasolina_ecuador_diario.csv
# Guarda:   data/processed/google_trends_gasolina.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_google_trends_gasolina.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr"))

data_path <- "data/raw/google_trends/gasolina_ecuador_diario.csv"
out_path <- "data/processed/google_trends_gasolina.rds"

# Google escribe "<1" cuando el interés es casi nulo; se toma como 0.

diario <- read_csv(data_path, col_types = "DccD") |>
  filter(fecha < fecha_descarga) |>
  mutate(interes = as.numeric(if_else(interes == "<1", "0", interes)))

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(diario, out_path)
message("Guardado: ", out_path)
