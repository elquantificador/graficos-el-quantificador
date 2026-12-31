# ============================================================
# download_google_trends_provincias.R
# Descarga el interés de búsqueda de "gasolina" por provincia, últimos 7 días.
# Guarda:   data/raw/google_trends/gasolina_ecuador_provincias.csv
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/download_google_trends_provincias.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("gtrendsR"))

out_path <- "data/raw/google_trends/gasolina_ecuador_provincias.csv"

consulta <- gtrends(
  "gasolina",
  geo = "EC",
  time = "now 7-d",
  tz = 300,
  low_search_volume = FALSE
)

write.csv(consulta$interest_by_region, out_path, row.names = FALSE)
message("Guardado: ", out_path)
