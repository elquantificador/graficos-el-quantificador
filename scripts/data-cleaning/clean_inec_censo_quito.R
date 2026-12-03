# ============================================================
# clean_inec_censo_quito.R
# Prepara la población del cantón Quito en los ocho censos nacionales,
# 1950 a 2022, y la tasa de crecimiento promedio anual entre censos.
# Requiere: data/raw/censo_quito/poblacion_quito_censos.csv
# Guarda:   data/processed/inec_censo_quito.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_inec_censo_quito.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr"))

raw_path <- "data/raw/censo_quito/poblacion_quito_censos.csv"
out_path <- "data/processed/inec_censo_quito.rds"

# De 1962 a 1990 el INEC solo publica la cifra del cantón en miles en el
# fascículo de 2001; los demás censos tienen la cifra exacta.

poblacion <- readr::read_csv(raw_path, show_col_types = FALSE)

# Crecimiento promedio anual compuesto entre un censo y el anterior.

poblacion <- poblacion |>
  dplyr::arrange(anio) |>
  dplyr::mutate(
    crecimiento_anual = (poblacion / dplyr::lag(poblacion))^(1 / (anio - dplyr::lag(anio))) - 1,
    veces_1950 = poblacion / dplyr::first(poblacion)
  )

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(poblacion, out_path)
message("Guardado: ", out_path)
