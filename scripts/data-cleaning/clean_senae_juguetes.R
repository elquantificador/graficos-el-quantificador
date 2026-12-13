# ============================================================
# clean_senae_juguetes.R
# Importaciones de juguetes (subpartida 9503) por mes de llegada y país de
# origen, 2023 a 2025, a partir de las declaraciones de aduana del SENAE.
# Requiere: data/raw/senae_importaciones/senae_importacion_general_*.csv
#           (archivos grandes, no versionados; ver data/sources/README.md)
# Guarda:   data/processed/senae_juguetes.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_senae_juguetes.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "purrr", "readr", "stringr"))

raw_dir <- "data/raw/senae_importaciones"
out_path <- "data/processed/senae_juguetes.rds"

archivos <- list.files(
  raw_dir,
  pattern = "^senae_importacion_general_.*(2023|2024|2025)\\.csv$",
  full.names = TRUE
)

# Cada archivo trae una fila por línea de declaración (DAI) con salida
# autorizada, fechada por su ingreso. Se leen solo las columnas necesarias
# como texto y se conservan las importaciones a consumo (régimen 10) de la
# subpartida 9503: triciclos, muñecas, trenes eléctricos, rompecabezas y
# demás juguetes. El FOB viene en dólares, con punto decimal.

leer_juguetes <- function(path) {
  readr::read_delim(
    path,
    delim = "|",
    col_select = c(FEC_INGRESO, REGIMEN, SUBPARTIDA, PAIS_ORIGEN, FOB),
    col_types = readr::cols(.default = "c"),
    locale = readr::locale(encoding = "UTF-8"),
    progress = FALSE
  ) |>
    dplyr::filter(
      stringr::str_starts(SUBPARTIDA, "9503"),
      stringr::str_starts(REGIMEN, "10")
    )
}

lineas <- purrr::map(archivos, leer_juguetes) |>
  purrr::list_rbind() |>
  dplyr::mutate(
    fecha = as.Date(FEC_INGRESO),
    anio = as.integer(format(fecha, "%Y")),
    mes = as.integer(format(fecha, "%m")),
    fob = as.numeric(FOB),
    origen = dplyr::if_else(
      stringr::str_starts(PAIS_ORIGEN, "CN-"),
      "China",
      "Otros países"
    )
  )

# Totales por año, mes y origen (China frente al resto).

mensual <- lineas |>
  dplyr::summarise(fob = sum(fob, na.rm = FALSE), .by = c(anio, mes, origen)) |>
  dplyr::arrange(anio, mes, origen)

anual <- lineas |>
  dplyr::summarise(
    fob_china = sum(fob[origen == "China"], na.rm = FALSE),
    fob = sum(fob, na.rm = FALSE),
    .by = anio
  ) |>
  dplyr::mutate(parte_china = fob_china / fob) |>
  dplyr::arrange(anio)

saveRDS(
  list(
    mensual = mensual,
    anual = anual,
    source = list(
      archivos = basename(archivos),
      url = "https://www.datosabiertos.gob.ec/dataset/datos-de-declaraciones-aduaneras-de-importacion-regimen-general",
      filtro = "SUBPARTIDA 9503, REGIMEN 10 (importación a consumo), FOB en dólares"
    )
  ),
  out_path
)
message("Guardado: ", out_path)
