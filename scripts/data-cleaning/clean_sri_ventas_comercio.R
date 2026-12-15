# ============================================================
# clean_sri_ventas_comercio.R
# Ventas mensuales declaradas al SRI por el sector comercio (CIIU G),
# enero 2019 a diciembre 2025, y cuánto se vende en diciembre frente al
# promedio mensual de cada año.
# Requiere: data/raw/sri_ventas/sri_ventas_2019.csv ... sri_ventas_2025.csv
# Guarda:   data/processed/sri_ventas_comercio.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_sri_ventas_comercio.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "purrr", "readr"))

raw_dir <- "data/raw/sri_ventas"
out_path <- "data/processed/sri_ventas_comercio.rds"

# Los archivos de 2019 a 2024 vienen separados por barras y en Latin-1; el de
# 2025, separado por comas y en UTF-8. Todos usan coma decimal. Cada fila es
# un año, mes, sector CIIU de primer nivel, provincia y cantón. TOTAL_VENTAS
# es la suma de las ventas netas (sin IVA) y las exportaciones.

leer_ventas <- function(anio) {
  path <- file.path(raw_dir, paste0("sri_ventas_", anio, ".csv"))
  formato_2025 <- anio >= 2025
  readr::read_delim(
    path,
    delim = if (formato_2025) "," else "|",
    col_types = readr::cols(.default = "c"),
    locale = readr::locale(
      encoding = if (formato_2025) "UTF-8" else "latin1",
      decimal_mark = ","
    ),
    progress = FALSE
  ) |>
    dplyr::select(MES, CODIGO_SECTOR_N1, TOTAL_VENTAS) |>
    dplyr::mutate(anio = anio)
}

ventas <- purrr::map(2019:2025, leer_ventas) |>
  purrr::list_rbind() |>
  dplyr::filter(CODIGO_SECTOR_N1 == "G") |>
  dplyr::mutate(
    mes = as.integer(MES),
    ventas = readr::parse_number(TOTAL_VENTAS, locale = readr::locale(decimal_mark = ","))
  )

# Ventas del comercio por mes. El promedio mensual de cada año sirve para
# medir cuánto más se vende en diciembre.

mensual <- ventas |>
  dplyr::summarise(ventas = sum(ventas, na.rm = FALSE), .by = c(anio, mes)) |>
  dplyr::mutate(
    fecha = as.Date(sprintf("%d-%02d-01", anio, mes)),
    promedio_anio = mean(ventas, na.rm = FALSE),
    sobre_promedio = ventas / promedio_anio - 1,
    .by = anio
  ) |>
  dplyr::arrange(fecha)

saveRDS(
  list(
    mensual = mensual,
    source = list(
      archivos = paste0("sri_ventas_", 2019:2025, ".csv"),
      url = "https://www.datosabiertos.gob.ec/dataset/ventas_compras-2025",
      filtro = "CODIGO_SECTOR_N1 == G (comercio al por mayor y al por menor)"
    )
  ),
  out_path
)
message("Guardado: ", out_path)
