# ============================================================
# clean_inec_ipc_quito_ciudades.R
# Une el IPC general empalmado (enero 2005 a junio 2026) con la base nueva
# (julio a octubre 2026) para Quito, Guayaquil, Cuenca y el nacional, y
# calcula la inflación anual de cada mes.
# Requiere: data/raw/ipc_inec_2026_10/empalmadas_2005_2026_06/indice_*.csv
#           data/raw/ipc_inec_2026_10/base_2025_jul_oct_2026/indice_*.csv
# Guarda:   data/processed/inec_ipc_quito_ciudades.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_inec_ipc_quito_ciudades.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "purrr", "readr", "stringr", "tidyr"))

raw_dir <- "data/raw/ipc_inec_2026_10"
out_path <- "data/processed/inec_ipc_quito_ciudades.rds"

ciudades <- c(
  quito = "Quito",
  guayaquil = "Guayaquil",
  cuenca = "Cuenca",
  nacional = "Nacional"
)

meses <- c(
  ene = 1, feb = 2, mar = 3, abr = 4, may = 5, jun = 6,
  jul = 7, ago = 8, sep = 9, oct = 10, nov = 11, dic = 12
)

# Ambos archivos están en la misma base (julio 2025 a junio 2026 = 100), así
# que la serie empalmada y la nueva se pueden poner una después de la otra.
# La cabecera de cada cuadro está en la fila 7; solo se usa el índice general.

leer_indice_general <- function(path, ciudad) {
  readr::read_csv(
    path,
    skip = 6,
    col_types = readr::cols(.default = "c"),
    locale = readr::locale(encoding = "UTF-8")
  ) |>
    dplyr::filter(Nivel == "General") |>
    dplyr::select(dplyr::matches("^[a-z]{3}-\\d{2}$")) |>
    tidyr::pivot_longer(
      dplyr::everything(),
      names_to = "periodo",
      values_to = "indice"
    ) |>
    dplyr::mutate(
      ciudad = ciudad,
      fecha = as.Date(sprintf(
        "20%s-%02d-01",
        stringr::str_sub(periodo, 5, 6),
        meses[stringr::str_sub(periodo, 1, 3)]
      )),
      indice = as.numeric(indice)
    )
}

indice <- purrr::imap(ciudades, function(ciudad, archivo) {
  dplyr::bind_rows(
    leer_indice_general(
      file.path(raw_dir, "empalmadas_2005_2026_06", paste0("indice_", archivo, ".csv")),
      ciudad
    ),
    leer_indice_general(
      file.path(raw_dir, "base_2025_jul_oct_2026", paste0("indice_", archivo, ".csv")),
      ciudad
    )
  )
}) |>
  purrr::list_rbind()

# Inflación anual: variación del índice frente al mismo mes del año anterior.

inflacion <- indice |>
  dplyr::arrange(ciudad, fecha) |>
  dplyr::mutate(
    inflacion_anual = indice / dplyr::lag(indice, 12) - 1,
    .by = ciudad
  ) |>
  dplyr::filter(!is.na(inflacion_anual)) |>
  dplyr::select(ciudad, fecha, indice, inflacion_anual)

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(
  list(
    inflacion = inflacion,
    source = "INEC, Índice de Precios al Consumidor, series empalmadas (enero 2005 a junio 2026) y base julio 2025 a junio 2026 = 100 (julio a octubre 2026)",
    source_url = "https://www.ecuadorencifras.gob.ec/indice-de-precios-al-consumidor-2026/"
  ),
  out_path
)
message("Guardado: ", out_path)
