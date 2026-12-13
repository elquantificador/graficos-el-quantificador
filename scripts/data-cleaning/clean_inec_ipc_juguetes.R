# ============================================================
# clean_inec_ipc_juguetes.R
# IPC nacional de juegos y juguetes (clase 0921) e IPC general, diciembre
# 2014 a junio 2026, en índice con diciembre 2014 = 100.
# Requiere: data/raw/ipc_inec_2026_10/empalmadas_2005_2026_06/indice_nacional.csv
# Guarda:   data/processed/inec_ipc_juguetes.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_inec_ipc_juguetes.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr", "stringr", "tidyr"))

raw_path <- "data/raw/ipc_inec_2026_10/empalmadas_2005_2026_06/indice_nacional.csv"
out_path <- "data/processed/inec_ipc_juguetes.rds"

meses <- c(
  ene = 1, feb = 2, mar = 3, abr = 4, may = 5, jun = 6,
  jul = 7, ago = 8, sep = 9, oct = 10, nov = 11, dic = 12
)

# La serie empalmada del INEC termina en junio de 2026. Desde julio la base
# nueva cambia la canasta de la clase 0921 (suma consolas y videojuegos) y su
# índice cae diez puntos de un mes a otro, así que no se une con la empalmada.
# La cabecera del cuadro está en la fila 7.

indices <- readr::read_csv(
  raw_path,
  skip = 6,
  col_types = readr::cols(.default = "c"),
  locale = readr::locale(encoding = "UTF-8")
) |>
  dplyr::filter(CCIF %in% c("Total", "0921")) |>
  dplyr::select(CCIF, dplyr::matches("^[a-z]{3}-\\d{2}$")) |>
  tidyr::pivot_longer(-CCIF, names_to = "periodo", values_to = "indice") |>
  dplyr::mutate(
    serie = dplyr::if_else(CCIF == "Total", "IPC general", "Juegos y juguetes"),
    fecha = as.Date(sprintf(
      "20%s-%02d-01",
      stringr::str_sub(periodo, 5, 6),
      meses[stringr::str_sub(periodo, 1, 3)]
    )),
    indice = as.numeric(indice)
  ) |>
  dplyr::filter(fecha >= as.Date("2014-12-01"))

# Cambio de base: cada serie vale 100 en diciembre de 2014.

ipc_juguetes <- indices |>
  dplyr::mutate(
    indice_2014 = 100 * indice / indice[fecha == as.Date("2014-12-01")],
    .by = serie
  ) |>
  dplyr::select(serie, fecha, indice, indice_2014) |>
  dplyr::arrange(serie, fecha)

saveRDS(
  list(
    ipc_juguetes = ipc_juguetes,
    source = list(
      archivo = raw_path,
      descripcion = "INEC, IPC nacional, series empalmadas enero 2005 a junio 2026, base julio 2025 a junio 2026 = 100"
    )
  ),
  out_path
)
message("Guardado: ", out_path)
