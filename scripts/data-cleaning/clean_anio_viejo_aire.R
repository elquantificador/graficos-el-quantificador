# ============================================================
# clean_anio_viejo_aire.R
# Partículas finas (PM2.5) en Año Nuevo y en días normales de diciembre:
# Cuenca y Quito por hora (Año Nuevo de 2025) y Guayaquil por día (2019-2021).
# Requiere: data/raw/anio_viejo/cuenca_pm25_por_hora.csv
#           data/raw/anio_viejo/quito_pm25_fin_de_anio.csv
#           data/raw/anio_viejo/quito_pm25_noche_normal.csv
#           data/raw/anio_viejo/guayaquil_pm25_por_dia.csv
# Guarda:   data/processed/anio_viejo_aire.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_anio_viejo_aire.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr", "tidyr"))

carpeta <- "data/raw/anio_viejo/"
out_path <- "data/processed/anio_viejo_aire.rds"

# La noche va de las 18 h a las 5 h, así que las horas siguen ese orden.
horas_noche <- c(18:23, 0:5)

# Cuenca: la noche del 31 de diciembre de 2024 y su noche normal, la del 19 de
# diciembre de 2024.

cuenca <- readr::read_csv(paste0(carpeta, "cuenca_pm25_por_hora.csv")) |>
  dplyr::filter(noche %in% as.Date(c("2024-12-19", "2024-12-31"))) |>
  dplyr::mutate(
    serie = dplyr::if_else(tipo == "normal", "Noche normal", "Año Nuevo"),
    posicion = match(hora, horas_noche)
  ) |>
  dplyr::select(serie, hora, posicion, pm25 = pm25_promedio)

# Quito: cada estación se junta con su propia noche normal, la mediana de las
# noches del 8 al 20 de diciembre de 2024. Quedan las estaciones que tienen
# los dos datos en esa hora, y el gráfico usa su promedio.

quito_normal <- readr::read_csv(paste0(carpeta, "quito_pm25_noche_normal.csv")) |>
  dplyr::filter(diciembre == 2024)

quito <- readr::read_csv(paste0(carpeta, "quito_pm25_fin_de_anio.csv")) |>
  dplyr::filter(noche == as.Date("2024-12-31")) |>
  dplyr::inner_join(quito_normal, by = c("hora", "estacion")) |>
  tidyr::drop_na(pm25, pm25_mediana_noches_8_a_20) |>
  dplyr::summarise(
    `Año Nuevo` = mean(pm25),
    Normal = mean(pm25_mediana_noches_8_a_20),
    estaciones = dplyr::n(),
    .by = hora
  ) |>
  tidyr::pivot_longer(c(`Año Nuevo`, Normal), names_to = "serie", values_to = "pm25") |>
  dplyr::mutate(posicion = match(hora, horas_noche)) |>
  dplyr::select(serie, hora, posicion, pm25, estaciones)

# Guayaquil: el promedio del 1 de enero frente a la mediana de los promedios
# diarios del 1 al 25 de diciembre anterior.

guayaquil <- readr::read_csv(paste0(carpeta, "guayaquil_pm25_por_dia.csv")) |>
  dplyr::mutate(
    dia = format(fecha, "%m-%d"),
    anio = as.integer(format(fecha, "%Y")) + (dia >= "12-01")
  ) |>
  dplyr::summarise(
    `Año Nuevo` = pm25_promedio_dia[dia == "01-01"],
    Normal = median(
      pm25_promedio_dia[dia >= "12-01" & dia <= "12-25"],
      na.rm = TRUE
    ),
    .by = anio
  ) |>
  tidyr::pivot_longer(c(`Año Nuevo`, Normal), names_to = "serie", values_to = "pm25")

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(list(cuenca = cuenca, quito = quito, guayaquil = guayaquil), out_path)
message("Guardado: ", out_path)
