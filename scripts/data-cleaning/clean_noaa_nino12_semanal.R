# ============================================================
# clean_noaa_nino12_semanal.R
# Prepara la anomalía semanal de la temperatura del mar en la región
# Niño 1+2, frente a Ecuador y el norte de Perú, por episodio de El Niño.
# Requiere: data/raw/noaa_sst/wksst9120.for
# Guarda:   data/processed/noaa_nino12_semanal.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_noaa_nino12_semanal.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "lubridate", "readr", "stringr", "tibble", "tidyr"))

data_path <- "data/raw/noaa_sst/wksst9120.for"
out_path <- "data/processed/noaa_nino12_semanal.rds"

episodios <- tibble(
  episodio = c("1982-83", "1997-98", "2015-16", "2023-24", "2026"),
  inicio = c(1982, 1997, 2015, 2023, 2026)
)

# La anomalía puede venir pegada a la temperatura cuando es negativa.

semanal <- read_lines(data_path) |>
  str_match("^\\s*(\\d{2}[A-Z]{3}\\d{4})\\s+([\\d.]+)\\s*(-?[\\d.]+)") |>
  as_tibble(.name_repair = ~ c("linea", "fecha", "temperatura", "anomalia")) |>
  filter(!is.na(fecha)) |>
  transmute(
    fecha = parse_date(str_to_title(fecha), "%d%b%Y"),
    temperatura = as.numeric(temperatura),
    anomalia = as.numeric(anomalia)
  )

# Cada episodio empieza en enero del primer año y sigue 20 meses.

por_episodio <- episodios |>
  cross_join(semanal) |>
  mutate(mes = 12 * (year(fecha) - inicio) + month(fecha) - 1 +
    (day(fecha) - 1) / days_in_month(fecha)) |>
  filter(mes >= 0, mes < 20)

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(list(semanal = semanal, por_episodio = por_episodio), out_path)
message("Guardado: ", out_path)
