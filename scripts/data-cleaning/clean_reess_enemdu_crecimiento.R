# ============================================================
# clean_reess_enemdu_crecimiento.R
# Compara el crecimiento interanual de personas en dos series del INEC.
# Requiere: data/raw/reess/reess_empleo_total_octubre_2026.csv
#           data/raw/enemdu/202611_Tabulados_Mercado_Laboral_EXCEL.xlsx
# Guarda:   data/processed/reess_enemdu_crecimiento.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_reess_enemdu_crecimiento.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "lubridate", "readxl", "stringr"))

meses <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
reess <- read.csv("data/raw/reess/reess_empleo_total_octubre_2026.csv") |>
  mutate(fecha = lubridate::make_date(
    2000L + as.integer(stringr::str_sub(periodo, -2)),
    match(stringr::str_sub(periodo, 1, 3), meses)
  )) |>
  transmute(fecha, serie = "Empleo registrado", personas = empleo_registrado)

enemdu <- suppressMessages(readxl::read_xlsx(
  "data/raw/enemdu/202611_Tabulados_Mercado_Laboral_EXCEL.xlsx",
  sheet = "1. Poblaciones", range = readxl::cell_rows(c(4, NA)),
  col_names = FALSE, col_types = "text"
)) |>
  select(periodo = 2, indicador = 3, personas = 4) |>
  filter(indicador == "Empleo Adecuado/Pleno") |>
  mutate(fecha = lubridate::make_date(
    2000L + as.integer(stringr::str_sub(periodo, -2)),
    match(stringr::str_sub(periodo, 1, 3), meses)
  )) |>
  transmute(fecha, serie = "Empleo adecuado", personas = as.numeric(personas))

datos <- bind_rows(reess, enemdu) |>
  filter(fecha >= as.Date("2021-01-01"), fecha <= as.Date("2026-10-01")) |>
  arrange(serie, fecha) |>
  group_by(serie) |>
  mutate(crecimiento = 100 * (personas / lag(personas, 12) - 1)) |>
  ungroup() |>
  filter(fecha >= as.Date("2022-01-01"))

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
out_path <- "data/processed/reess_enemdu_crecimiento.rds"
saveRDS(datos, out_path)
message("Guardado: ", out_path)
