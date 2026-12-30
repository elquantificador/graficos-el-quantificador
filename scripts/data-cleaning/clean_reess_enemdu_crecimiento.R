# ============================================================
# clean_reess_enemdu_crecimiento.R
# Compara empleo registrado, plazas y empleo de la ENEMDU.
# Requiere: data/raw/reess/reess_empleo_total_octubre_2026.csv
#           data/raw/reess/reess_plazas_total_octubre_2026.csv
#           data/raw/enemdu/enemdu_mensual_aportes_iess_2025_2026.csv
#           data/raw/enemdu/enemdu_aportes_reess_ajuste_2025_2026.csv
#           data/raw/enemdu/202611_Tabulados_Mercado_Laboral_EXCEL.xlsx
# Guarda:   data/processed/reess_enemdu_crecimiento.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_reess_enemdu_crecimiento.R
# ============================================================
source("scripts/packages.R")
ensure_packages(c("dplyr", "lubridate", "readxl", "stringr"))

meses <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
fecha_mes <- function(periodo) {
  lubridate::make_date(2000L + as.integer(stringr::str_sub(periodo, -2)),
                       match(stringr::str_sub(periodo, 1, 3), meses))
}
reess <- read.csv("data/raw/reess/reess_empleo_total_octubre_2026.csv") |>
  transmute(fecha = fecha_mes(periodo), serie = "Personas registradas (REESS)", valor = empleo_registrado)
plazas <- read.csv("data/raw/reess/reess_plazas_total_octubre_2026.csv") |>
  transmute(fecha = fecha_mes(periodo), serie = "Plazas registradas (REESS)", valor = plazas)

archivo <- "data/raw/enemdu/202611_Tabulados_Mercado_Laboral_EXCEL.xlsx"
poblaciones <- suppressMessages(readxl::read_xlsx(
  archivo, sheet = "1. Poblaciones", range = readxl::cell_rows(c(4, NA)),
  col_names = FALSE, col_types = "text"
)) |>
  select(periodo = 2, indicador = 3, valor = 4) |>
  filter(indicador %in% c("Empleo", "Empleo Adecuado/Pleno")) |>
  mutate(fecha = fecha_mes(periodo), valor = as.numeric(valor))

adecuado <- poblaciones |>
  filter(indicador == "Empleo Adecuado/Pleno") |>
  transmute(fecha, serie = "Empleo adecuado (ENEMDU)", valor)

# La hoja 4 contiene la proporción nacional de ocupados en sector formal.
sector <- suppressMessages(readxl::read_xlsx(
  archivo, sheet = 9, col_names = FALSE, n_max = 2, col_types = "text"
))
proporciones <- data.frame(
  periodo = as.character(unlist(sector[1, -c(1, 2)])),
  proporcion = as.numeric(unlist(sector[2, -c(1, 2)]))
) |>
  mutate(fecha = fecha_mes(periodo)) |>
  filter(!is.na(fecha), !is.na(proporcion))
formal <- poblaciones |>
  filter(indicador == "Empleo") |>
  inner_join(proporciones, by = "fecha") |>
  transmute(fecha, serie = "Sector formal (ENEMDU)", valor = valor * proporcion)

aportes <- read.csv("data/raw/enemdu/enemdu_mensual_aportes_iess_2025_2026.csv") |>
  transmute(fecha = lubridate::make_date(anio, mes),
            serie = "Aportan al IESS (ENEMDU)",
            valor = iess_general + iess_voluntario + seguro_campesino)

# El parentesco con el jefe de hogar es una aproximación, no identifica
# directamente al representante afiliado del Seguro Social Campesino.
ajustada <- read.csv("data/raw/enemdu/enemdu_aportes_reess_ajuste_2025_2026.csv") |>
  transmute(fecha = lubridate::make_date(anio, mes),
            serie = "ENEMDU ajustada (experimental)",
            valor = general_ponderado + campesino_jefe_ponderado)

datos <- bind_rows(reess, plazas, adecuado, formal, aportes, ajustada) |>
  filter(fecha >= as.Date("2025-01-01"), fecha <= as.Date("2026-11-01")) |>
  arrange(serie, fecha) |>
  group_by(serie) |>
  mutate(cambio = 100 * (valor / first(valor) - 1)) |>
  ungroup()

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
out_path <- "data/processed/reess_enemdu_crecimiento.rds"
saveRDS(datos, out_path)
message("Guardado: ", out_path)
