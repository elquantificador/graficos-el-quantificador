# ============================================================
# clean_enemdu_empleo_adecuado_mensual.R
# Saca del tabulado de mercado laboral de noviembre de 2026 la tasa
# nacional de empleo adecuado de cada mes desde enero de 2021, cuando la
# ENEMDU pasó a ser mensual.
# Requiere: data/raw/enemdu/202611_Tabulados_Mercado_Laboral_EXCEL.xlsx
# Guarda:   data/processed/enemdu_empleo_adecuado_mensual.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_enemdu_empleo_adecuado_mensual.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "lubridate", "readxl", "stringr"))

input_path <- "data/raw/enemdu/202611_Tabulados_Mercado_Laboral_EXCEL.xlsx"
out_path <- "data/processed/enemdu_empleo_adecuado_mensual.rds"

meses_inec <- c(
  "ene", "feb", "mar", "abr", "may", "jun",
  "jul", "ago", "sep", "oct", "nov", "dic"
)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

# La hoja "2. Tasas" trae una fila por periodo e indicador, sin nombres de
# columna: la columna 2 es el periodo ("nov-26"), la 3 el indicador y la 4
# el total nacional.

tasas_raw <- suppressMessages(
  readxl::read_xlsx(
    input_path,
    sheet = "2. Tasas",
    range = readxl::cell_rows(c(3, NA)),
    col_names = FALSE,
    col_types = "text"
  )
) |>
  select(periodo = 2, indicador = 3, valor = 4)

# Se queda la tasa de empleo adecuado (en porcentaje de la población
# económicamente activa) y el periodo pasa al primer día del mes.

empleo_adecuado <- tasas_raw |>
  filter(indicador == "Empleo Adecuado/Pleno (%)") |>
  mutate(
    fecha = make_date(
      2000L + as.integer(str_sub(periodo, 5, 6)),
      match(str_sub(periodo, 1, 3), meses_inec)
    ),
    anio = year(fecha),
    mes = month(fecha),
    valor = as.numeric(valor)
  ) |>
  filter(fecha >= ymd("2021-01-01")) |>
  select(fecha, anio, mes, valor) |>
  arrange(fecha)

saveRDS(
  list(
    data = empleo_adecuado,
    source = paste(
      "INEC, ENEMDU, tabulados de mercado laboral de noviembre de 2026,",
      "hoja 2. Tasas, total nacional"
    )
  ),
  out_path
)
message("Guardado: ", out_path)
