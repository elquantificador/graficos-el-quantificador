# ============================================================
# clean_enemdu_pobreza_evolucion.R
# Saca del tabulado de pobreza de junio de 2026 la pobreza por ingresos
# nacional de cada diciembre desde 2007 y la de junio de 2026, con su
# intervalo de confianza al 95 %.
# Requiere: data/raw/enemdu/202606_Tabulados_Pobreza_EXCEL.xlsx
# Guarda:   data/processed/enemdu_pobreza_evolucion.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_enemdu_pobreza_evolucion.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "lubridate", "readxl", "stringr", "tidyr"))

input_path <- "data/raw/enemdu/202606_Tabulados_Pobreza_EXCEL.xlsx"
out_path <- "data/processed/enemdu_pobreza_evolucion.rds"

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

# Las dos hojas traen el mes en la columna B (solo en la primera fila de
# cada bloque), el año en la C y las cifras nacionales desde la D. El año
# puede llevar una nota, como "2007 (2)".

incidencia <- read_xlsx(
  input_path,
  sheet = "1.1.1.pobre_nacional",
  range = "B1:D70",
  col_names = c("mes", "anio", "pobreza"),
  col_types = "text"
) |>
  fill(mes) |>
  mutate(anio = as.integer(str_extract(anio, "\\d{4}")))

intervalos <- read_xlsx(
  input_path,
  sheet = "1.3. Intervalos de confianza ",
  range = "B1:F70",
  col_names = c("mes", "anio", "valor_1", "valor_2", "valor_3"),
  col_types = "text"
) |>
  fill(mes) |>
  mutate(anio = as.integer(str_extract(anio, "\\d{4}")))

# En la hoja de intervalos, diciembre de 2010 tiene cambiadas la incidencia
# y el límite superior (33,97 y 32,76). Por eso la incidencia sale de la
# hoja 1.1.1, y los límites son el menor y el mayor de los tres valores.

pobreza <- incidencia |>
  filter(mes == "Diciembre" | (mes == "Junio" & anio == 2026)) |>
  filter(!is.na(anio)) |>
  left_join(intervalos, by = join_by(mes, anio)) |>
  mutate(
    across(c(pobreza, starts_with("valor")), as.numeric),
    inferior = pmin(valor_1, valor_2, valor_3),
    superior = pmax(valor_1, valor_2, valor_3),
    fecha = make_date(anio, if_else(mes == "Diciembre", 12, 6))
  ) |>
  select(fecha, anio, mes, pobreza, inferior, superior) |>
  arrange(fecha)

saveRDS(
  list(
    data = pobreza,
    source = paste(
      "INEC, ENEMDU, tabulados de pobreza de junio de 2026,",
      "hojas 1.1.1 y 1.3, total nacional"
    )
  ),
  out_path
)
message("Guardado: ", out_path)
