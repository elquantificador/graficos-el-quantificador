# ============================================================
# clean_enemdu_empleo_sector_creacion.R
# Calcula, para cada diciembre, cuántos empleos creó o perdió cada sector
# (formal, informal, servicio doméstico, no clasificado) y qué parte de
# los empleos creados le corresponde a cada sector.
# Requiere: data/raw/enemdu/202603_Tabulados_Mercado_Laboral_EXCEL (2).xlsx
# Guarda:   data/processed/enemdu_empleo_sector_creacion.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_enemdu_empleo_sector_creacion.R
#
# Cuando el INEC publique un tabulado nuevo, coloca el archivo en
# data/raw/enemdu/, cambia `input_path` y vuelve a correr este script.
# ============================================================

# 0. Setup ----

source("scripts/packages.R")
ensure_packages(c("readxl", "dplyr", "tidyr", "stringr", "lubridate"))

input_path <- "data/raw/enemdu/202603_Tabulados_Mercado_Laboral_EXCEL (2).xlsx"
out_path <- "data/processed/enemdu_empleo_sector_creacion.rds"

# 1. Read inputs ----

# Hoja 1: nivel de empleo nacional de cada periodo (personas).
total_raw <- suppressMessages(read_xlsx(
  input_path,
  sheet = "1. Poblaciones",
  range = cell_rows(c(2, NA)),
  col_names = FALSE,
  col_types = "text"
)) |>
  select(periodo = 2, indicador = 3, total = 4)

# Hoja 4: participación de cada sector en el empleo nacional. La fila 2 trae
# los periodos y las filas 3 a 6 los cuatro sectores del bloque Nacional.
sector_raw <- suppressMessages(read_xlsx(
  input_path,
  sheet = "4. Sectorización del Empleo",
  range = cell_rows(2:6),
  col_names = FALSE,
  col_types = "text"
))

# 2. Prepare data ----

# El INEC guarda algunos encabezados como fecha de Excel (por ejemplo, 42430)
# y otros como texto ("dic-25"). Ambos se convierten a un año de diciembre.
header_df <- tibble(
  col = 3:ncol(sector_raw),
  periodo = unlist(sector_raw[1, 3:ncol(sector_raw)])
) |>
  mutate(
    serial = suppressWarnings(as.numeric(periodo)),
    fecha = as.Date(serial, origin = "1899-12-30"),
    anio = case_when(
      str_detect(periodo, "^dic-[0-9]{2}$") ~ 2000L + as.integer(str_sub(periodo, 5, 6)),
      month(fecha) == 12 ~ year(fecha)
    )
  ) |>
  filter(!is.na(anio)) |>
  select(col, anio)

total_df <- total_raw |>
  filter(indicador == "Empleo", str_detect(periodo, "^dic-[0-9]{2}$")) |>
  transmute(
    anio = 2000L + as.integer(str_sub(periodo, 5, 6)),
    empleo_total = as.numeric(total)
  )

sector_names <- tibble(
  sector_inec = c(
    "Sector Formal", "Sector Informal", "Empleo Doméstico",
    "No Clasificados por Sector"
  ),
  sector = c("Formal", "Informal", "Servicio doméstico", "No clasificado")
)

# El empleo de cada sector es su participación por el empleo total del mismo
# diciembre. Un guion en la hoja significa que ese periodo no tiene dato.
sector_df <- sector_raw |>
  slice(2:5) |>
  select(sector_inec = 2, all_of(paste0("...", header_df$col))) |>
  pivot_longer(
    -sector_inec,
    names_to = "col",
    names_transform = \(x) as.integer(str_remove(x, "\\.\\.\\.")),
    values_to = "participacion_empleo"
  ) |>
  left_join(header_df, by = join_by(col)) |>
  left_join(total_df, by = join_by(anio)) |>
  left_join(sector_names, by = join_by(sector_inec)) |>
  mutate(
    empleo = as.numeric(na_if(participacion_empleo, "-")) * empleo_total
  )

# 3. Calculate estimates ----

# Cambio diciembre contra diciembre. El aporte al crecimiento se mide en
# puntos del empleo total del diciembre anterior, así que los cuatro aportes
# suman el crecimiento total.
# La participación en los empleos creados reparte 100 % entre los sectores
# que ganaron empleo en el año; los sectores que perdieron empleo quedan en 0.
result <- sector_df |>
  arrange(sector, anio) |>
  mutate(
    cambio_empleo = empleo - lag(empleo),
    aporte_pp = 100 * cambio_empleo / lag(empleo_total),
    .by = sector
  ) |>
  mutate(
    empleo_creado = pmax(cambio_empleo, 0),
    participacion_creacion = empleo_creado / sum(empleo_creado),
    crecimiento_total_pp = sum(aporte_pp),
    .by = anio
  ) |>
  filter(!is.na(cambio_empleo)) |>
  select(
    anio, sector, empleo, cambio_empleo, aporte_pp,
    participacion_creacion, crecimiento_total_pp
  )

# 4. Write outputs ----

saveRDS(result, out_path)
message("Guardado: ", out_path)
