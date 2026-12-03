# ============================================================
# clean_bce_vab_por_trabajador_sector.R
# Valor agregado por trabajador en 13 sectores, 2017 y 2025, y su variación
# frente a la del salario básico unificado (SBU).
# Requiere: data/raw/salario_basico_2027/iem_432_vab_corriente_2017_2025_todas.csv
#           data/raw/salario_basico_2027/ilostat_empleo_seccion_2017_2025.csv
#           data/raw/mdt/sbu_ecuador_2007_2027.csv
# Guarda:   data/processed/vab_por_trabajador_sector.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_vab_por_trabajador_sector.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr", "tibble"))

out_path <- "data/processed/vab_por_trabajador_sector.rds"

# Valor agregado bruto por industria, millones de dólares corrientes (BCE, IEM
# 4.3.2, boletín 2096). Personas que trabajan por sección CIIU, en miles,
# formales e informales (OIT, ILOSTAT, con datos de la ENEMDU).

vab <- readr::read_csv(
  "data/raw/salario_basico_2027/iem_432_vab_corriente_2017_2025_todas.csv",
  show_col_types = FALSE
)

empleo <- readr::read_csv(
  "data/raw/salario_basico_2027/ilostat_empleo_seccion_2017_2025.csv",
  show_col_types = FALSE
)

sbu <- readr::read_csv("data/raw/mdt/sbu_ecuador_2007_2027.csv", show_col_types = FALSE)

# El BCE agrupa algunas secciones de la CIIU; manufactura va sin refinación de
# petróleo. Quedan fuera minería, administración pública, actividades
# inmobiliarias y hogares como empleadores, como en el artículo.

industria_a_sector <- tibble::tribble(
  ~industria,               ~sector,
  "agricultura",            "Agricultura y pesca",
  "pesca",                  "Agricultura y pesca",
  "manuf_alimenticios",     "Manufactura",
  "manuf_no_alimenticios",  "Manufactura",
  "electricidad_agua",      "Electricidad y agua",
  "construccion",           "Construcción",
  "comercio",               "Comercio",
  "transporte",             "Transporte",
  "alojamiento",            "Alojamiento y comidas",
  "informacion",            "Información y comunicación",
  "financieras",            "Actividades financieras",
  "profesionales_tecnicas", "Profesionales y administrativos",
  "ensenanza",              "Enseñanza",
  "salud",                  "Salud",
  "arte_otros_servicios",   "Arte y otros servicios"
)

seccion_a_sector <- tibble::tribble(
  ~seccion, ~sector,
  "A", "Agricultura y pesca",
  "C", "Manufactura",
  "D", "Electricidad y agua",
  "E", "Electricidad y agua",
  "F", "Construcción",
  "G", "Comercio",
  "H", "Transporte",
  "I", "Alojamiento y comidas",
  "J", "Información y comunicación",
  "K", "Actividades financieras",
  "M", "Profesionales y administrativos",
  "N", "Profesionales y administrativos",
  "P", "Enseñanza",
  "Q", "Salud",
  "R", "Arte y otros servicios",
  "S", "Arte y otros servicios"
)

vab_sector <- vab |>
  dplyr::inner_join(industria_a_sector, by = dplyr::join_by(industria), relationship = "many-to-one") |>
  dplyr::summarise(
    vab_2017 = sum(vab_2017, na.rm = FALSE),
    vab_2025 = sum(vab_2025, na.rm = FALSE),
    .by = sector
  )

empleo_sector <- empleo |>
  dplyr::inner_join(seccion_a_sector, by = dplyr::join_by(seccion), relationship = "many-to-one") |>
  dplyr::summarise(
    ocupados_2017 = sum(ocupados_miles_2017, na.rm = FALSE),
    ocupados_2025 = sum(ocupados_miles_2025, na.rm = FALSE),
    .by = sector
  )

cambio_sbu <- 100 * (sbu$sbu[sbu$anio == 2025] / sbu$sbu[sbu$anio == 2017] - 1)

# Millones de dólares entre miles de personas, por 1000: dólares por trabajador.

vab_por_trabajador <- vab_sector |>
  dplyr::inner_join(empleo_sector, by = dplyr::join_by(sector), relationship = "one-to-one") |>
  dplyr::mutate(
    por_trabajador_2017 = vab_2017 * 1000 / ocupados_2017,
    por_trabajador_2025 = vab_2025 * 1000 / ocupados_2025,
    cambio = 100 * (por_trabajador_2025 / por_trabajador_2017 - 1),
    cambio_sbu = cambio_sbu,
    sobre_sbu = cambio > cambio_sbu
  ) |>
  dplyr::arrange(dplyr::desc(cambio))

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(vab_por_trabajador, out_path)
message("Guardado: ", out_path)
