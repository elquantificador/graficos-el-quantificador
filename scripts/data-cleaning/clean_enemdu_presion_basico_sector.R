# ============================================================
# clean_enemdu_presion_basico_sector.R
# Por sector: trabajadores formales que ganan hasta el salario básico (enero a
# mayo de 2026), parte de quienes ganan alrededor del básico y variación del
# valor agregado por trabajador, 2017-2025.
# Requiere: data/raw/enemdu/enemdu_persona_2026_l_trimestre.sav (enero a marzo)
#           data/raw/enemdu/enemdu_persona_2026_04.sav
#           data/raw/enemdu/enemdu_persona_2026_05.sav
#           data/processed/vab_por_trabajador_sector.rds
# Guarda:   data/processed/presion_basico_sector.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_vab_por_trabajador_sector.R
#   Rscript scripts/data-cleaning/clean_enemdu_presion_basico_sector.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "haven", "tibble"))

out_path <- "data/processed/presion_basico_sector.rds"
columnas <- c("secemp", "ingrl", "fexp", "rama1")

# "Alrededor del básico" es entre 95% y 105% del SBU de $482: de $458 a $506.

limite_bajo <- 458
limite_alto <- 506

primer_trimestre <- haven::read_sav(
  "data/raw/enemdu/enemdu_persona_2026_l_trimestre.sav",
  encoding = "latin1",
  col_select = c(dplyr::all_of(columnas), mes)
) |>
  haven::zap_labels() |>
  dplyr::mutate(mes = as.character(mes))

abril <- haven::read_sav(
  "data/raw/enemdu/enemdu_persona_2026_04.sav",
  col_select = dplyr::all_of(columnas)
) |>
  haven::zap_labels() |>
  dplyr::mutate(mes = "04")

mayo <- haven::read_sav(
  "data/raw/enemdu/enemdu_persona_2026_05.sav",
  col_select = dplyr::all_of(columnas)
) |>
  haven::zap_labels() |>
  dplyr::mutate(mes = "05")

vab_por_trabajador <- readRDS("data/processed/vab_por_trabajador_sector.rds")

# Cada mes pesa lo mismo: el factor de cada persona se divide para la suma del
# factor de su mes.

enemdu <- dplyr::bind_rows(primer_trimestre, abril, mayo) |>
  dplyr::mutate(
    dplyr::across(c(secemp, ingrl, fexp, rama1), as.numeric),
    peso = fexp / sum(fexp, na.rm = TRUE),
    .by = mes
  )

# Personas que trabajan (secemp 1 a 4) con ingreso laboral conocido; 999999 es
# "no informa". Empleo formal es secemp 1. rama1 va de 1 (sección A) a 21 (U).

ocupados <- enemdu |>
  dplyr::filter(
    secemp %in% 1:4,
    !is.na(ingrl),
    ingrl < 999999,
    fexp > 0,
    rama1 %in% 1:21
  ) |>
  dplyr::mutate(seccion = LETTERS[rama1])

# Los 12 sectores del Gráfico 5 del artículo: sin electricidad y agua.

sectores <- tibble::tribble(
  ~seccion, ~sector,
  "A", "Agricultura y pesca",
  "C", "Manufactura",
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

peso_alrededor <- sum(
  ocupados$peso[ocupados$ingrl >= limite_bajo & ocupados$ingrl <= limite_alto],
  na.rm = TRUE
)

# El promedio usa a todos los formales de todas las ramas.

formales <- dplyr::filter(ocupados, secemp == 1)
formales_promedio <- 100 * sum(formales$peso[formales$ingrl <= limite_alto], na.rm = TRUE) /
  sum(formales$peso, na.rm = TRUE)

presion <- ocupados |>
  dplyr::inner_join(sectores, by = dplyr::join_by(seccion), relationship = "many-to-one") |>
  dplyr::summarise(
    parte_de_quienes_ganan_alrededor = 100 *
      sum(peso[ingrl >= limite_bajo & ingrl <= limite_alto], na.rm = TRUE) / peso_alrededor,
    formales_hasta_el_basico = 100 *
      sum(peso[secemp == 1 & ingrl <= limite_alto], na.rm = TRUE) /
      sum(peso[secemp == 1], na.rm = TRUE),
    .by = sector
  ) |>
  dplyr::inner_join(
    dplyr::select(vab_por_trabajador, sector, cambio_vab_trabajador = cambio, cambio_sbu),
    by = dplyr::join_by(sector),
    relationship = "one-to-one"
  ) |>
  dplyr::mutate(
    formales_promedio = formales_promedio,
    mas_presion = cambio_vab_trabajador < cambio_sbu & formales_hasta_el_basico > formales_promedio
  )

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(presion, out_path)
message("Guardado: ", out_path)
