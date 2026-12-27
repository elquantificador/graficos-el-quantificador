# ============================================================
# clean_bce_enemdu_pib_empleo.R
# Junta el PIB trimestral del BCE con el empleo de la ENEMDU trimestral:
# crecimiento interanual, efecto base del petróleo, tasa de empleo adecuado y
# peso de cada sector en el crecimiento y en el empleo adecuado del tercer
# trimestre de 2026.
# Requiere: data/raw/bce_cuentas_trimestrales/tou_137_202603.xlsx
#           data/raw/bce_cuentas_trimestrales/vab_137_202603.xlsx
#           data/raw/bce_cuentas_trimestrales/vab_p_np_137_202603.xlsx
#           data/raw/bce_cuentas_anuales/mcn_mei_2018_2024p.xlsx
#           data/raw/enemdu/2026_III_trimestre_Tabulados_Mercado_Laboral.xlsx
#           data/raw/enemdu/2_BDD_DATOS_ABIERTOS_ENEMDU_2025_III_TRIMESTRE_CSV.zip
#           data/raw/enemdu/2_BDD_DATOS_ABIERTOS_ENEMDU_2026_III_TRIMESTRE_CSV_FINAL.zip
# Guarda:   data/processed/pib_empleo_trimestral.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_enemdu_pib_empleo.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "purrr", "readr", "readxl", "stringr", "survey", "tidyr"))

# Una UPM sola en su estrato aporta varianza cero en vez de romper el cálculo.

options(survey.lonely.psu = "adjust")

bce_dir <- "data/raw/bce_cuentas_trimestrales"
enemdu_dir <- "data/raw/enemdu"
out_path <- "data/processed/pib_empleo_trimestral.rds"
trimestre_actual <- "2026.III"
trimestre_previo <- "2025.III"

# ---- PIB trimestral ----
# Series ajustadas de estacionalidad, en volumen encadenado (2018 = 100). Las
# hojas del BCE traen los nombres en la fila 9 y los datos desde la 11.

leer_bce <- function(archivo, hoja) {
  suppressMessages(
    read_xlsx(
      file.path(bce_dir, archivo),
      sheet = hoja,
      skip = 8,
      .name_repair = "unique_quiet"
    )
  ) |>
    rename(trimestre = 1) |>
    filter(str_detect(trimestre, "^\\d{4}\\.(I|II|III|IV)$")) |>
    rename_with(str_squish) |>
    mutate(across(-trimestre, as.numeric))
}

pib_nivel <- leer_bce("tou_137_202603.xlsx", "Dem_Cad_ajus") |>
  select(trimestre, pib_miles_usd = PIB)

pib_crecimiento <- leer_bce("tou_137_202603.xlsx", "Dem_Ivol_ajus_vY") |>
  select(trimestre, crecimiento = PIB)

petroleo <- leer_bce("vab_p_np_137_202603.xlsx", "Of_contr_ajus_pet_vY") |>
  select(trimestre, aporte_petrolero = `Valor Agregado Petrolero`)

petroleo_crecimiento <- leer_bce("vab_p_np_137_202603.xlsx", "Of_Ivol_ajus_pet_vY") |>
  select(trimestre, crecimiento_petrolero = `Valor Agregado Petrolero`)

petroleo_nivel <- leer_bce("vab_p_np_137_202603.xlsx", "Of_Cad_ajus_pet") |>
  select(trimestre, vab_petrolero_miles_usd = `Valor Agregado Petrolero`)

# Crecimiento interanual de cada componente del gasto.

demanda <- leer_bce("tou_137_202603.xlsx", "Dem_Ivol_ajus_vY") |>
  select(
    trimestre,
    hogares = `Gasto de Consumo final Hogares (*)`,
    gobierno = `Gasto de Consumo final Gobierno General`,
    inversion = FBKF,
    exportaciones = `Exportaciones de bienes y servicios (FOB)`,
    importaciones = `Importaciones de bienes y servicios (FOB)`
  ) |>
  pivot_longer(-trimestre, names_to = "componente", values_to = "crecimiento")

# ---- Tasa de empleo adecuado ----
# El tabulado trae una fila por trimestre e indicador ("III - 2026"); la
# tercera columna es el total nacional.

tasa_adecuado <- suppressMessages(
  read_xlsx(
    file.path(enemdu_dir, "2026_III_trimestre_Tabulados_Mercado_Laboral.xlsx"),
    sheet = "2. Tasas",
    range = cell_rows(c(4, NA)),
    col_names = FALSE,
    col_types = "text"
  )
) |>
  select(periodo = 1, indicador = 2, valor = 3) |>
  filter(str_squish(indicador) == "Empleo Adecuado/Pleno (%)") |>
  mutate(
    trimestre = str_c(
      str_extract(periodo, "\\d{4}"),
      ".",
      str_extract(periodo, "[IV]+")
    ),
    empleo_adecuado = as.numeric(valor)
  ) |>
  select(trimestre, empleo_adecuado)

serie <- pib_nivel |>
  left_join(pib_crecimiento, by = join_by(trimestre)) |>
  left_join(petroleo, by = join_by(trimestre)) |>
  left_join(petroleo_crecimiento, by = join_by(trimestre)) |>
  left_join(petroleo_nivel, by = join_by(trimestre)) |>
  left_join(tasa_adecuado, by = join_by(trimestre)) |>
  mutate(
    anio = as.integer(str_sub(trimestre, 1, 4)),
    n_trimestre = match(str_sub(trimestre, 6), c("I", "II", "III", "IV")),
    x = anio + (n_trimestre - 1) / 4
  )

# ---- Efecto base del petróleo ----
# En julio de 2025 pararon los dos oleoductos. El ejercicio reemplaza el valor
# agregado petrolero de ese trimestre por el promedio de los trimestres vecinos
# y vuelve a calcular el crecimiento del PIB. El peso del petróleo sale de los
# aportes que publica el BCE, que suman exacto; los niveles encadenados no.

efecto_base <- serie |>
  summarise(
    petroleo_observado = vab_petrolero_miles_usd[trimestre == trimestre_previo],
    petroleo_normal = mean(
      vab_petrolero_miles_usd[trimestre %in% c("2025.II", "2025.IV")]
    ),
    crecimiento = crecimiento[trimestre == trimestre_actual],
    peso_petroleo = aporte_petrolero[trimestre == trimestre_actual] /
      crecimiento_petrolero[trimestre == trimestre_actual]
  ) |>
  mutate(
    base_normal = 1 + peso_petroleo * (petroleo_normal / petroleo_observado - 1),
    crecimiento_sin_base = 100 * ((1 + crecimiento / 100) / base_normal - 1),
    puntos_base = crecimiento - crecimiento_sin_base,
    peso_base = 100 * puntos_base / crecimiento
  )

# ---- Microdatos de la ENEMDU ----
# Personas de 15 años o más en la población económicamente activa. En condact,
# 1 es empleo adecuado, 1 a 6 es empleo y 7 a 8 es desempleo.

archivos <- tibble::tibble(
  trimestre = c(trimestre_previo, trimestre_actual),
  zip = c(
    "2_BDD_DATOS_ABIERTOS_ENEMDU_2025_III_TRIMESTRE_CSV.zip",
    "2_BDD_DATOS_ABIERTOS_ENEMDU_2026_III_TRIMESTRE_CSV_FINAL.zip"
  ),
  csv = c(
    "enemdu_persona_2025_III_trimestre.csv",
    "enemdu_persona_2026_lII_trimestre.csv"
  )
)

pea <- pmap(archivos, \(trimestre, zip, csv) {
  read_delim(
    unz(file.path(enemdu_dir, zip), csv),
    delim = ";",
    col_types = cols(.default = "c"),
    col_select = c(p03, condact, rama1, estrato, upm, fexp),
    trim_ws = TRUE
  ) |>
    mutate(trimestre = trimestre)
}) |>
  list_rbind() |>
  mutate(
    across(c(p03, condact, rama1), as.integer),
    fexp = as.numeric(str_replace(fexp, ",", "."))
  ) |>
  filter(p03 >= 15, condact %in% 1:8) |>
  mutate(
    empleo_adecuado = as.numeric(condact == 1),
    subempleo = as.numeric(condact %in% 2:3)
  )

# Error estándar de cada tasa con el diseño del INEC (UPM, estrato y factor).
# Como hace el INEC, los dos trimestres se tratan como muestras independientes.

tasas <- c(trimestre_previo, trimestre_actual) |>
  map(\(periodo) {
    diseno <- svydesign(
      ids = ~upm,
      strata = ~estrato,
      weights = ~fexp,
      data = filter(pea, trimestre == periodo),
      nest = TRUE
    )
    estimado <- svymean(~ empleo_adecuado + subempleo, diseno)
    tibble::tibble(
      trimestre = periodo,
      indicador = names(coef(estimado)),
      tasa = 100 * coef(estimado),
      error = 100 * as.numeric(SE(estimado))
    )
  }) |>
  list_rbind()

prueba <- tasas |>
  summarise(
    cambio = tasa[trimestre == trimestre_actual] - tasa[trimestre == trimestre_previo],
    error = sqrt(sum(error^2)),
    .by = indicador
  ) |>
  mutate(z = cambio / error, significativo = abs(z) > 1.96)

# ---- Sectores: aporte al crecimiento y peso en el empleo ----
# Las 20 industrias del BCE y las 21 secciones de la CIIU (rama1) se llevan a
# los mismos 10 grupos.

grupos_bce <- tibble::tribble(
  ~industria, ~sector,
  "Agricultura ganadería y silvicultura", "Agricultura y pesca",
  "Pesca y acuicultura", "Agricultura y pesca",
  "Petróleo y minas", "Petróleo y minas",
  "Manufactura de productos alimenticios", "Manufactura",
  "Manufactura de productos no alimenticios", "Manufactura",
  "Refinados de petroleo", "Manufactura",
  "Suministro de electricidad y agua", "Electricidad y agua",
  "Construcción", "Construcción",
  "Comercio", "Comercio",
  "Transporte y almacenamiento", "Transporte",
  "Alojamiento y comidas", "Alojamiento y comidas",
  "Actividades financieras y de seguros", "Finanzas y seguros"
)

grupos_ciiu <- tibble::tibble(
  rama1 = c(1:9, 11L),
  sector = c(
    "Agricultura y pesca", "Petróleo y minas", "Manufactura",
    "Electricidad y agua", "Electricidad y agua", "Construcción", "Comercio",
    "Transporte", "Alojamiento y comidas", "Finanzas y seguros"
  )
)

aporte_sector <- leer_bce("vab_137_202603.xlsx", "Of_contr_ajus_agr_vY") |>
  filter(trimestre == trimestre_actual) |>
  pivot_longer(-c(trimestre, PIB), names_to = "industria", values_to = "aporte") |>
  filter(industria != "VAB TOTAL", !is.na(aporte)) |>
  left_join(grupos_bce, by = join_by(industria)) |>
  mutate(
    sector = case_when(
      industria == "Otros Elementos del PIB" ~ "Otros elementos del PIB",
      is.na(sector) ~ "Otros servicios",
      .default = sector
    )
  ) |>
  summarise(aporte = sum(aporte), pib = first(PIB), .by = sector) |>
  mutate(peso_crecimiento = 100 * aporte / pib)

empleo_sector <- pea |>
  filter(trimestre == trimestre_actual, condact %in% 1:6) |>
  left_join(grupos_ciiu, by = join_by(rama1)) |>
  mutate(sector = coalesce(sector, "Otros servicios")) |>
  summarise(
    empleo = sum(fexp),
    adecuado = sum(fexp * empleo_adecuado),
    .by = sector
  ) |>
  mutate(
    peso_empleo = 100 * empleo / sum(empleo),
    peso_adecuado = 100 * adecuado / sum(adecuado)
  )

sectores <- aporte_sector |>
  left_join(empleo_sector, by = join_by(sector))

# ---- Empleos por millón de dólares de valor agregado ----
# Matriz de Empleo e Ingresos 2024 (provisional): una columna por industria. La
# fila 8 trae los códigos, la 12 el valor agregado en miles de dólares y la 23
# el total de empleo. Petróleo junta servicios petroleros (13), extracción (14)
# y refinación (40); 59 es comercio.

mei <- suppressMessages(
  read_xlsx(
    "data/raw/bce_cuentas_anuales/mcn_mei_2018_2024p.xlsx",
    sheet = "MEI2024p",
    range = cell_limits(c(1, 1), c(40, NA)),
    col_names = FALSE,
    col_types = "text",
    .name_repair = "unique_quiet"
  )
)

industrias_mei <- tibble::tibble(
  codigo = as.character(mei[8, ]),
  vab_miles_usd = suppressWarnings(as.numeric(as.character(mei[12, ]))),
  empleo = suppressWarnings(as.numeric(as.character(mei[23, ])))
) |>
  filter(str_detect(codigo, "^\\d{2}$"), !is.na(empleo))

empleo_por_millon <- industrias_mei |>
  mutate(
    grupo = case_when(
      codigo %in% c("13", "14", "40") ~ "Petróleo",
      codigo == "59" ~ "Comercio",
      .default = "Resto"
    )
  ) |>
  bind_rows(mutate(industrias_mei, grupo = "Total")) |>
  summarise(
    empleos_por_millon = 1000 * sum(empleo) / sum(vab_miles_usd),
    .by = grupo
  )

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(
  list(
    serie = serie,
    tasas = tasas,
    prueba = prueba,
    sectores = sectores,
    efecto_base = efecto_base,
    demanda = demanda,
    empleo_por_millon = empleo_por_millon,
    source = paste(
      "BCE, Cuentas Nacionales Trimestrales, tercer trimestre de 2026 (boletín",
      "137, 24 de diciembre de 2026) y Matriz de Empleo e Ingresos",
      "2024; INEC, ENEMDU trimestral, tabulados y",
      "microdatos del tercer trimestre de 2025 y de 2026"
    )
  ),
  out_path
)
message("Guardado: ", out_path)
