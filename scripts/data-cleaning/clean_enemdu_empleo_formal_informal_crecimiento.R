# ============================================================
# clean_enemdu_empleo_formal_informal_crecimiento.R
# Calcula niveles y aportes al crecimiento interanual del empleo
# por sector, diciembre 2007-2025, a partir del tabulado agregado
# de la ENEMDU.
# Requiere: data/raw/enemdu/202603_Tabulados_Mercado_Laboral_EXCEL (2).xlsx
# Guarda:   data/processed/enemdu_empleo_formal_informal_crecimiento.rds
#           outputs/tables/draft_empleo_formal_informal_crecimiento_ecuador.csv
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_enemdu_empleo_formal_informal_crecimiento.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "tidyr", "readxl", "readr", "tibble"))

in_path <- "data/raw/enemdu/202603_Tabulados_Mercado_Laboral_EXCEL (2).xlsx"
out_rds <- "data/processed/enemdu_empleo_formal_informal_crecimiento.rds"
out_csv <- "outputs/tables/draft_empleo_formal_informal_crecimiento_ecuador.csv"

anios_esperados <- 2007:2025

if (!file.exists(in_path)) {
  stop(
    "No se encontró el tabulado en '", in_path, "'. ",
    "El insumo debe estar versionado en data/raw/enemdu/.",
    call. = FALSE
  )
}

# 0. Utilidades de lectura ----
# Las etiquetas de hojas, bloques y categorías se comparan sin acentos ni
# mayúsculas, para no depender de la codificación del archivo.
quitar_acentos <- function(x) {
  chartr("áéíóúüÁÉÍÓÚÜñÑ", "aeiouuAEIOUUnN", as.character(x))
}

normaliza <- function(x) {
  x <- quitar_acentos(x)
  x <- tolower(trimws(x))
  gsub("[[:space:]]+", " ", x)
}

hojas <- readxl::excel_sheets(in_path)

buscar_hoja <- function(etiqueta) {
  encontradas <- hojas[normaliza(hojas) == normaliza(etiqueta)]
  if (length(encontradas) != 1) {
    stop(
      "No se encontró la hoja '", etiqueta, "'. Hojas disponibles: ",
      paste(hojas, collapse = "; "),
      call. = FALSE
    )
  }
  encontradas
}

hoja_poblaciones <- buscar_hoja("1. Poblaciones")
hoja_sectorizacion <- buscar_hoja("4. Sectorización del Empleo")

# 1. Hoja 1: empleo nacional de cada diciembre ----
# Formato largo: una fila por período e indicador. El total nacional es la
# columna cuyo primer encabezado dice "Nacional" y el segundo "Total".
poblaciones <- suppressWarnings(
  readxl::read_excel(
    in_path,
    sheet = hoja_poblaciones,
    col_names = FALSE,
    .name_repair = "minimal"
  )
)

encabezado_1 <- normaliza(unlist(poblaciones[1, ], use.names = FALSE))
encabezado_2 <- normaliza(unlist(poblaciones[2, ], use.names = FALSE))

col_periodo <- which(encabezado_1 == "periodo")
col_indicador <- which(encabezado_1 == "indicadores")
col_nacional <- which(encabezado_1 == "nacional" & encabezado_2 == "total")

for (buscada in list(
  periodo = col_periodo,
  indicadores = col_indicador,
  nacional_total = col_nacional
)) {
  if (length(buscada) != 1) {
    stop(
      "No se pudo identificar una única columna de la hoja '", hoja_poblaciones,
      "'. Revisa los encabezados de las filas 1 y 2.",
      call. = FALSE
    )
  }
}

periodo_txt <- trimws(as.character(poblaciones[[col_periodo]]))
indicador_txt <- normaliza(poblaciones[[col_indicador]])
empleo_nacional <- suppressWarnings(as.numeric(poblaciones[[col_nacional]]))

es_diciembre <- grepl("^dic-[0-9]{2}$", periodo_txt)
filas_empleo <- which(indicador_txt == "empleo" & es_diciembre)

empleo_nacional_dic <- tibble::tibble(
  periodo = periodo_txt[filas_empleo],
  anio = 2000L + as.integer(sub("^dic-", "", periodo_txt[filas_empleo])),
  empleo_nacional = empleo_nacional[filas_empleo]
) |>
  dplyr::arrange(anio)

if (!identical(sort(empleo_nacional_dic$anio), anios_esperados)) {
  stop(
    "La hoja '", hoja_poblaciones, "' no cubre los 19 diciembres de 2007 a 2025. ",
    "Años encontrados: ",
    paste(sort(empleo_nacional_dic$anio), collapse = ", "),
    call. = FALSE
  )
}

if (anyNA(empleo_nacional_dic$empleo_nacional) ||
    any(empleo_nacional_dic$empleo_nacional <= 0)) {
  stop("Hay valores faltantes o no positivos en el empleo nacional.", call. = FALSE)
}

# 2. Hoja 4: participaciones nacionales por sector ----
sectorizacion <- suppressWarnings(
  readxl::read_excel(
    in_path,
    sheet = hoja_sectorizacion,
    col_names = FALSE,
    .name_repair = "minimal"
  )
)

# Los encabezados de período pueden venir como texto ("dic-25"), como fecha
# con formato "mmm-aa" o como serial de Excel. Se normalizan a mes y año.
meses_abreviados <- c(
  ene = 1L, feb = 2L, mar = 3L, abr = 4L, may = 5L, jun = 6L,
  jul = 7L, ago = 8L, sep = 9L, set = 9L, oct = 10L, nov = 11L, dic = 12L
)

partir_periodo <- function(valor) {
  if (inherits(valor, c("POSIXct", "POSIXlt"))) valor <- as.Date(valor)
  if (inherits(valor, "Date")) {
    return(c(
      mes = as.integer(format(valor, "%m")),
      anio = as.integer(format(valor, "%Y"))
    ))
  }
  if (is.numeric(valor) && !is.na(valor) && valor > 20000 && valor < 60000) {
    fecha <- as.Date(valor, origin = "1899-12-30")
    return(c(
      mes = as.integer(format(fecha, "%m")),
      anio = as.integer(format(fecha, "%Y"))
    ))
  }
  texto <- tolower(trimws(as.character(valor)))
  partes <- regmatches(texto, regexec("^([a-z]{3})-?([0-9]{2})$", texto))[[1]]
  if (length(partes) == 3 && partes[2] %in% names(meses_abreviados)) {
    return(c(
      mes = unname(meses_abreviados[[partes[2]]]),
      anio = 2000L + as.integer(partes[3])
    ))
  }
  c(mes = NA_integer_, anio = NA_integer_)
}

periodo_en_columna <- function(fila) {
  t(vapply(
    seq_len(ncol(sectorizacion)),
    function(j) partir_periodo(sectorizacion[[j]][fila]),
    integer(2)
  ))
}

# La fila de encabezado es la primera que contiene períodos reconocibles.
filas_con_periodo <- which(vapply(
  seq_len(nrow(sectorizacion)),
  function(fila) any(!is.na(periodo_en_columna(fila)[, "mes"])),
  logical(1)
))

if (length(filas_con_periodo) == 0) {
  stop(
    "No se encontró la fila de períodos en '", hoja_sectorizacion, "'.",
    call. = FALSE
  )
}
fila_encabezado <- filas_con_periodo[1]

periodos_columna <- periodo_en_columna(fila_encabezado)
columnas_diciembre <- which(
  periodos_columna[, "mes"] == 12L &
    periodos_columna[, "anio"] %in% anios_esperados
)
anios_diciembre <- periodos_columna[columnas_diciembre, "anio"]

if (anyDuplicated(anios_diciembre)) {
  stop("Hay más de una columna de diciembre para el mismo año.", call. = FALSE)
}

if (!identical(sort(anios_diciembre), anios_esperados)) {
  stop(
    "La hoja '", hoja_sectorizacion, "' no tiene una columna por cada diciembre ",
    "de 2007 a 2025. Años encontrados: ",
    paste(sort(anios_diciembre), collapse = ", "),
    call. = FALSE
  )
}

# Bloque y categoría: el nombre del bloque aparece solo en la primera fila
# del bloque, así que se propaga hacia abajo antes de filtrar. La categoría
# se identifica por nombre, no por posición, para no depender de la fila
# vacía que desfasa los índices.
bloque_txt <- normaliza(sectorizacion[[1]])
vacio <- is.na(bloque_txt) | bloque_txt == ""
for (i in seq_along(bloque_txt)) {
  if (vacio[i] && i > 1) bloque_txt[i] <- bloque_txt[i - 1]
}
categoria_txt <- normaliza(sectorizacion[[2]])

categorias <- c(
  formal = "sector formal",
  informal = "sector informal",
  domestico = "empleo domestico",
  no_clasificado = "no clasificados por sector"
)

filas_categoria <- vapply(
  names(categorias),
  function(nombre) {
    fila <- which(bloque_txt == "nacional" & categoria_txt == categorias[[nombre]])
    if (length(fila) != 1) {
      stop(
        "La categoría '", categorias[[nombre]], "' del bloque Nacional ",
        "aparece ", length(fila), " veces en '", hoja_sectorizacion, "'.",
        call. = FALSE
      )
    }
    fila
  },
  integer(1)
)

participaciones <- t(vapply(
  columnas_diciembre,
  function(j) {
    suppressWarnings(as.numeric(sectorizacion[[j]][filas_categoria]))
  },
  numeric(length(filas_categoria))
))
colnames(participaciones) <- names(categorias)
participaciones <- tibble::as_tibble(participaciones)
participaciones$anio <- anios_diciembre

if (anyNA(participaciones)) {
  stop("Hay participaciones faltantes o no numéricas en la hoja de sectorización.",
       call. = FALSE)
}

suma_participaciones <- rowSums(participaciones[names(categorias)])
if (any(abs(suma_participaciones - 1) > 1e-8)) {
  stop(
    "Las cuatro participaciones no suman 1 en algún diciembre. ",
    "Máxima desviación: ", signif(max(abs(suma_participaciones - 1)), 4),
    call. = FALSE
  )
}

# 3. Niveles por sector y aportes ----
serie <- dplyr::inner_join(
  empleo_nacional_dic,
  participaciones,
  by = "anio"
) |>
  dplyr::arrange(anio)

if (nrow(serie) != length(anios_esperados)) {
  stop("La serie no tiene una fila por año.", call. = FALSE)
}

# El empleo del sector se reconstruye aplicando la participación nacional al
# empleo nacional del mismo diciembre. Se conserva la precisión completa de
# las celdas hasta este punto.
serie <- serie |>
  dplyr::mutate(
    formal = formal * empleo_nacional,
    informal = informal * empleo_nacional,
    domestico = domestico * empleo_nacional,
    no_clasificado = no_clasificado * empleo_nacional
  )

desvio_niveles <- max(
  abs(
    serie$formal + serie$informal + serie$domestico + serie$no_clasificado -
      serie$empleo_nacional
  )
)
if (desvio_niveles > 1) {
  stop(
    "El empleo reconstruido no coincide con el empleo nacional (desvío ",
    signif(desvio_niveles, 4), " personas).",
    call. = FALSE
  )
}

serie <- serie |>
  dplyr::mutate(
    dplyr::across(
      c(empleo_nacional, formal, informal, domestico, no_clasificado),
      ~ dplyr::lag(.x),
      .names = "{.col}_previo"
    )
  ) |>
  dplyr::mutate(
    delta_total = empleo_nacional - empleo_nacional_previo,
    delta_formal = formal - formal_previo,
    delta_informal = informal - informal_previo,
    delta_domestico = domestico - domestico_previo,
    delta_no_clasificado = no_clasificado - no_clasificado_previo,
    # El crecimiento total se calcula directamente con el empleo nacional,
    # no como suma de los aportes.
    crecimiento_total_pct = 100 * delta_total / empleo_nacional_previo,
    aporte_formal_pp = 100 * delta_formal / empleo_nacional_previo,
    aporte_informal_pp = 100 * delta_informal / empleo_nacional_previo,
    aporte_domestico_pp = 100 * delta_domestico / empleo_nacional_previo,
    aporte_no_clasificado_pp = 100 * delta_no_clasificado / empleo_nacional_previo,
    suma_aportes_pp = aporte_formal_pp +
      aporte_informal_pp +
      aporte_domestico_pp +
      aporte_no_clasificado_pp,
    error_identidad_pp = crecimiento_total_pct - suma_aportes_pp,
    # La tasa de informalidad usa solo el sector informal.
    tasa_informalidad_pct = 100 * informal / empleo_nacional,
    participacion_formal_pct = 100 * formal / empleo_nacional,
    participacion_informal_pct = 100 * informal / empleo_nacional,
    participacion_domestico_pct = 100 * domestico / empleo_nacional,
    participacion_no_clasificado_pct = 100 * no_clasificado / empleo_nacional,
    contribucion_formal_pct = dplyr::if_else(
      delta_total > 0, 100 * delta_formal / delta_total, NA_real_
    ),
    contribucion_informal_pct = dplyr::if_else(
      delta_total > 0, 100 * delta_informal / delta_total, NA_real_
    ),
    contribucion_domestico_pct = dplyr::if_else(
      delta_total > 0, 100 * delta_domestico / delta_total, NA_real_
    ),
    contribucion_no_clasificado_pct = dplyr::if_else(
      delta_total > 0, 100 * delta_no_clasificado / delta_total, NA_real_
    )
  )

serie_variaciones <- dplyr::filter(serie, !is.na(crecimiento_total_pct))
if (nrow(serie_variaciones) != length(anios_esperados) - 1) {
  stop("Las variaciones no cubren los 18 años de 2008 a 2025.", call. = FALSE)
}
if (anyDuplicated(serie$anio)) {
  stop("Hay más de una fila por año en la serie.", call. = FALSE)
}

# 4. Controles ----
error_max <- max(abs(serie$error_identidad_pp), na.rm = TRUE)
if (!is.finite(error_max) || error_max > 1e-8) {
  stop(
    "La identidad contable no se cumple: error máximo = ",
    signif(error_max, 4), " pp",
    call. = FALSE
  )
}
message("Control 1/3 · error máximo de la identidad contable: ",
        signif(error_max, 4), " pp (18 años)")

# Redondeo a dos decimales: se informa cuántos años dejan de sumar por
# centésimas. Es un artefacto de presentación, no de cálculo.
variaciones_redondeadas <- serie_variaciones |>
  dplyr::transmute(
    anio,
    suma_redondeada = round(aporte_formal_pp, 2) + round(aporte_informal_pp, 2) +
      round(aporte_domestico_pp, 2) + round(aporte_no_clasificado_pp, 2),
    total_redondeado = round(crecimiento_total_pct, 2)
  ) |>
  dplyr::mutate(diferencia = suma_redondeada - total_redondeado)
anios_redondeo <- variaciones_redondeadas |>
  dplyr::filter(abs(diferencia) >= 0.005) |>
  dplyr::pull(anio)
message(
  "Control 2/3 · años con diferencia de 0,01 pp al redondear: ",
  if (length(anios_redondeo) == 0) "ninguno" else paste(anios_redondeo, collapse = ", ")
)

fila_2025 <- dplyr::filter(serie, anio == 2025)
referencia_2025 <- c(
  aporte_formal_pp = 3.48,
  aporte_informal_pp = -3.75,
  aporte_domestico_pp = 0.04,
  aporte_no_clasificado_pp = 0.37,
  crecimiento_total_pct = 0.14
)
desvio_2025 <- abs(
  unlist(fila_2025[names(referencia_2025)], use.names = FALSE) - referencia_2025
)
if (any(desvio_2025 > 0.005)) {
  stop(
    "2025 no reproduce la referencia esperada. Desvíos: ",
    paste(names(referencia_2025), signif(desvio_2025, 3), sep = " = ", collapse = "; "),
    call. = FALSE
  )
}
message(
  "Control 3/3 · 2025 reproduce la referencia: formal +3,48; informal -3,75; ",
  "doméstico +0,04; no clasificado +0,37; total +0,14"
)

# 5. Exportar ----
tabla <- serie |>
  dplyr::transmute(
    anio,
    periodo = "diciembre",
    empleo_total_miles = empleo_nacional / 1000,
    formal_miles = formal / 1000,
    informal_miles = informal / 1000,
    domestico_miles = domestico / 1000,
    no_clasificado_miles = no_clasificado / 1000,
    crecimiento_total_pct,
    aporte_formal_pp,
    aporte_informal_pp,
    aporte_domestico_pp,
    aporte_no_clasificado_pp,
    tasa_informalidad_pct,
    participacion_formal_pct,
    participacion_informal_pct,
    participacion_domestico_pct,
    participacion_no_clasificado_pct,
    contribucion_formal_pct,
    contribucion_informal_pct,
    contribucion_domestico_pct,
    contribucion_no_clasificado_pct
  )

metadata <- list(
  archivo_entrada = basename(in_path),
  formato_entrada = "Excel .xlsx (tabulado agregado de la ENEMDU)",
  hojas = c(hoja_poblaciones, hoja_sectorizacion),
  empleo_nacional = "hoja 1, indicador Empleo, columna Nacional Total",
  participaciones = paste(
    "hoja 4, bloque Nacional, categorías Sector Formal, Sector Informal,",
    "Empleo Doméstico y No Clasificados por Sector"
  ),
  niveles = "participación nacional por sector × empleo nacional del mismo diciembre",
  denominador = "empleo nacional de diciembre del año anterior",
  crecimiento_total = "100 × (empleo nacional t − empleo nacional t−1) / empleo nacional t−1",
  tasa_informalidad = "empleo del sector informal / empleo total",
  periodo = "diciembre 2007-2025; variaciones 2008-2025",
  comparabilidad = "en revisión; ver ficha de la fuente",
  validacion_2025 = paste(
    "confirmada contra el boceto de RStudio para 2025;",
    "comparación pendiente para 2008-2024"
  ),
  significancia = "no se calculan errores estándar en esta versión",
  fecha_calculo = Sys.Date()
)

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)

saveRDS(list(serie = serie, tabla = tabla, metadata = metadata), out_rds)
readr::write_csv(tabla, out_csv, na = "")

print(
  tabla |>
    dplyr::transmute(
      anio,
      dplyr::across(
        c(
          crecimiento_total_pct,
          aporte_formal_pp,
          aporte_informal_pp,
          aporte_domestico_pp,
          aporte_no_clasificado_pp
        ),
        ~ round(.x, 2)
      )
    ),
  n = 18
)

message("Guardado: ", out_rds)
message("Guardado: ", out_csv)
