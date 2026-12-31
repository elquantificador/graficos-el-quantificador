# ============================================================
# download_google_trends_gasolina.R
# Descarga el interés de búsqueda diario de "gasolina" en Ecuador de los
# últimos tres meses. Google Trends trabaja con muestras, así que los valores
# pueden variar un poco entre descargas. No correr salvo para actualizar.
# Requiere: conexión a internet
# Guarda:   data/raw/google_trends/gasolina_ecuador_diario.csv
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/download_google_trends_gasolina.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("gtrendsR", "readr", "dplyr"))

out_path <- "data/raw/google_trends/gasolina_ecuador_diario.csv"

# tz = 300 es la hora de Ecuador, cinco horas detrás de UTC.

consulta <- gtrends(
  "gasolina",
  geo = "EC",
  time = "today 3-m",
  tz = 300,
  onlyInterest = TRUE
)

diario <- consulta$interest_over_time |>
  transmute(
    fecha = as.Date(date),
    termino = keyword,
    interes = as.character(hits),
    fecha_descarga = Sys.Date()
  )

write_csv(diario, out_path)
message("Guardado: ", out_path)

# Consultas relacionadas de los últimos siete días. "rising" es el aumento
# frente a los siete días anteriores; "Breakout" es un aumento de más de 5.000%.

relacionadas <- gtrends("gasolina", geo = "EC", time = "now 7-d", tz = 300)

relacionadas_path <- "data/raw/google_trends/gasolina_ecuador_relacionadas.csv"

relacionadas$related_queries |>
  transmute(
    tipo = related_topics,
    consulta = value,
    valor = as.character(subject),
    fecha_descarga = Sys.Date()
  ) |>
  write_csv(relacionadas_path)
message("Guardado: ", relacionadas_path)
