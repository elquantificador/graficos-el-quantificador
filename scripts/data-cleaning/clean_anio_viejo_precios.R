# ============================================================
# clean_anio_viejo_precios.R
# Precios de monigotes que publicó la prensa en diciembre de 2025: el más bajo
# y el más alto por ciudad, y el rango según la altura.
# Requiere: data/raw/anio_viejo/precios_monigotes_prensa_2025.csv
# Guarda:   data/processed/anio_viejo_precios.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_anio_viejo_precios.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr", "stringr"))

raw_path <- "data/raw/anio_viejo/precios_monigotes_prensa_2025.csv"
out_path <- "data/processed/anio_viejo_precios.rds"

precios <- readr::read_csv(
  raw_path,
  col_types = readr::cols(tamano_cm = "c")
)

# Salen las caretas, las máscaras y las cabezas de disfraz, que son otro
# producto.

monigotes <- precios |>
  dplyr::filter(
    !stringr::str_detect(
      dplyr::coalesce(tamano_texto, ""),
      "careta|máscara|cabeza"
    )
  )

# Por ciudad (66_c). El rango va del menor al mayor precio publicado. Cuenca
# solo tiene el precio de un gigante de 5 metros, así que no entra: no muestra
# cuánto cuesta el más barato. En Loja la nota solo dice "desde $5". En
# Guayaquil, Quito y Machala las notas dicen "más de" en el precio más alto.

ciudades <- monigotes |>
  dplyr::summarise(
    minimo = min(precio_min_usd, na.rm = TRUE),
    maximo = max(precio_min_usd, precio_max_usd, na.rm = TRUE),
    precios = dplyr::n(),
    notas = dplyr::n_distinct(enlace),
    .by = ciudad
  ) |>
  dplyr::filter(ciudad != "Cuenca") |>
  dplyr::mutate(
    maximo = dplyr::if_else(ciudad == "Loja", NA, maximo),
    etiqueta_max = stringr::str_c(
      dplyr::if_else(
        ciudad %in% c("Guayaquil", "Quito", "Machala"),
        "más de $", "$"
      ),
      maximo
    )
  )

# Por altura (66_d). La altura es la que da cada nota. El precio "desde $50"
# para más de 1,50 m no entra, porque no tiene tope ni una altura precisa.

alturas <- c(
  "20 a 30 cm", "50 a 60 cm", "60 cm a 1 m", "1,40 m", "1,80 a 2 m",
  "Más de 2 m", "2,50 m", "3 a 3,50 m", "4 a 5 m"
)

con_medida <- precios |>
  dplyr::filter(!is.na(tamano_cm), tamano_cm != "150") |>
  dplyr::mutate(
    altura = dplyr::case_when(
      tamano_cm == "20-30" ~ "20 a 30 cm",
      tamano_cm == "50-60" ~ "50 a 60 cm",
      tamano_cm %in% c("60-100", "100") ~ "60 cm a 1 m",
      tamano_cm == "140" ~ "1,40 m",
      tamano_cm == "180" ~ "1,80 a 2 m",
      tamano_cm == "200" & ciudad == "Quito" ~ "1,80 a 2 m",
      tamano_cm == "200" & ciudad == "Guayaquil" ~ "Más de 2 m",
      tamano_cm == "250" ~ "2,50 m",
      tamano_cm %in% c("300", "350") ~ "3 a 3,50 m",
      tamano_cm %in% c("400", "500") ~ "4 a 5 m"
    ),
    altura = factor(altura, alturas)
  )

por_altura <- con_medida |>
  dplyr::summarise(
    minimo = min(precio_min_usd),
    maximo = max(precio_min_usd, precio_max_usd, na.rm = TRUE),
    precios = dplyr::n(),
    .by = altura
  ) |>
  dplyr::arrange(altura)

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(
  list(
    monigotes = monigotes,
    ciudades = ciudades,
    con_medida = con_medida,
    por_altura = por_altura
  ),
  out_path
)
message("Guardado: ", out_path)
