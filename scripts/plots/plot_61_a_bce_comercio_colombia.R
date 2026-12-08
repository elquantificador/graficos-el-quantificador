# ============================================================
# plot_61_a_bce_comercio_colombia.R
# Author: Daniel Sánchez Pazmiño
# Purpose: Exportaciones e importaciones mensuales de Ecuador con Colombia,
#          enero de 2025 a septiembre de 2026, con el período de la tasa de
#          seguridad sombreado y la caída de febrero a mayo frente a 2025.
# Inputs:  data/processed/bce_comercio_colombia.rds
# Outputs: outputs/figures/61_a_comercio-colombia-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_comercio_colombia.R
#   Rscript scripts/plots/plot_61_a_bce_comercio_colombia.R
# ============================================================

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "stringr", "tibble", "ragg"))

input_path <- "data/processed/bce_comercio_colombia.rds"
out_path <- "outputs/figures/61_a_comercio-colombia-ecuador.png"

tasa_inicio <- as.Date("2026-02-01")
tasa_fin <- as.Date("2026-05-01")
serie_colores <- c(
  "Importaciones" = HOUSE_CATEGORICAL[1],
  "Exportaciones" = HOUSE_CATEGORICAL[2]
)
meses <- c(
  "Ene", "Feb", "Mar", "Abr", "May", "Jun",
  "Jul", "Ago", "Sep", "Oct", "Nov", "Dic"
)

# 1. Read inputs ----

comercio <- readRDS(input_path)

# 2. Prepare data ----

mensual <- comercio |>
  filter(fecha >= as.Date("2025-01-01"))

# Febrero a mayo de cada año: los cuatro meses en que rigió la tasa en 2026.

tasa_meses <- comercio |>
  filter(
    format(fecha, "%m") %in% c("02", "03", "04", "05"),
    format(fecha, "%Y") %in% c("2025", "2026")
  ) |>
  mutate(anio = format(fecha, "%Y")) |>
  summarise(valor = sum(valor_millones_usd), .by = c(serie, anio))

total_anio <- tasa_meses |>
  summarise(valor = sum(valor), .by = anio)

cambio_serie <- tasa_meses |>
  summarise(
    cambio = valor[anio == "2026"] / valor[anio == "2025"] - 1,
    .by = serie
  )

valor_2025 <- total_anio$valor[total_anio$anio == "2025"]
valor_2026 <- total_anio$valor[total_anio$anio == "2026"]
cambio_total <- valor_2026 / valor_2025 - 1
caida_total <- valor_2025 - valor_2026

formato_pct <- \(x) str_replace(sprintf("%.0f%%", 100 * x), "-", "−")
etiqueta_mes <- \(x) paste0(meses[as.integer(format(x, "%m"))], "\n", format(x, "%Y"))

# The percentage falls sit at the bottom of the shaded band in each series
# colour; the series names sit next to their lines at the start of 2025.

centro_tasa <- tasa_inicio + (tasa_fin - tasa_inicio) / 2

etiquetas_cambio <- cambio_serie |>
  mutate(
    fecha = centro_tasa,
    valor_millones_usd = if_else(serie == "Importaciones", 34, 16),
    etiqueta = formato_pct(cambio)
  )

etiquetas_serie <- tibble(
  serie = c("Importaciones", "Exportaciones"),
  fecha = as.Date(c("2025-01-01", "2025-01-01")),
  valor_millones_usd = c(185, 45)
)

title_raw <- paste0(
  "Mientras regía la tasa de seguridad, el comercio con Colombia cayó ",
  str_remove(formato_pct(cambio_total), "−")
)
subtitle_raw <- paste(
  "Exportaciones e importaciones de Ecuador con Colombia por mes, enero de 2025",
  "a septiembre de 2026, millones de USD FOB"
)
caption_raw <- paste0(
  "Fuente: Banco Central del Ecuador (BCE), comercio exterior por país, ",
  "consulta del 6 de diciembre de 2026. ",
  "Elaboración: Angel Alava González y Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE. ",
  "Nota: la zona sombreada es febrero a mayo de 2026, cuando rigió la tasa. ",
  "Los porcentajes comparan la suma de esos cuatro meses con febrero a mayo de 2025. ",
  "El comercio total (exportaciones más importaciones) bajó USD ",
  round(caida_total), " millones."
)

# 3. Write output ----

p_base <- ggplot(mensual, aes(x = fecha, y = valor_millones_usd, colour = serie)) +
  annotate(
    "rect",
    xmin = tasa_inicio - 15,
    xmax = tasa_fin + 15,
    ymin = -Inf,
    ymax = Inf,
    fill = HOUSE_CONTEXT,
    alpha = 0.45
  ) +
  annotate(
    "text",
    x = centro_tasa,
    y = 222,
    label = "Tasa de\nseguridad",
    vjust = 1,
    lineheight = 0.95,
    size = 3,
    colour = "grey20"
  ) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.2) +
  geom_text(
    data = etiquetas_serie,
    aes(label = serie),
    hjust = 0,
    size = 3,
    fontface = "bold"
  ) +
  geom_text(
    data = etiquetas_cambio,
    aes(label = etiqueta),
    size = 3,
    fontface = "bold"
  ) +
  scale_colour_manual(values = serie_colores, guide = "none") +
  scale_x_date(
    date_breaks = "3 months",
    labels = etiqueta_mes,
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  scale_y_continuous(limits = c(0, 230), breaks = seq(0, 200, 50)) +
  labs(
    title = wrap_title_house(title_raw),
    subtitle = wrap_subtitle_house(subtitle_raw),
    caption = wrap_caption_house(caption_raw),
    x = NULL,
    y = "Millones de USD (FOB)"
  ) +
  coord_cartesian(clip = "off") +
  theme_quantificador()

p_final <- add_logo(p_base)

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(
  out_path,
  plot = p_final,
  width = 4,
  height = 5,
  units = "in",
  dpi = 300,
  device = ragg::agg_png
)
message("Guardado: ", out_path)
