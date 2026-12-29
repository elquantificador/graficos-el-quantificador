# ============================================================
# plot_65_a_sri_ventas_diciembre.R
# Ventas mensuales del sector comercio declaradas al SRI, enero 2019 a
# diciembre 2025, con diciembre resaltado. Portada del carrusel de Navidad.
# Requiere: data/processed/sri_ventas_comercio.rds
# Guarda:   outputs/figures/65_a_ventas-comercio-diciembre-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_sri_ventas_comercio.R
#   Rscript scripts/plots/plot_65_a_sri_ventas_diciembre.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg"))

out_path <- "outputs/figures/65_a_ventas-comercio-diciembre-ecuador.png"

ventas <- readRDS("data/processed/sri_ventas_comercio.rds")$mensual |>
  dplyr::mutate(miles_millones = ventas / 1e9)

# Cada diciembre lleva su porcentaje sobre el promedio mensual de su año.

diciembres <- ventas |>
  dplyr::filter(mes == 12) |>
  dplyr::mutate(etiqueta = paste0("+", round(100 * sobre_promedio), "%"))
dic_2025 <- dplyr::filter(diciembres, anio == 2025)

title_text <- paste0(
  "En diciembre, el comercio vende ", round(100 * dic_2025$sobre_promedio),
  "% más que en un mes promedio"
)
subtitle_text <- "Ventas mensuales del sector comercio declaradas al SRI, en miles de millones de dólares, Ecuador, 2019 a 2025"
caption_text <- wrap_caption_house(paste(
  "Fuente: Servicio de Rentas Internas (SRI), ventas y compras por actividad económica, 2019 a 2025.",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE.",
  "Nota: Comercio es la sección G de la CIIU, que incluye el comercio al por mayor y al",
  "por menor y la reparación de vehículos. Las ventas son las ventas netas declaradas,",
  "sin IVA, más las exportaciones, en dólares corrientes. Los porcentajes comparan cada",
  "diciembre con el promedio mensual de su año. Diciembre fue el mes con más ventas en",
  "todos los años."
))

p_base <- ggplot(ventas, aes(x = fecha, y = miles_millones)) +
  geom_line(colour = HOUSE_SEQUENTIAL[3], linewidth = 0.55) +
  geom_point(data = diciembres, colour = HOUSE_PRIMARY, size = 1.8) +
  geom_text(
    data = diciembres,
    aes(label = etiqueta),
    colour = HOUSE_PRIMARY, size = 3, fontface = "bold", vjust = -0.9
  ) +
  annotate(
    "text",
    x = as.Date("2019-03-01"), y = 14.6, hjust = 0, size = 3,
    colour = HOUSE_PRIMARY, fontface = "bold",
    label = "Diciembre frente al promedio del año"
  ) +
  scale_x_date(
    breaks = seq(as.Date("2019-07-01"), as.Date("2025-07-01"), by = "1 year"),
    date_labels = "%Y",
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  scale_y_continuous(
    labels = label_number_intl(accuracy = 1),
    breaks = seq(2, 14, by = 2),
    limits = c(2, 15),
    expand = expansion(mult = c(0, 0.02))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = wrap_title_house(title_text),
    subtitle = wrap_subtitle_house(subtitle_text),
    caption = caption_text,
    x = NULL,
    y = "Miles de millones de dólares"
  ) +
  theme_quantificador()

# El logo se apoya en el eje horizontal, en el margen derecho, lejos de los datos.

p_final <- add_logo(p_base, y = 0.21)

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(out_path, plot = p_final, width = 4, height = 5, dpi = 300, device = ragg::agg_png)
message("Guardado: ", out_path)
