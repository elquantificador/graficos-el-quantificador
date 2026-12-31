# ============================================================
# plot_71_d_google_trends_provincias.R
# Provincias donde más pesa la búsqueda de "gasolina" en Google.
# Requiere: data/processed/google_trends_provincias.rds
# Guarda:   outputs/figures/71_d_provincias-gasolina-ecuador.png y _h.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_71_d_google_trends_provincias.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "stringr"))

out_path <- "outputs/figures/71_d_provincias-gasolina-ecuador.png"
horizontal_path <- "outputs/figures/71_d_provincias-gasolina-ecuador_h.png"
spec <- house_spec("portrait")

# Las diez primeras, más Guayas y Azuay como referencia.

provincias <- readRDS("data/processed/google_trends_provincias.rds") |>
  filter(min_rank(desc(indice)) <= 10 | provincia %in% c("Guayas", "Azuay")) |>
  mutate(
    provincia_orden = reorder(provincia, indice),
    color = if_else(
      provincia %in% c("Guayas", "Azuay"), HOUSE_CONTEXT, HOUSE_PRIMARY
    )
  )

p_base <- ggplot(provincias, aes(x = indice, y = provincia_orden)) +
  geom_col(aes(fill = color), width = 0.7) +
  geom_text(aes(label = indice), hjust = -0.25, size = 2.7, colour = "grey20") +
  scale_fill_identity() +
  scale_x_continuous(limits = c(0, 112), expand = expansion(0)) +
  labs(
    title = wrap_title_house(
      "«Gasolina» se busca mucho más en Imbabura y Pichincha que en Guayas"
    ),
    subtitle = wrap_subtitle_house(
      paste(
        "Interés de búsqueda de «gasolina» en Google por provincia, Ecuador,",
        "últimos siete días (máximo = 100)"
      )
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: Google Trends, consultado el 30 de diciembre de 2026.",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de",
        "Laboratorio LIDE.",
        "Nota: las diez primeras provincias, más Guayas y Azuay. El índice mide",
        "el peso de la búsqueda dentro de cada provincia, no cuántas búsquedas",
        "hubo ni cuánta gasolina falta."
      )
    ),
    x = NULL,
    y = NULL
  ) +
  theme_quantificador() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks = element_blank(),
    axis.line.x = element_blank()
  )

ggsave(
  filename = out_path,
  plot = house_apply_logo(p_base, "portrait"),
  width = spec$width,
  height = spec$height,
  units = "in",
  dpi = spec$dpi,
  device = ragg::agg_png,
  bg = "white"
)
message("Guardado: ", out_path)

# Versión horizontal para X, Facebook y Bluesky: el mismo gráfico a todo el
# ancho, con el texto envuelto para 16:9.

p_ancho <- p_base +
  labs(
    title = str_wrap(p_base$labels$title, 70),
    subtitle = str_wrap(p_base$labels$subtitle, 105),
    caption = str_wrap(p_base$labels$caption, 138)
  )

ggsave(
  filename = horizontal_path,
  plot = add_logo(p_ancho, x = 0.91, y = 0.17, width = 0.06, height = 0.1),
  width = 6.4,
  height = 3.6,
  units = "in",
  dpi = 300,
  device = ragg::agg_png,
  bg = "white"
)
message("Guardado: ", horizontal_path)
