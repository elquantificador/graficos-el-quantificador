# ============================================================
# plot_71_a_google_trends_gasolina.R
# Grafica las búsquedas diarias de "gasolina" en Google en Ecuador.
# Requiere: data/processed/google_trends_gasolina.rds
# Guarda:   outputs/figures/71_a_busquedas-gasolina-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_google_trends_gasolina.R
#   Rscript scripts/plots/plot_71_a_google_trends_gasolina.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg"))

out_path <- "outputs/figures/71_a_busquedas-gasolina-ecuador.png"
horizontal_path <- "outputs/figures/71_a_busquedas-gasolina-ecuador_h.png"
spec <- house_spec("portrait")

diario <- readRDS("data/processed/google_trends_gasolina.rds")

# Los precios de Extra y Ecopaís cambian el 12 de cada mes.

ajustes <- diario |>
  filter(fecha %in% as.Date(c("2026-10-12", "2026-11-12", "2026-12-12")))

pico <- diario |> slice_max(interes, n = 1)

p_base <- ggplot(diario, aes(fecha, interes)) +
  geom_line(colour = HOUSE_PRIMARY, linewidth = 0.6) +
  geom_point(data = ajustes, colour = "grey40", size = 1.6) +
  geom_point(data = pico, colour = HOUSE_PRIMARY, size = 2) +
  geom_text(
    data = ajustes,
    aes(label = interes),
    nudge_y = 6,
    size = 2.8,
    colour = "grey30"
  ) +
  annotate(
    "text",
    x = pico$fecha - 3,
    y = pico$interes + 3,
    label = "28 de diciembre: 100",
    hjust = 1,
    size = 3,
    fontface = "bold",
    colour = HOUSE_PRIMARY
  ) +
  scale_x_date(
    breaks = as.Date(c("2026-10-01", "2026-11-01", "2026-12-01")),
    labels = c("Oct. 2026", "Nov.", "Dic."),
    expand = expansion(mult = c(0.02, 0.04))
  ) +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25), expand = expansion(0)) +
  labs(
    title = wrap_title_house(
      "Las búsquedas de gasolina en Google se triplicaron en tres días"
    ),
    subtitle = wrap_subtitle_house(
      paste(
        "Interés diario de búsqueda de «gasolina», Ecuador, octubre a",
        "diciembre de 2026 (máximo = 100)"
      )
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: Google Trends, búsquedas web en Ecuador, hasta el 29 de",
        "diciembre de 2026, consultadas el 30 de diciembre.",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de",
        "Laboratorio LIDE.",
        "Nota: el índice mide el peso relativo de la búsqueda, no el número",
        "de búsquedas ni la falta de gasolina. Los puntos grises marcan el",
        "día 12, cuando cambian los precios. La Refinería Esmeraldas paró",
        "el 25 de diciembre; del 25 al 28 el índice pasó de 30 a 100."
      )
    ),
    x = NULL,
    y = NULL
  ) +
  theme_quantificador() +
  theme(
    plot.title = element_text(lineheight = 1.05, margin = margin(b = 7)),
    plot.subtitle = element_text(margin = margin(b = 10))
  )

p_final <- house_apply_logo(p_base, "portrait")

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(
  filename = out_path,
  plot = p_final,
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
    title = stringr::str_wrap(p_base$labels$title, 70),
    subtitle = stringr::str_wrap(p_base$labels$subtitle, 105),
    caption = stringr::str_wrap(p_base$labels$caption, 138)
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
