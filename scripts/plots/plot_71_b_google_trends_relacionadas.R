# ============================================================
# plot_71_b_google_trends_relacionadas.R
# Grafica las consultas sobre gasolina que más subieron en Ecuador.
# Requiere: data/processed/google_trends_relacionadas.rds
# Guarda:   outputs/figures/71_b_consultas-gasolina-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_google_trends_relacionadas.R
#   Rscript scripts/plots/plot_71_b_google_trends_relacionadas.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg"))

out_path <- "outputs/figures/71_b_consultas-gasolina-ecuador.png"
horizontal_path <- "outputs/figures/71_b_consultas-gasolina-ecuador_h.png"
spec <- house_spec("portrait")

subidas <- readRDS("data/processed/google_trends_relacionadas.rds") |>
  mutate(
    orden = if_else(nueva, Inf, aumento),
    consulta_orden = reorder(consulta, orden),
    # Las consultas sin porcentaje llevan una barra cortada, fuera de escala.

    largo = coalesce(aumento, 850),
    etiqueta = if_else(
      nueva,
      "Más de 5.000%",
      paste0("+", label_number_intl()(aumento), "%")
    )
  )

p_base <- ggplot(subidas, aes(largo, consulta_orden)) +
  geom_col(fill = HOUSE_PRIMARY, width = 0.65) +
  geom_text(
    data = \(d) filter(d, !nueva),
    aes(label = etiqueta),
    hjust = 0,
    nudge_x = 10,
    size = 2.7,
    colour = "grey20"
  ) +
  geom_text(
    data = \(d) filter(d, nueva),
    aes(x = 15, label = etiqueta),
    hjust = 0,
    size = 2.7,
    fontface = "bold",
    colour = "white"
  ) +
  geom_segment(
    data = \(d) filter(d, nueva) |> tidyr::crossing(corte = c(690, 735)),
    aes(
      x = corte,
      xend = corte + 35,
      y = as.numeric(consulta_orden) - 0.42,
      yend = as.numeric(consulta_orden) + 0.42
    ),
    colour = "white",
    linewidth = 1
  ) +
  scale_x_continuous(limits = c(0, 930), expand = expansion(0)) +
  labs(
    title = wrap_title_house("El Ecuador se pregunta dónde hay gasolina y por qué ya no hay"),
    subtitle = wrap_subtitle_house(
      paste(
        "Aumento de las consultas relacionadas con «gasolina», Ecuador,",
        "últimos siete días frente a los siete anteriores"
      )
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: Google Trends, consultas relacionadas en aumento,",
        "consultadas el 30 de diciembre de 2026.",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de",
        "Laboratorio LIDE.",
        "Nota: las consultas aparecen como las escribió la gente. «Más de",
        "5.000%» son consultas que Google marca como de aumento puntual. Los",
        "porcentajes no dicen cuántas búsquedas hubo. Las barras cortadas",
        "no están a escala."
      )
    ),
    x = NULL,
    y = NULL
  ) +
  theme_quantificador() +
  theme(
    plot.title = element_text(lineheight = 1.05, margin = margin(b = 7)),
    plot.subtitle = element_text(margin = margin(b = 10)),
    axis.text.y = element_text(size = 7.5),
    axis.text.x = element_blank(),
    axis.ticks = element_blank(),
    axis.line.x = element_blank()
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
