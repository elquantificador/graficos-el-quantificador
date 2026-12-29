# ============================================================
# plot_68_a_noaa_el_nino_comparado.R
# Compara cuánto se calentó el mar frente a Ecuador en El Niño de 2026
# y en los episodios anteriores.
# Requiere: data/processed/noaa_nino12_semanal.rds
# Guarda:   outputs/figures/68_a_el-nino-2026-comparado-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_noaa_nino12_semanal.R
#   Rscript scripts/plots/plot_68_a_noaa_el_nino_comparado.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "stringr"))

out_path <- "outputs/figures/68_a_el-nino-2026-comparado-ecuador.png"
spec <- house_spec("portrait")

colores <- c(
  "2026" = HOUSE_CATEGORICAL[1],
  "1997-98" = HOUSE_CATEGORICAL[2],
  "1982-83" = HOUSE_CATEGORICAL[3],
  "2015-16" = HOUSE_CONTEXT,
  "2023-24" = HOUSE_CONTEXT
)

series <- readRDS("data/processed/noaa_nino12_semanal.rds")$por_episodio |>
  mutate(episodio = factor(episodio, levels = rev(names(colores))))

# Lugar de cada etiqueta, en un espacio libre junto a su línea.

posiciones <- tibble(
  episodio = factor(c("2026", "1997-98", "1982-83"), levels(series$episodio)),
  x_etiqueta = c(12, 12.3, 16.5),
  y_etiqueta = c(6.3, 3.95, 5.1)
)

maximos <- series |>
  slice_max(anomalia, n = 1, with_ties = FALSE, by = episodio) |>
  mutate(
    etiqueta = str_c(
      episodio, "\n+", label_number_intl(accuracy = 0.1)(anomalia), " °C"
    )
  ) |>
  inner_join(posiciones, by = join_by(episodio))

p_base <- ggplot(series, aes(x = mes, y = anomalia, colour = episodio)) +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_line(aes(linewidth = episodio == "2026")) +
  geom_point(data = maximos, size = 1.6) +
  geom_text(
    data = maximos,
    aes(x = x_etiqueta, y = y_etiqueta, label = etiqueta),
    hjust = 0,
    size = 3,
    lineheight = 0.95,
    fontface = "bold"
  ) +
  annotate(
    "text",
    x = 19.8, y = -1.75, label = "En gris: 2015-16 y 2023-24",
    hjust = 1, size = 2.6, colour = "grey30"
  ) +
  scale_colour_manual(values = colores, guide = "none") +
  scale_linewidth_manual(values = c(`FALSE` = 0.55, `TRUE` = 1.2), guide = "none") +
  scale_x_continuous(
    breaks = c(0, 4, 8, 12, 16),
    labels = c("Ene\naño 1", "May", "Sep", "Ene\naño 2", "May"),
    limits = c(0, 20),
    expand = expansion(0)
  ) +
  scale_y_continuous(
    breaks = seq(-2, 6, by = 2),
    limits = c(-2, 7),
    labels = \(x) if_else(x > 0, str_c("+", x), as.character(x)),
    expand = expansion(0)
  ) +
  labs(
    title = wrap_title_house(
      paste(
        "El Niño de 2026 es el que más ha calentado el mar frente a Ecuador",
        "en más de 40 años"
      )
    ),
    subtitle = wrap_subtitle_house(
      paste(
        "Grados centígrados sobre lo normal en la superficie del mar frente a",
        "Ecuador y el norte de Perú, por semana y episodio de El Niño"
      )
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: Administración Nacional Oceánica y Atmosférica de Estados",
        "Unidos (NOAA), temperatura semanal del mar en la región Niño 1+2,",
        "del 2 de septiembre de 1981 al 16 de diciembre de 2026.",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de",
        "Laboratorio LIDE.",
        "Nota: lo normal es el promedio de 1991 a 2020 para cada época del",
        "año. El año 1 es el del inicio de cada episodio. Los puntos marcan el",
        "máximo de cada uno. El gráfico mide el calor del mar, no los daños."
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
