# ============================================================
# plot_68_a_petroecuador_refineria_gasolina.R
# Compara la gasolina que produce cada refinería y la que se mezcla en
# terminales, con la Refinería Esmeraldas resaltada.
# Requiere: data/processed/petroecuador_produccion_gasolina.rds
# Guarda:   outputs/figures/68_a_refineria-tercio-gasolina-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_petroecuador_produccion_gasolina.R
#   Rscript scripts/plots/plot_68_a_petroecuador_refineria_gasolina.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "stringr"))

out_path <- "outputs/figures/68_a_refineria-tercio-gasolina-ecuador.png"
spec <- house_spec("portrait")

produccion <- readRDS("data/processed/petroecuador_produccion_gasolina.rds") |>
  filter(ambito != "Ecuador") |>
  mutate(
    millones = galones_diarios / 1e6,
    nombre = reorder(
      str_replace(ambito, "Refinería |Mezclas en ", \(x) str_c(str_trim(x), "\n")),
      millones
    ),
    es_esmeraldas = ambito == "Refinería Esmeraldas",
    color = if_else(es_esmeraldas, HOUSE_PRIMARY, HOUSE_CONTEXT),
    color_texto = if_else(es_esmeraldas, HOUSE_PRIMARY, "grey30"),
    etiqueta = str_c(
      label_number_intl(accuracy = 0.01)(millones),
      " (", percent_intl(parte, accuracy = 1), ")"
    )
  )

p_base <- ggplot(produccion, aes(x = millones, y = nombre)) +
  geom_col(aes(fill = color), width = 0.62) +
  geom_text(
    aes(label = etiqueta, colour = color_texto),
    hjust = -0.08,
    size = 3,
    fontface = "bold"
  ) +
  geom_text(
    data = filter(produccion, es_esmeraldas),
    aes(x = 0.03, label = "Parada desde el 25 de diciembre"),
    nudge_y = -0.31,
    hjust = 0,
    vjust = 1.6,
    size = 2.6,
    colour = HOUSE_PRIMARY
  ) +
  scale_fill_identity() +
  scale_colour_identity() +
  scale_x_continuous(
    labels = label_number_intl(accuracy = 0.1),
    limits = c(0, 2.85),
    breaks = seq(0, 2, by = 0.5),
    expand = expansion(0)
  ) +
  labs(
    title = wrap_title_house(
      paste(
        "El Niño deja a Ecuador sin la refinería que produce un tercio",
        "de su gasolina"
      ),
      width = 40
    ),
    subtitle = wrap_subtitle_house(
      paste(
        "Producción de gasolina por lugar de elaboración, en millones de",
        "galones diarios, Ecuador, enero a noviembre de 2026"
      )
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: EP Petroecuador, Informe Estadístico Mensual, enero a",
        "noviembre de 2026 (cifras provisionales).",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de",
        "Laboratorio LIDE.",
        "Nota: gasolinas Súper, Extra y Ecopaís. La Refinería Esmeraldas",
        "suspendió sus operaciones el 25 de diciembre por las inundaciones.",
        "Las cifras muestran lo que producía antes, no la gasolina que falta",
        "hoy. Las mezclas en terminales usan en parte nafta importada.",
        "Incluyen toda la Súper."
      )
    ),
    x = NULL,
    y = NULL
  ) +
  theme_quantificador() +
  theme(
    plot.title = element_text(lineheight = 1.05, margin = margin(b = 7)),
    plot.subtitle = element_text(margin = margin(b = 10)),
    axis.ticks.y = element_blank()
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
