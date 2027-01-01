# ============================================================
# plot_72_petroecuador_refineria_diesel.R
# Compara la parte del diésel nacional que produjo cada refinería, con la
# Refinería Esmeraldas resaltada.
# Requiere: data/raw/petroecuador/produccion_diesel_ene_nov_2026.csv
# Guarda:   outputs/figures/72_refineria-mitad-diesel-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_72_petroecuador_refineria_diesel.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "readr", "stringr"))

data_path <- "data/raw/petroecuador/produccion_diesel_ene_nov_2026.csv"
out_path <- "outputs/figures/72_refineria-mitad-diesel-ecuador.png"
spec <- house_spec("portrait")

# El título dice "salió" y no menciona la parada en la imagen, para que siga
# siendo correcto si la refinería reinicia antes de publicar.

produccion <- read_csv(data_path, show_col_types = FALSE) |>
  mutate(
    nombre = reorder(
      str_replace(ambito, "Refinería ", "Refinería\n"),
      parte_produccion_nacional
    ),
    es_esmeraldas = ambito == "Refinería Esmeraldas",
    color = if_else(es_esmeraldas, HOUSE_PRIMARY, HOUSE_CONTEXT),
    color_texto = if_else(es_esmeraldas, HOUSE_PRIMARY, "grey30"),
    etiqueta = percent_intl(parte_produccion_nacional, accuracy = 1)
  )

esmeraldas <- filter(produccion, es_esmeraldas)

p_base <- ggplot(produccion, aes(x = parte_produccion_nacional, y = nombre)) +
  geom_col(aes(fill = color), width = 0.62) +
  geom_text(
    aes(label = etiqueta, colour = color_texto),
    hjust = -0.15,
    size = 3,
    fontface = "bold"
  ) +
  geom_text(
    data = esmeraldas,
    aes(
      x = 0.005,
      label = str_c(
        label_number_intl(accuracy = 0.01)(millones_galones_diarios),
        " millones de galones diarios"
      )
    ),
    nudge_y = -0.31,
    hjust = 0,
    vjust = 1.6,
    size = 2.6,
    colour = HOUSE_PRIMARY
  ) +
  scale_fill_identity() +
  scale_colour_identity() +
  scale_x_continuous(
    labels = label_percent_intl(accuracy = 1),
    limits = c(0, 0.62),
    breaks = seq(0, 0.6, by = 0.2),
    expand = expansion(0)
  ) +
  labs(
    title = wrap_title_house(
      paste(
        "El diésel también: más de la mitad del nacional salió de",
        "Esmeraldas"
      )
    ),
    subtitle = wrap_subtitle_house(
      paste(
        "Porcentaje de la producción nacional de diésel por refinería,",
        "Ecuador, enero a noviembre de 2026"
      )
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: EP Petroecuador, Informe Estadístico Mensual, enero a",
        "noviembre de 2026 (cifras provisionales).",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de",
        "Laboratorio LIDE.",
        "Nota: los porcentajes son sobre el diésel producido en el país, sin",
        "contar el importado, que es cerca del 81% de la oferta total.",
        "La Refinería Esmeraldas paró el 25 de diciembre por las",
        "inundaciones; las cifras son anteriores a la parada."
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
