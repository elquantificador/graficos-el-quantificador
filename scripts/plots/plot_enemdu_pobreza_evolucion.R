# ============================================================
# plot_enemdu_pobreza_evolucion.R
# Grafica la pobreza por ingresos de cada diciembre desde 2007 y la de
# junio de 2026, con su margen de error.
# Requiere: data/processed/enemdu_pobreza_evolucion.rds
# Guarda:   outputs/figures/draft_evolucion-pobreza-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_enemdu_pobreza_evolucion.R
#   Rscript scripts/plots/plot_enemdu_pobreza_evolucion.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "lubridate", "ragg"))

data_path <- "data/processed/enemdu_pobreza_evolucion.rds"
out_path <- "outputs/figures/draft_evolucion-pobreza-ecuador.png"
spec <- house_spec("portrait")

pobreza <- readRDS(data_path)$data

# Cinco puntos llevan su cifra: el inicio, el fin de la caída, la
# pandemia y los dos últimos datos. La etiqueta de 2014 y la de 2025 van
# debajo de la línea para no cruzarla.

etiquetas <- pobreza |>
  filter(anio %in% c(2007, 2014, 2020, 2025, 2026)) |>
  mutate(
    cifra = paste0(format(round(pobreza, 1), decimal.mark = ","), " %"),
    texto = case_when(
      anio == 2026 ~ paste0("Jun. 2026\n", cifra),
      .default = paste0("Dic. ", anio, "\n", cifra)
    ),
    x = case_when(
      anio == 2007 ~ fecha %m+% months(3),
      anio == 2025 ~ fecha %m-% months(8),
      anio == 2026 ~ fecha %m+% months(4),
      .default = fecha
    ),
    y = case_when(
      anio == 2007 ~ 41.2,
      anio == 2014 ~ 17.6,
      anio == 2020 ~ 39.2,
      anio == 2025 ~ 13.6,
      anio == 2026 ~ pobreza
    ),
    hjust = if_else(anio %in% c(2007, 2026), 0, 0.5)
  )

title_txt <- wrap_title_house(
  paste(
    "La pobreza bajó 14 puntos de 2007 a 2014 y hoy está en ese mismo",
    "nivel"
  )
)
subtitle_txt <- wrap_subtitle_house(
  paste(
    "Porcentaje de la población en pobreza por ingresos, Ecuador,",
    "diciembre de 2007 a 2025 y junio de 2026"
  )
)
caption_txt <- wrap_caption_house(
  paste(
    "Fuente: INEC, Encuesta Nacional de Empleo, Desempleo y Subempleo",
    "(ENEMDU), tabulados de pobreza de junio de 2026.",
    "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de",
    "Laboratorio LIDE.",
    "Nota: es pobre por ingresos quien vive en un hogar con menos de",
    "$92,82 al mes por persona (línea de junio de 2026). La franja es el",
    "intervalo de confianza al 95 % que publica el INEC. El INEC recalculó",
    "la cifra de 2020 por cambios en la muestra."
  )
)

p_base <- ggplot(pobreza, aes(x = fecha, y = pobreza)) +
  geom_ribbon(
    aes(ymin = inferior, ymax = superior),
    fill = HOUSE_SEQUENTIAL[2],
    alpha = 0.6
  ) +
  geom_line(colour = HOUSE_PRIMARY, linewidth = 0.9) +
  geom_point(
    data = etiquetas,
    colour = HOUSE_PRIMARY,
    size = 1.9
  ) +
  geom_text(
    data = etiquetas,
    aes(x = x, y = y, label = texto, hjust = hjust),
    colour = HOUSE_PRIMARY,
    fontface = "bold",
    lineheight = 0.95,
    size = 3
  ) +
  annotate(
    "text",
    x = ymd("2016-06-01"),
    y = 28.4,
    label = "Margen de error",
    colour = "grey45",
    size = 3
  ) +
  annotate(
    "segment",
    x = ymd("2016-12-01"),
    xend = ymd("2017-12-01"),
    y = 27.4,
    yend = 22.4,
    colour = "grey60",
    linewidth = 0.3
  ) +
  scale_x_date(
    breaks = ymd(paste0(seq(2008, 2024, by = 4), "-12-01")),
    date_labels = "%Y",
    expand = expansion(mult = c(0.02, 0.09))
  ) +
  scale_y_continuous(
    labels = label_number_intl(accuracy = 1),
    limits = c(0, 43),
    breaks = seq(0, 40, by = 10),
    expand = expansion(mult = c(0, 0.02))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = title_txt,
    subtitle = subtitle_txt,
    x = NULL,
    y = "Población en pobreza (%)",
    caption = caption_txt
  ) +
  theme_quantificador() +
  theme(plot.subtitle = element_text(margin = margin(b = 8)))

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
