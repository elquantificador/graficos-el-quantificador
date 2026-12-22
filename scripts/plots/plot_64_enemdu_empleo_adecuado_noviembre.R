# ============================================================
# plot_64_enemdu_empleo_adecuado_noviembre.R
# Grafica la tasa de empleo adecuado de cada mes de 2026 frente a la de
# 2021 a 2025, para ver que el salto de noviembre de 2026 no se parece al
# de ningún noviembre anterior.
# Requiere: data/processed/enemdu_empleo_adecuado_mensual.rds
# Guarda:   outputs/figures/64_empleo-adecuado-noviembre-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_enemdu_empleo_adecuado_mensual.R
#   Rscript scripts/plots/plot_64_enemdu_empleo_adecuado_noviembre.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ggrepel", "ragg"))

data_path <- "data/processed/enemdu_empleo_adecuado_mensual.rds"
out_path <- "outputs/figures/64_empleo-adecuado-noviembre-ecuador.png"
spec <- house_spec("portrait")

anio_actual <- 2026
meses_abreviados <- c(
  "ene", "feb", "mar", "abr", "may", "jun",
  "jul", "ago", "sep", "oct", "nov", "dic"
)

empleo_adecuado <- readRDS(data_path)$data

# 2026 va en el color principal y solo se rotula su último mes. Los años
# anteriores van en gris, con el año al final de su línea, en diciembre.

actual <- empleo_adecuado |>
  filter(anio == anio_actual) |>
  mutate(
    etiqueta = if_else(
      mes == max(mes),
      paste0(format(round(valor, 1), decimal.mark = ","), " %"),
      NA_character_
    )
  )

previos <- empleo_adecuado |>
  filter(anio < anio_actual)

etiquetas_previos <- previos |>
  filter(mes == 12)

title_txt <- wrap_title_house(
  paste(
    "En noviembre, el empleo adecuado saltó 6 puntos, más que en",
    "cualquier noviembre desde 2021"
  )
)
subtitle_txt <- wrap_subtitle_house(
  paste(
    "Tasa de empleo adecuado de cada mes, en porcentaje de la población",
    "económicamente activa, Ecuador, enero de 2021 a noviembre de 2026"
  )
)
caption_txt <- wrap_caption_house(
  paste(
    "Fuente: INEC, Encuesta Nacional de Empleo, Desempleo y Subempleo",
    "(ENEMDU), tabulados de mercado laboral de noviembre de 2026.",
    "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de",
    "Laboratorio LIDE.",
    "Nota: la ENEMDU es mensual desde enero de 2021. De octubre a",
    "noviembre, el empleo adecuado cambió entre −1,6 y +1,8 puntos de",
    "2021 a 2025, y +6,1 puntos en 2026, un salto estadísticamente",
    "significativo al 95 %."
  )
)

p_base <- ggplot(mapping = aes(x = mes, y = valor)) +

  # El área gris marca octubre y noviembre, los meses del salto.
  annotate(
    "rect",
    xmin = 9.5,
    xmax = 11.5,
    ymin = -Inf,
    ymax = Inf,
    fill = "grey93"
  ) +
  geom_line(
    data = previos,
    aes(group = anio),
    colour = HOUSE_CONTEXT,
    linewidth = 0.55,
    linetype = "dashed"
  ) +
  geom_text_repel(
    data = etiquetas_previos,
    aes(label = anio),
    colour = "grey45",
    size = 2.6,
    direction = "y",
    hjust = 0,
    nudge_x = 0.3,
    segment.colour = NA,
    min.segment.length = Inf
  ) +
  geom_line(data = actual, colour = HOUSE_PRIMARY, linewidth = 1) +
  geom_point(data = actual, colour = HOUSE_PRIMARY, size = 1.8) +
  geom_text(
    data = actual,
    aes(label = etiqueta),
    colour = HOUSE_PRIMARY,
    fontface = "bold",
    size = 3,
    vjust = -0.9,
    na.rm = TRUE
  ) +
  annotate(
    "text",
    x = 1,
    y = 41.6,
    label = "2026",
    colour = HOUSE_PRIMARY,
    fontface = "bold",
    size = 3,
    hjust = 0
  ) +
  scale_x_continuous(
    breaks = 1:12,
    labels = meses_abreviados,
    expand = expansion(add = c(0.3, 1.1))
  ) +
  scale_y_continuous(
    labels = label_number_intl(accuracy = 1),
    limits = c(29.5, 43),
    breaks = seq(30, 42, by = 2)
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = title_txt,
    subtitle = subtitle_txt,
    x = NULL,
    y = "Tasa de empleo adecuado (%)",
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
