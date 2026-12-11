# ============================================================
# plot_63_jobs_experiencia_primer_empleo.R
# Grafica, por nivel del cargo, cuántas ofertas exigen experiencia y
# cuántas aceptan postulantes sin ella: una escalera de puntos.
# Requiere: outputs/tables/jobs_experiencia_resumen.csv
# Guarda:   outputs/figures/63_experiencia-primer-empleo-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_63_jobs_experiencia_primer_empleo.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "readr", "scales", "tidyr"))

data_path <- "outputs/tables/jobs_experiencia_resumen.csv"
out_path <- "outputs/figures/63_experiencia-primer-empleo-ecuador.png"
spec <- house_spec("portrait")

# Los niveles van de abajo hacia arriba, como los peldaños de una escalera.
# El resumen lo genera code/analysis/03_headline_experiencia.R del repo
# experiencia-exigida-ofertas; "Semi senior" incluye "Senior o semi senior".
level_labels <- c(
  "Pasantes y practicantes (por título)" = "Pasante o practicante",
  "Junior (nivel del portal)" = "Junior",
  "Semi senior" = "Semi senior",
  "Senior" = "Senior",
  "Jefatura o gerencia" = "Jefatura o gerencia"
)

measure_colours <- c(
  "Exige experiencia" = HOUSE_PRIMARY,
  "Acepta sin experiencia" = HOUSE_CATEGORICAL[2]
)

summary_table <- readr::read_csv(data_path, show_col_types = FALSE)

all_offers_share <- summary_table |>
  filter(group == "Todas las ofertas") |>
  pull(share_exigen)

levels_data <- summary_table |>
  filter(group %in% names(level_labels)) |>
  mutate(
    level = factor(level_labels[group], levels = level_labels),
    acepta_label = if_else(
      share_acepta_sin < 0.01,
      "<1%",
      percent_intl(share_acepta_sin, accuracy = 1)
    )
  )

# Una fila por nivel y medida, para dibujar los dos puntos de cada peldaño.
points_data <- levels_data |>
  select(
    level,
    `Exige experiencia` = share_exigen,
    `Acepta sin experiencia` = share_acepta_sin
  ) |>
  pivot_longer(-level, names_to = "measure", values_to = "share") |>
  mutate(measure = factor(measure, levels = names(measure_colours)))

title_txt <- wrap_title_house(
  "Un puesto junior pide experiencia casi tanto como uno senior"
)
subtitle_txt <- wrap_subtitle_house(
  paste(
    "Porcentaje de ofertas que exigen experiencia y que aceptan postulantes",
    "sin experiencia, por nivel del cargo, Ecuador, 10 de diciembre de 2026"
  )
)
caption_txt <- wrap_caption_house(
  paste(
    "Fuente: Multitrabajos, Computrabajo y Mipleo, mediante web scraping de",
    "7.256 ofertas de todas las ocupaciones; Computrabajo es una muestra de",
    "105 ocupaciones.",
    "Elaboración: Daniel Sánchez para El Quantificador de Laboratorio LIDE.",
    "Nota: exige experiencia incluye las ofertas que piden años y las que la",
    "piden sin decir cuántos; el resto de las ofertas no menciona la",
    "experiencia. El nivel es el que declara el portal, salvo pasante o",
    "practicante, que se identifica por el título y puede coincidir con",
    "junior. Ofertas por nivel: pasante o practicante, 200; junior, 1.248;",
    "semi senior, 2.101; senior, 698; jefatura o gerencia, 1.030."
  )
)

p_base <- ggplot(levels_data, aes(y = level)) +
  geom_vline(
    xintercept = all_offers_share,
    linetype = "dashed",
    colour = "grey60",
    linewidth = 0.3
  ) +
  annotate(
    "text",
    x = all_offers_share,
    y = 5.55,
    label = paste0(
      "Todas las ofertas: ",
      percent_intl(all_offers_share, accuracy = 1)
    ),
    hjust = 1.04,
    size = 3,
    colour = "grey30"
  ) +

  # La línea entre los dos puntos mide la distancia entre la puerta que se
  # cierra (exige) y la que queda abierta (acepta sin experiencia).
  geom_segment(
    aes(x = share_acepta_sin, xend = share_exigen),
    colour = HOUSE_CONTEXT,
    linewidth = 1.6
  ) +
  geom_point(
    data = points_data,
    aes(x = share, colour = measure),
    size = 3.4
  ) +
  # El fondo blanco evita que la línea de todas las ofertas cruce la cifra.
  geom_label(
    aes(x = share_exigen, label = percent_intl(share_exigen, accuracy = 1)),
    hjust = -0.3,
    fill = "white",
    linewidth = 0,
    label.padding = unit(0.08, "lines"),
    size = 3,
    fontface = "bold",
    colour = HOUSE_PRIMARY
  ) +
  geom_text(
    aes(x = share_acepta_sin, label = acepta_label),
    hjust = 0,
    nudge_x = 0.015,
    vjust = -0.9,
    size = 3,
    fontface = "bold",
    colour = HOUSE_CATEGORICAL[2]
  ) +
  scale_colour_manual(values = measure_colours) +
  scale_x_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.25),
    labels = label_percent_intl(accuracy = 1),
    expand = expansion(mult = c(0.02, 0.04))
  ) +
  scale_y_discrete(expand = expansion(add = c(0.6, 0.9))) +
  labs(
    title = title_txt,
    subtitle = subtitle_txt,
    x = "Porcentaje de las ofertas de cada nivel",
    y = NULL,
    colour = NULL,
    caption = caption_txt
  ) +
  theme_quantificador() +
  theme(
    plot.title = element_text(lineheight = 1.05),
    plot.subtitle = element_text(margin = margin(b = 8)),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.3),
    legend.position = "bottom",
    legend.text = element_text(size = 6.5, colour = "grey20"),
    legend.margin = margin(t = 2, b = 0),
    legend.location = "plot",
    legend.justification = "left"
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
