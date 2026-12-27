# ============================================================
# plot_67_b_sectores_crecimiento_empleo.R
# Peso de cada sector en el crecimiento del PIB y en el empleo adecuado, tercer
# trimestre de 2026.
# Requiere: data/processed/pib_empleo_trimestral.rds
# Guarda:   outputs/figures/67_b_sectores-crecimiento-empleo-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_enemdu_pib_empleo.R
#   Rscript scripts/plots/plot_67_b_sectores_crecimiento_empleo.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "stringr", "tidyr"))

out_path <- "outputs/figures/67_b_sectores-crecimiento-empleo-ecuador.png"
spec <- house_spec("portrait")

color_crecimiento <- HOUSE_CATEGORICAL[1]
color_empleo <- HOUSE_CATEGORICAL[2]

# Los sectores van ordenados por la distancia entre su peso en el crecimiento y
# su peso en el empleo adecuado. Otros servicios cierra la lista.

sectores <- readRDS("data/processed/pib_empleo_trimestral.rds")$sectores |>
  filter(!is.na(peso_adecuado)) |>
  mutate(
    brecha = peso_crecimiento - peso_adecuado,
    orden = if_else(sector == "Otros servicios", -Inf, brecha),
    sector = reorder(sector, orden),
    empuja = brecha > 0
  )

# Cada panel lleva en su título lo que suman sus sectores.

sectores <- sectores |>
  mutate(
    panel = str_c(
      round(sum(peso_crecimiento)), "% del crecimiento,\n",
      round(sum(peso_adecuado)), "% del empleo adecuado"
    ),
    .by = empuja
  ) |>
  mutate(panel = reorder(panel, -empuja))

puntos <- sectores |>
  pivot_longer(
    c(peso_crecimiento, peso_adecuado),
    names_to = "medida",
    values_to = "peso"
  ) |>
  mutate(
    a_la_derecha = peso == max(peso),
    .by = sector
  ) |>
  mutate(
    etiqueta = format(round(peso, 1), nsmall = 1, decimal.mark = ",", trim = TRUE),
    x_etiqueta = peso + if_else(a_la_derecha, 1.3, -1.3),
    ajuste_h = if_else(a_la_derecha, 0, 1)
  )

p_base <- ggplot(sectores, aes(y = sector)) +
  geom_segment(
    aes(x = peso_adecuado, xend = peso_crecimiento),
    colour = HOUSE_CONTEXT,
    linewidth = 1.2
  ) +
  geom_point(data = puntos, aes(x = peso, colour = medida), size = 2.6) +
  geom_text(
    data = puntos,
    aes(x = x_etiqueta, label = etiqueta, colour = medida, hjust = ajuste_h),
    size = 2.6,
    fontface = "bold"
  ) +
  facet_wrap(vars(panel), ncol = 1, scales = "free_y") +
  scale_colour_manual(
    breaks = c("peso_crecimiento", "peso_adecuado"),
    values = c(peso_crecimiento = color_crecimiento, peso_adecuado = color_empleo),
    labels = c(
      peso_crecimiento = "Del crecimiento del PIB",
      peso_adecuado = "Del empleo adecuado"
    )
  ) +
  scale_x_continuous(
    labels = \(x) str_c(x, "%"),
    breaks = seq(0, 30, by = 10),
    limits = c(-4, 41)
  ) +
  labs(
    title = wrap_title_house(
      paste(
        "La economía creció donde hay pocos empleos adecuados"
      )
    ),
    subtitle = wrap_subtitle_house(
      paste(
        "Peso de cada sector en el crecimiento anual del PIB y en el empleo",
        "adecuado de Ecuador, tercer trimestre de 2026 (%)"
      )
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: Banco Central del Ecuador (BCE), Cuentas Nacionales Trimestrales;",
        "INEC (Ecuador), microdatos de la Encuesta Nacional de Empleo, Desempleo y",
        "Subempleo (ENEMDU), julio a septiembre de 2026.",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE.",
        "Nota: tiene empleo adecuado quien gana al menos el salario básico y trabaja 40",
        "horas o más, o menos sin querer",
        "trabajar más. Otros servicios incluye gobierno, enseñanza y salud. El 2,2% restante",
        "del crecimiento son otros elementos del PIB."
      )
    ),
    x = NULL,
    y = NULL,
    colour = NULL
  ) +
  theme_quantificador() +
  theme(
    plot.subtitle = element_text(margin = margin(b = 4)),
    legend.position = "top",
    legend.location = "plot",
    legend.justification = "left",
    legend.text = element_text(size = 7.5, colour = "grey20"),
    legend.key.size = unit(10, "pt"),
    legend.margin = margin(0, 0, 0, 0),
    strip.text = element_text(
      size = 8,
      face = "bold",
      hjust = 0,
      lineheight = 0.95,
      colour = "grey20"
    ),
    strip.background = element_blank(),
    panel.spacing = unit(8, "pt"),
    axis.line.y = element_blank(),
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
