# ============================================================
# plot_67_a_efecto_base_pib.R
# Crecimiento interanual del PIB por trimestre, 2024 a 2026. La última barra
# separa el efecto base del petróleo del resto del crecimiento.
# Requiere: data/processed/pib_empleo_trimestral.rds
# Guarda:   outputs/figures/67_a_efecto-base-pib-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_enemdu_pib_empleo.R
#   Rscript scripts/plots/plot_67_a_efecto_base_pib.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "stringr"))

out_path <- "outputs/figures/67_a_efecto-base-pib-ecuador.png"
spec <- house_spec("portrait")

color_base <- HOUSE_CATEGORICAL[2]

datos <- readRDS("data/processed/pib_empleo_trimestral.rds")

crecimiento <- datos$serie |>
  filter(anio >= 2024) |>
  mutate(
    etiqueta = format(round(crecimiento, 1), nsmall = 1, decimal.mark = ",", trim = TRUE) |>
      str_replace("-", "\u2212"),
    y_etiqueta = crecimiento + if_else(crecimiento >= 0, 0.3, -0.3)
  )

anteriores <- filter(crecimiento, trimestre != "2026.III")

# La última barra se apila: abajo, el crecimiento sin el efecto base; arriba,
# los puntos que pone el efecto base.

actual <- datos$efecto_base |>
  mutate(x = 2026.5)

p_base <- ggplot(anteriores, aes(x = x, y = crecimiento)) +
  geom_col(fill = HOUSE_CONTEXT, width = 0.2) +
  geom_rect(
    data = actual,
    aes(
      xmin = x - 0.1, xmax = x + 0.1,
      ymin = 0, ymax = crecimiento_sin_base
    ),
    fill = HOUSE_PRIMARY,
    inherit.aes = FALSE
  ) +
  geom_rect(
    data = actual,
    aes(
      xmin = x - 0.1, xmax = x + 0.1,
      ymin = crecimiento_sin_base, ymax = crecimiento
    ),
    fill = color_base,
    inherit.aes = FALSE
  ) +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_text(
    aes(y = y_etiqueta, label = etiqueta),
    size = 2.6,
    colour = "grey30"
  ) +
  annotate(
    "text",
    x = 2026.5,
    y = 5.75,
    label = "5,3%",
    size = 3.8,
    fontface = "bold",
    colour = "grey20"
  ) +
  annotate(
    "text",
    x = 2026.64,
    y = c(4.35, 1.8),
    label = c("1,5 de\nefecto\nbase", "3,7 sin\nefecto\nbase"),
    hjust = 0,
    size = 2.8,
    lineheight = 0.95,
    fontface = "bold",
    colour = c(color_base, HOUSE_PRIMARY)
  ) +
  annotate(
    "text",
    x = 2025.42,
    y = 6.9,
    label = "Julio de 2025:\nparan los dos oleoductos",
    size = 2.8,
    lineheight = 0.95,
    colour = "grey20"
  ) +
  annotate(
    "segment",
    x = 2025.5,
    xend = 2025.5,
    y = 6.3,
    yend = 3.65,
    colour = "grey40",
    linewidth = 0.3
  ) +
  scale_x_continuous(
    breaks = 2024:2026 + c(0.375, 0.375, 0.25),
    labels = 2024:2026,
    limits = c(2023.88, 2027.05),
    expand = expansion(add = 0)
  ) +
  scale_y_continuous(
    labels = \(x) str_c(str_replace(x, "-", "\u2212"), "%"),
    breaks = seq(-4, 6, by = 2),
    limits = c(-5, 7.6)
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = wrap_title_house(
      paste(
        "La economía creció 5,3% impulsada por un efecto base del petróleo:",
        "sin él habría crecido 3,7%"
      )
    ),
    subtitle = wrap_subtitle_house(
      paste(
        "Crecimiento del producto interno bruto (PIB) real de Ecuador frente al",
        "mismo trimestre del año anterior, 2024 a 2026"
      )
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: Banco Central del Ecuador (BCE), Cuentas Nacionales Trimestrales,",
        "tercer trimestre de 2026.",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE.",
        "Nota: serie ajustada de estacionalidad. El efecto base surge de comparar 2026",
        "con un trimestre en que el petróleo cayó 22,6%. El 3,7% supone que entonces el",
        "petróleo estuvo en el promedio de los trimestres vecinos. Las partes no suman 5,3 por",
        "el redondeo."
      )
    ),
    x = NULL,
    y = NULL
  ) +
  theme_quantificador() +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    axis.line.x = element_blank(),
    axis.ticks.x = element_blank()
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
