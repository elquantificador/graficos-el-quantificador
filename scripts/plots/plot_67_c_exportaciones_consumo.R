# ============================================================
# plot_67_c_exportaciones_consumo.R
# Crecimiento interanual de los componentes del gasto del PIB, tercer trimestre
# de 2026.
# Requiere: data/processed/pib_empleo_trimestral.rds
# Guarda:   outputs/figures/67_c_exportaciones-consumo-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_enemdu_pib_empleo.R
#   Rscript scripts/plots/plot_67_c_exportaciones_consumo.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "stringr"))

out_path <- "outputs/figures/67_c_exportaciones-consumo-ecuador.png"
spec <- house_spec("portrait")

nombres <- c(
  exportaciones = "Exportaciones",
  inversion = "Inversión",
  hogares = "Consumo de\nlos hogares",
  gobierno = "Consumo del\ngobierno"
)

demanda <- readRDS("data/processed/pib_empleo_trimestral.rds")$demanda |>
  filter(trimestre == "2026.III", componente %in% names(nombres)) |>
  mutate(
    nombre = reorder(nombres[componente], crecimiento),
    color = case_when(
      componente == "exportaciones" ~ "exportaciones",
      componente == "hogares" ~ "hogares",
      .default = "resto"
    ),
    etiqueta = str_c(
      format(round(crecimiento, 1), nsmall = 1, decimal.mark = ",", trim = TRUE),
      "%"
    )
  )

p_base <- ggplot(demanda, aes(x = crecimiento, y = nombre)) +
  geom_col(aes(fill = color), width = 0.6) +
  geom_text(
    aes(label = etiqueta, colour = color),
    hjust = -0.15,
    size = 3.6,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      exportaciones = HOUSE_PRIMARY,
      hogares = HOUSE_CATEGORICAL[2],
      resto = HOUSE_CONTEXT
    )
  ) +
  scale_colour_manual(
    values = c(
      exportaciones = HOUSE_PRIMARY,
      hogares = HOUSE_CATEGORICAL[2],
      resto = "grey30"
    )
  ) +
  scale_x_continuous(
    labels = \(x) str_c(x, "%"),
    breaks = seq(0, 20, by = 5),
    limits = c(0, 25),
    expand = expansion(mult = 0)
  ) +
  labs(
    title = wrap_title_house(
      "Las exportaciones crecieron 19,6%; el consumo de los hogares, solo 1,4%"
    ),
    subtitle = wrap_subtitle_house(
      paste(
        "Crecimiento real de los componentes del gasto del PIB de Ecuador, tercer",
        "trimestre de 2026 frente al mismo de 2025"
      )
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: Banco Central del Ecuador (BCE), Cuentas Nacionales Trimestrales,",
        "tercer trimestre de 2026.",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE.",
        "Nota: serie ajustada de estacionalidad. Las exportaciones se comparan con un",
        "trimestre bajo (\u22122,7% en 2025, por el petróleo) y los hogares con uno alto",
        "(5,7%). Las importaciones, que restan al PIB, crecieron 5,8%."
      )
    ),
    x = NULL,
    y = NULL
  ) +
  theme_quantificador() +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    axis.ticks.y = element_blank(),
    legend.position = "none"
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
