# ============================================================
# plot_59_iess_deficit_actuarial.R
# Déficit actuarial del Seguro IVM del IESS por escenario frente
# al PIB de 2025, escenarios sin reforma, barras verticales.
# Requiere: data/processed/iess_deficit_actuarial.rds
# Guarda:   outputs/figures/59_deficit-actuarial-iess-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_59_iess_deficit_actuarial.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "scales"))

data_path <- "data/processed/iess_deficit_actuarial.rds"
out_path <- "outputs/figures/59_deficit-actuarial-iess-ecuador.png"

if (!file.exists(data_path)) {
  message("No existe ", data_path, ". Ejecutando limpieza previa...")
  source("scripts/data-cleaning/clean_iess_deficit_actuarial.R")
}

color_punto <- "#A8363D"

datos <- readRDS(data_path)
pib <- datos$deficit_mm[datos$escenario == "PIB 2025"]

plot_df <- datos |>
  dplyr::filter(grupo == "Sin reforma") |>
  dplyr::mutate(
    escenario = droplevels(escenario),
    valor_txt = scales::number(deficit_mm, accuracy = 0.1, decimal.mark = ","),
    eje_txt = paste0(escenario, "\n(", reserva_hasta, ")")
  )

title_raw <- "Sin reformas, el déficit actuarial del IESS superaría el tamaño de toda la economía ecuatoriana"
# Saltos manuales pedidos por Daniel: "IESS" va en la primera línea
title_txt <- "Sin reformas, el déficit actuarial del IESS\nsuperaría el tamaño de toda la economía\necuatoriana"
subtitle_raw <- "Déficit actuarial por escenario, 2025-2064, miles de millones de USD. Entre paréntesis, fin de las reservas"
caption_raw <- paste(
  "Fuente: IESS, Valuación actuarial del Seguro IVM con corte a 2024 (2026); BCE.",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador.",
  "Nota: valor presente a 40 años. Pesimista: el Estado no aporta; base: aporta en parte;",
  "legal: paga su 40% y su deuda; optimista: además, usa todo el patrimonio como reserva."
)

p_base <- ggplot2::ggplot(plot_df, ggplot2::aes(x = escenario, y = deficit_mm)) +
  ggplot2::geom_col(fill = color_punto, width = 0.68) +
  ggplot2::geom_text(
    ggplot2::aes(label = valor_txt),
    vjust = -0.5, size = 3.3, fontface = "bold", colour = "grey20"
  ) +
  ggplot2::geom_hline(yintercept = pib, linetype = "dashed", colour = "grey30", linewidth = 0.4) +
  ggplot2::annotate(
    "text", x = 4.45, y = pib, label = "PIB de 2025: 130,3",
    hjust = 1, vjust = -0.6, size = 2.6, colour = "grey30"
  ) +
  ggplot2::scale_x_discrete(labels = setNames(plot_df$eje_txt, plot_df$escenario)) +
  ggplot2::scale_y_continuous(
    limits = c(0, 275),
    breaks = seq(0, 250, by = 50),
    labels = label_number_intl(accuracy = 1),
    expand = ggplot2::expansion(mult = c(0, 0))
  ) +
  ggplot2::coord_cartesian(clip = "off") +
  ggplot2::labs(
    title = title_txt,
    subtitle = wrap_subtitle_house(subtitle_raw),
    x = NULL,
    y = NULL,
    caption = wrap_caption_house(caption_raw)
  ) +
  theme_quantificador() +
  ggplot2::theme(
    axis.ticks.x = ggplot2::element_blank(),
    axis.text.x = ggplot2::element_text(lineheight = 0.95)
  )

spec <- house_spec("portrait")
p_final <- add_logo(p_base, y = 0.135)

dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
ggplot2::ggsave(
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
