# ============================================================
# plot_63_a_bce_importaciones_colombia_productos.R
# Importaciones desde Colombia de 10 productos de consumo, febrero a mayo
# de 2025 y de 2026, mientras rigió la tasa de seguridad.
# Requiere: data/processed/bce_importaciones_colombia_productos.rds
# Guarda:   outputs/figures/63_a_importaciones-colombia-productos-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_importaciones_colombia_productos.R
#   Rscript scripts/plots/plot_63_a_bce_importaciones_colombia_productos.R
# ============================================================

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "stringr", "tidyr", "ragg"))

input_path <- "data/processed/bce_importaciones_colombia_productos.rds"
out_path <- "outputs/figures/63_a_importaciones-colombia-productos-ecuador.png"
color_antes <- "#7FB0CC"
color_tasa <- HOUSE_PRIMARY

# 1. Read inputs ----

importaciones <- readRDS(input_path)$productos

# 2. Prepare data ----

# From top to bottom, the largest fall in dollars first. Each product has
# two bars: February-May 2025 and February-May 2026.

orden_productos <- rev(importaciones$producto)

barras <- importaciones |>
  select(producto, fob_tasa_2025, fob_tasa_2026) |>
  pivot_longer(
    cols = c(fob_tasa_2025, fob_tasa_2026),
    names_to = "periodo",
    values_to = "millones_usd"
  ) |>
  mutate(
    periodo = factor(
      if_else(periodo == "fob_tasa_2025", "Feb-may 2025", "Feb-may 2026"),
      levels = c("Feb-may 2026", "Feb-may 2025")
    ),
    producto = factor(producto, levels = orden_productos)
  )

etiquetas <- importaciones |>
  mutate(
    producto = factor(producto, levels = orden_productos),
    x_etiqueta = pmax(fob_tasa_2025, fob_tasa_2026) + 0.3,
    etiqueta = if_else(
      abs(cambio_tasa) > 0.995,
      str_replace(sprintf("%.1f%%", cambio_tasa * 100), "\\.", ","),
      sprintf("%.0f%%", cambio_tasa * 100)
    )
  )

# Toallas sanitarias fell 99.7%: one decimal avoids showing -100%

title_raw <- paste(
  "Durante la tasa de seguridad, Ecuador casi dejó de comprarle azúcar",
  "y toallas sanitarias a Colombia"
)
subtitle_raw <- paste(
  "Importaciones desde Colombia de 10 productos de consumo,",
  "febrero a mayo de 2025 y de 2026, millones de USD FOB"
)
caption_raw <- paste(
  "Fuente: Banco Central del Ecuador (BCE), importaciones por país de origen y",
  "subpartida NANDINA, consulta del 6 de diciembre de 2026.",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE.",
  "Nota: los 10 productos de consumo con mayor caída en dólares que tienen un",
  "producto equivalente en el IPC. La etiqueta es la variación de febrero-mayo",
  "de 2026 frente a 2025. La tasa de seguridad rigió del 1 de febrero al",
  "31 de mayo de 2026."
)

# 3. Write output ----

p_base <- ggplot(
  barras,
  aes(x = millones_usd, y = producto, fill = periodo)
) +
  geom_col(
    position = position_dodge(width = 0.78),
    width = 0.74
  ) +
  geom_text(
    data = etiquetas,
    aes(x = x_etiqueta, y = producto, label = etiqueta),
    inherit.aes = FALSE,
    hjust = 0,
    size = 3,
    fontface = "bold",
    colour = color_tasa
  ) +
  scale_fill_manual(
    values = c("Feb-may 2025" = color_antes, "Feb-may 2026" = color_tasa),
    breaks = c("Feb-may 2025", "Feb-may 2026"),
    name = NULL
  ) +
  scale_x_continuous(
    labels = label_number_intl(accuracy = 1),
    breaks = c(0, 4, 8, 12),
    limits = c(0, 13.8),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_discrete(expand = expansion(add = c(0.6, 0.6))) +
  labs(
    title = wrap_title_house(title_raw),
    subtitle = wrap_subtitle_house(subtitle_raw),
    caption = wrap_caption_house(caption_raw),
    x = "Millones de USD (FOB)",
    y = NULL
  ) +
  coord_cartesian(clip = "off") +
  theme_quantificador() +
  theme(
    legend.position = "top",
    legend.justification.top = "left",
    legend.margin = margin(0, 0, 0, 0),
    legend.box.spacing = unit(0.1, "cm"),
    legend.key.size = unit(0.3, "cm"),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.y = element_blank()
  )

p_final <- add_logo(p_base, y = 0.2)

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(
  out_path,
  plot = p_final,
  width = 4,
  height = 5,
  units = "in",
  dpi = 300,
  device = ragg::agg_png
)
message("Guardado: ", out_path)
