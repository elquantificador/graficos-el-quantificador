# ============================================================
# plot_61_c_inec_ipc_productos_colombia.R
# Author: Daniel Sánchez Pazmiño
# Purpose: Variación del precio en el IPC de los 10 productos de consumo del
#          gráfico 61_b, febrero a mayo de 2026 frente al mismo período de
#          2025, y del IPC general.
# Inputs:  data/processed/bce_importaciones_colombia_productos.rds
# Outputs: outputs/figures/61_c_precios-productos-colombia-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_importaciones_colombia_productos.R
#   Rscript scripts/plots/plot_61_c_inec_ipc_productos_colombia.R
# ============================================================

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "stringr", "ragg"))

input_path <- "data/processed/bce_importaciones_colombia_productos.rds"
out_path <- "outputs/figures/61_c_precios-productos-colombia-ecuador.png"

# 1. Read inputs ----

datos <- readRDS(input_path)
ipc_general <- datos$ipc_general * 100

# 2. Prepare data ----

# Same order as chart 61_b. In blue, the products whose price grew less
# than the general index; in grey, those that grew more.

barras <- datos$productos |>
  mutate(
    producto = factor(producto, levels = rev(producto)),
    cambio = cambio_precio * 100,
    bajo_general = cambio < ipc_general,
    etiqueta = sprintf("%+.1f%%", cambio) |>
      str_replace("\\.", ",") |>
      str_replace("^-", "−"),
    x_etiqueta = if_else(cambio >= 0, cambio + 0.4, cambio - 0.4),
    ajuste = if_else(cambio >= 0, 0, 1)
  )

etiqueta_general <- paste0(
  "IPC general
",
  str_replace(sprintf("%+.1f%%", ipc_general), "\\.", ",")
)

title_raw <- paste(
  "Mientras regía la tasa, 8 de esos 10 productos bajaron de precio",
  "en Ecuador"
)
subtitle_raw <- paste(
  "Variación del precio de 10 productos en el IPC, promedio de",
  "febrero a mayo de 2026 frente al mismo período de 2025"
)
caption_raw <- paste(
  "Fuente: INEC, índice de precios al consumidor (IPC) nacional, base 2014 = 100,",
  "índices por producto hasta junio de 2026.",
  "Elaboración: Angel Alava González y Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE.",
  "Nota: son los 10 productos del gráfico anterior. El IPC mide",
  "el precio de cada producto sin importar su origen. La comparación es descriptiva:",
  "no permite atribuir estos cambios de precio a la tasa de seguridad."
)

# 3. Write output ----

p_base <- ggplot(barras, aes(x = cambio, y = producto, fill = bajo_general)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_vline(
    xintercept = ipc_general,
    colour = "grey20",
    linetype = "22",
    linewidth = 0.4
  ) +
  geom_text(
    aes(x = x_etiqueta, label = etiqueta, colour = bajo_general,
        hjust = ajuste),
    size = 3,
    fontface = "bold"
  ) +
  annotate(
    "text",
    x = ipc_general + 0.3,
    y = nrow(barras) + 0.95,
    label = etiqueta_general,
    hjust = 0,
    lineheight = 0.9,
    size = 3,
    colour = "grey20"
  ) +
  scale_fill_manual(
    values = c("TRUE" = HOUSE_PRIMARY, "FALSE" = "grey45"),
    guide = "none"
  ) +
  scale_colour_manual(
    values = c("TRUE" = HOUSE_PRIMARY, "FALSE" = "grey20"),
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = c(-8, -4, 0, 4),
    labels = \(x) str_replace(paste0(x, "%"), "^-", "−"),
    limits = c(-11.5, 7)
  ) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.4))) +
  labs(
    title = wrap_title_house(title_raw),
    subtitle = wrap_subtitle_house(subtitle_raw),
    caption = wrap_caption_house(caption_raw),
    x = NULL,
    y = NULL
  ) +
  coord_cartesian(clip = "off") +
  theme_quantificador() +
  theme(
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
