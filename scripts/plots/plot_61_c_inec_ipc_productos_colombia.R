# ============================================================
# plot_61_c_inec_ipc_productos_colombia.R
# Author: Daniel Sánchez Pazmiño
# Purpose: Variación del precio en el IPC de los 10 productos de consumo del
#          gráfico 61_b entre enero y mayo de 2026, frente a la variación
#          de los mismos meses en cada año de 2016 a 2025.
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
ensure_packages(c("dplyr", "ggplot2", "stringr", "tibble", "ragg"))

input_path <- "data/processed/bce_importaciones_colombia_productos.rds"
out_path <- "outputs/figures/61_c_precios-productos-colombia-ecuador.png"

etiqueta_general <- "IPC general"
x_valor <- 22

# 1. Read inputs ----

datos <- readRDS(input_path)

# 2. Prepare data ----

# Same product order as chart 61_b (tonnes imported against 2025), with
# the general index on top as the reference row

orden_61_b <- datos$origenes |>
  summarise(
    total = sum(tm_2026, na.rm = FALSE) / sum(tm_2025, na.rm = FALSE),
    .by = producto
  ) |>
  arrange(total) |>
  pull(producto)

nombres <- datos$productos |>
  select(codigo_ccif, producto) |>
  add_row(codigo_ccif = "0", producto = etiqueta_general)

precios <- datos$precios_historia |>
  left_join(nombres, by = join_by(codigo_ccif), relationship = "many-to-one") |>
  mutate(
    producto = factor(producto, levels = c(orden_61_b, etiqueta_general)),
    cambio = 100 * cambio_ene_may,
    periodo = if_else(anio == 2026, "2026", "2016 a 2025")
  )

historia <- precios |>
  filter(anio < 2026)

rango <- historia |>
  summarise(
    minimo = min(cambio, na.rm = FALSE),
    maximo = max(cambio, na.rm = FALSE),
    .by = producto
  )

actual <- precios |>
  filter(anio == 2026) |>
  mutate(
    etiqueta = sprintf("%+.1f%%", cambio) |>
      str_replace("\\.", ",") |>
      str_replace("^-", "−")
  )

leyenda <- tibble(
  x = c(-9.9, 4),
  label = c("2016 a 2025", "2026"),
  colour = c("grey45", HOUSE_PRIMARY)
)

title_raw <- paste(
  "Ninguno de esos productos subió más que en los 10 años anteriores"
)
subtitle_raw <- paste(
  "Variación del precio en el IPC de enero a mayo de cada año. Cada punto",
  "gris es un año de 2016 a 2025"
)
caption_raw <- paste(
  "Fuente: INEC, índice de precios al consumidor (IPC) nacional, base 2014 = 100,",
  "índices por producto hasta junio de 2026.",
  "Elaboración: Angel Alava González y Daniel Sánchez Pazmiño para El",
  "Quantificador de Laboratorio LIDE.",
  "Nota: la tasa de seguridad rigió de febrero a mayo de 2026. Son los 10",
  "productos del gráfico anterior, en el mismo orden. El IPC mide el precio",
  "de cada producto sin importar su origen. La comparación es descriptiva."
)

# 3. Write output ----

p_base <- ggplot(precios, aes(x = cambio, y = producto)) +
  annotate(
    "segment",
    x = 0,
    xend = 0,
    y = 0.4,
    yend = length(levels(precios$producto)) + 0.45,
    colour = "grey60",
    linewidth = 0.3
  ) +
  geom_segment(
    data = rango,
    aes(x = minimo, xend = maximo, yend = producto),
    colour = HOUSE_CONTEXT,
    linewidth = 2.2,
    lineend = "round"
  ) +
  geom_point(data = historia, colour = "grey45", size = 0.9) +
  geom_point(data = actual, colour = "white", fill = HOUSE_PRIMARY,
             shape = 21, size = 2.8, stroke = 0.6) +
  geom_text(
    data = actual,
    aes(x = x_valor, label = etiqueta),
    hjust = 1,
    size = 3,
    fontface = "bold",
    colour = HOUSE_PRIMARY
  ) +
  geom_point(
    data = leyenda,
    aes(x = x, colour = I(colour)),
    y = length(levels(precios$producto)) + 0.9,
    size = c(0.9, 2.8)
  ) +
  geom_text(
    data = leyenda,
    aes(x = x + 0.9, label = label, colour = I(colour)),
    y = length(levels(precios$producto)) + 0.9,
    hjust = 0,
    size = 3,
    fontface = "bold"
  ) +
  scale_x_continuous(
    breaks = c(-10, -5, 0, 5, 10, 15),
    labels = \(x) str_replace(paste0(x, "%"), "^-", "−"),
    limits = c(-10.5, x_valor),
    expand = expansion(mult = 0)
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
    axis.text.y = element_text(
      face = c(rep("plain", length(orden_61_b)), "bold")
    )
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
