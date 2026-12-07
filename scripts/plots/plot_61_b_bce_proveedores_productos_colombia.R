# ============================================================
# plot_61_b_bce_proveedores_productos_colombia.R
# Author: Daniel Sánchez Pazmiño
# Purpose: Para 10 productos de consumo, toneladas importadas entre febrero
#          y mayo de 2026 como porcentaje de las del mismo período de 2025,
#          separadas entre Colombia y los demás países, para ver qué parte
#          de lo que dejó de llegar de Colombia trajeron otros proveedores.
# Inputs:  data/processed/bce_importaciones_colombia_productos.rds
# Outputs: outputs/figures/61_b_proveedores-productos-colombia-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_importaciones_colombia_productos.R
#   Rscript scripts/plots/plot_61_b_bce_proveedores_productos_colombia.R
# ============================================================

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "stringr", "tibble", "ragg"))

input_path <- "data/processed/bce_importaciones_colombia_productos.rds"
out_path <- "outputs/figures/61_b_proveedores-productos-colombia-ecuador.png"

origen_colores <- c(
  "Colombia" = HOUSE_CATEGORICAL[1],
  "Otros países" = HOUSE_CATEGORICAL[2]
)

# 1. Read inputs ----

datos <- readRDS(input_path)

# 2. Prepare data ----

# Each origin's 2026 tonnes as a share of the product's total tonnes in
# 2025, so the stacked bar reads as "how much arrived compared with 2025"

base_2025 <- datos$origenes |>
  summarise(tm_base = sum(tm_2025, na.rm = FALSE), .by = producto)

barras <- datos$origenes |>
  left_join(base_2025, by = join_by(producto), relationship = "many-to-one") |>
  mutate(
    porcentaje = 100 * tm_2026 / tm_base,
    origen = factor(origen, levels = c("Otros países", "Colombia"))
  )

# Products ordered from the most to the least imported against 2025

totales <- barras |>
  summarise(total = sum(porcentaje, na.rm = FALSE), .by = producto) |>
  arrange(total) |>
  mutate(etiqueta = paste0(round(total), "%"))

x_total <- 165

orden <- totales$producto

barras <- barras |>
  mutate(producto = factor(producto, levels = orden))

totales <- totales |>
  mutate(producto = factor(producto, levels = orden))

# Tonnes bought from Colombia in the 10 products together, for the note

resumen <- datos$origenes |>
  summarise(
    tm_2025 = sum(tm_2025, na.rm = FALSE),
    tm_2026 = sum(tm_2026, na.rm = FALSE),
    .by = origen
  )

caida_colombia <- 1 - resumen$tm_2026[resumen$origen == "Colombia"] /
  resumen$tm_2025[resumen$origen == "Colombia"]

# Column headers above the bars

encabezados <- tibble(
  x = c(0, 48, x_total),
  label = c("Colombia", "Otros países", "Total"),
  ajuste = c(0, 0, 1),
  colour = c(origen_colores[["Colombia"]], origen_colores[["Otros países"]], "grey20")
)

title_raw <- paste(
  "En la mitad de los productos, otros países trajeron lo que dejó de",
  "llegar de Colombia"
)
subtitle_raw <- paste(
  "Toneladas importadas de febrero a mayo de 2026 por origen, como",
  "porcentaje de lo importado en el mismo período de 2025"
)
caption_raw <- paste0(
  "Fuente: Banco Central del Ecuador (BCE), importaciones por subpartida ",
  "NANDINA y país de origen, consulta del 7 de diciembre de 2026. ",
  "Elaboración: Angel Alava González y Daniel Sánchez Pazmiño para El ",
  "Quantificador de Laboratorio LIDE. ",
  "Nota: 100% es lo que llegó de todos los orígenes entre febrero y mayo de ",
  "2025. En los 10 productos, las toneladas compradas a Colombia bajaron ",
  round(100 * caida_colombia), "%. Refrigeradoras y motos llegaron sobre todo ",
  "de China, y toallas sanitarias, de Perú. La producción nacional no está en ",
  "estos datos."
)

# 3. Write output ----

p_base <- ggplot(barras, aes(x = porcentaje, y = producto)) +
  geom_col(aes(fill = origen), width = 0.7) +
  annotate(
    "segment",
    x = 100,
    xend = 100,
    y = 0,
    yend = length(orden) + 0.45,
    colour = "grey20",
    linetype = "22",
    linewidth = 0.4
  ) +
  annotate(
    "text",
    x = 98,
    y = 0.35,
    label = "Igual que en 2025",
    hjust = 1,
    size = 3,
    colour = "grey20"
  ) +
  geom_text(
    data = totales,
    aes(x = x_total, label = etiqueta),
    hjust = 1,
    size = 3,
    fontface = "bold",
    colour = "grey20"
  ) +
  geom_text(
    data = encabezados,
    aes(x = x, label = label, colour = I(colour), hjust = ajuste),
    y = length(orden) + 0.85,
    size = 3,
    fontface = "bold"
  ) +
  scale_fill_manual(values = origen_colores, guide = "none") +
  scale_x_continuous(
    breaks = c(0, 50, 100, 150),
    labels = \(x) paste0(x, "%"),
    limits = c(0, 165),
    expand = expansion(mult = 0)
  ) +
  scale_y_discrete(expand = expansion(add = c(1, 1.3))) +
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
    axis.ticks.y = element_blank()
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
