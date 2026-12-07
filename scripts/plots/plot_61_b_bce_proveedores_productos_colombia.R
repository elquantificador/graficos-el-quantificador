# ============================================================
# plot_61_b_bce_proveedores_productos_colombia.R
# Author: Daniel Sánchez Pazmiño
# Purpose: Para 10 productos de consumo, cambio de las importaciones desde
#          Colombia y desde los demás países, febrero a mayo de 2026 frente
#          al mismo período de 2025, y cambio del total importado.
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
x_total <- 10.2

# 1. Read inputs ----

datos <- readRDS(input_path)

# 2. Prepare data ----

# Same product order as the rest of the carousel: largest fall in imports
# from Colombia first. Colombia's bar sits next to zero, so where both
# origins fell (sugar) the other countries extend it.

orden <- rev(datos$productos$producto)

barras <- datos$origenes |>
  mutate(
    producto = factor(producto, levels = orden),
    origen = factor(origen, levels = c("Otros países", "Colombia"))
  )

# Change in what Ecuador imported from every origin, shown as a column

totales <- datos$origenes |>
  summarise(
    cambio = sum(fob_2026, na.rm = FALSE) / sum(fob_2025, na.rm = FALSE) - 1,
    .by = producto
  ) |>
  mutate(
    producto = factor(producto, levels = orden),
    etiqueta = sprintf("%+.0f%%", 100 * cambio) |>
      str_replace("^-", "−") |>
      str_replace("^\\+0%", "0%")
  )

resumen <- datos$origenes |>
  summarise(
    cambio = sum(cambio_millones, na.rm = FALSE),
    .by = origen
  )

caida_colombia <- -resumen$cambio[resumen$origen == "Colombia"]
alza_otros <- resumen$cambio[resumen$origen == "Otros países"]
formato_millones <- \(x) str_replace(sprintf("%.1f", x), "\\.", ",")

# Column headers: each origin starts at zero and grows outwards

encabezados <- tibble(
  x = c(-0.4, 0.4, x_total),
  label = c("Colombia", "Otros países", "Total"),
  ajuste = c(1, 0, 0.5),
  colour = c(origen_colores[["Colombia"]], origen_colores[["Otros países"]], "grey20")
)

title_raw <- paste(
  "Ecuador compró a otros países la mitad de lo que dejó de comprarle",
  "a Colombia"
)
subtitle_raw <- paste(
  "Cambio en las importaciones de 10 productos de consumo por origen,",
  "febrero a mayo de 2026 frente al mismo período de 2025, millones de USD FOB"
)
caption_raw <- paste0(
  "Fuente: Banco Central del Ecuador (BCE), importaciones por subpartida ",
  "NANDINA y país de origen en USD FOB, consulta del 7 de diciembre de 2026. ",
  "Elaboración: Angel Alava González y Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE. ",
  "Nota: en los 10 productos, las compras a Colombia bajaron USD ",
  formato_millones(caida_colombia), " millones y las compras a otros países ",
  "subieron USD ", formato_millones(alza_otros), " millones. Total: cambio de lo ",
  "importado de todos los orígenes. La producción nacional también pudo cubrir ",
  "parte de lo que dejó de llegar de Colombia; estos datos no la miden."
)

# 3. Write output ----

p_base <- ggplot(barras, aes(x = cambio_millones, y = producto)) +
  geom_col(aes(fill = origen), width = 0.7) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_text(
    data = totales,
    aes(x = x_total, label = etiqueta),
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
    breaks = c(-10, -5, 0, 5),
    labels = c("−10", "−5", "0", "+5"),
    limits = c(-11, 11.4),
    expand = expansion(mult = 0)
  ) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.3))) +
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
