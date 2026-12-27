# ============================================================
# plot_66_a_anio_viejo_precios.R
# Author: Daniel Sanchez
# Purpose: Monigotes dibujados a escala, con el precio publicado para cada
#          altura en diciembre de 2025
# Inputs:  data/processed/anio_viejo_precios.rds
# Outputs: outputs/figures/66_a_precio-anio-viejo-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_anio_viejo_precios.R
#   Rscript scripts/plots/plot_66_a_anio_viejo_precios.R

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "scales", "stringr", "tidyr"))

# 1. Read inputs ----

precios <- readRDS("data/processed/anio_viejo_precios.rds")

# 2. Prepare data ----

# Seis alturas para que las figuras quepan. Cada figura mide el punto medio de
# su rango, en metros, y centro es su lugar en el eje horizontal.

figuras <- tribble(
  ~altura, ~alto, ~centro,
  "20 a 30 cm", 0.25, 0.25,
  "50 a 60 cm", 0.55, 1.05,
  "60 cm a 1 m", 0.80, 1.95,
  "1,80 a 2 m", 1.90, 3.00,
  "3 a 3,50 m", 3.25, 4.35,
  "4 a 5 m", 4.50, 6.12
) |>
  left_join(
    mutate(precios$por_altura, altura = as.character(altura)),
    by = join_by(altura)
  ) |>
  mutate(
    etiqueta = if_else(
      altura == "4 a 5 m",
      str_c("$", minimo, " a más\nde $", maximo),
      str_c("$", minimo, "\na $", maximo)
    ),
    altura_eje = str_replace(altura, " a ", " a\n")
  )

# El monigote mide 1 de alto. Cada pieza es un polígono, y la cabeza, un
# círculo.

angulo <- seq(0, 2 * pi, length.out = 60)

piezas <- bind_rows(
  sombrero = tibble(px = c(-.10, .10, .08, -.08), py = c(.91, .91, 1, 1)),
  ala = tibble(px = c(-.16, .16, .16, -.16), py = c(.885, .885, .915, .915)),
  cabeza = tibble(px = .105 * cos(angulo), py = .80 + .105 * sin(angulo)),
  torso = tibble(px = c(-.12, .12, .15, -.15), py = c(.32, .32, .68, .68)),
  brazo_izq = tibble(px = c(-.13, -.13, -.21, -.21), py = c(.68, .58, .50, .60)),
  brazo_der = tibble(px = c(.13, .13, .21, .21), py = c(.68, .58, .50, .60)),
  pierna_izq = tibble(px = c(-.12, -.01, -.03, -.15), py = c(.33, .33, 0, 0)),
  pierna_der = tibble(px = c(.12, .01, .03, .15), py = c(.33, .33, 0, 0)),
  .id = "pieza"
)

monigotes <- figuras |>
  cross_join(piezas) |>
  mutate(
    x = centro + px * alto,
    y = py * alto,
    grupo = str_c(altura, pieza)
  )

# Los ojos y el año solo se ven en las tres figuras más altas.

ojos <- figuras |>
  filter(alto > 1) |>
  cross_join(tibble(px = c(-.04, .04), py = .81)) |>
  mutate(x = centro + px * alto, y = py * alto, alto = alto * 0.45)

# 3. Build chart ----

title_raw <- "Un año viejo costó de $2 a más de $500, según su tamaño"
subtitle_raw <- str_c(
  "Precio de un monigote según su altura, en dólares. Ecuador, ",
  "diciembre de 2025"
)
caption_raw <- str_c(
  "Fuente: ", sum(figuras$precios), " precios de vendedores y medios ",
  "publicados en El Universo, Primicias y El Mercurio, diciembre de 2025 ",
  "(8 de Guayaquil, 1 de Quito y 1 de Cuenca); no son una muestra. ",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio ",
  "LIDE. Nota: figuras a escala. No incluye caretas ni otras tres alturas ",
  "con precio (1,40 m, más de 2 m y 2,50 m)."
)

p_base <- ggplot(monigotes, aes(x, y)) +
  geom_polygon(aes(group = grupo), fill = HOUSE_PRIMARY) +
  geom_point(
    data = ojos, aes(x, y, size = alto),
    colour = "white"
  ) +
  geom_text(
    data = filter(figuras, alto > 1),
    aes(x = centro, y = alto * 0.55, size = alto * 1.1),
    label = "2025", colour = "white", fontface = "bold"
  ) +
  scale_size_identity() +
  geom_text(
    data = figuras,
    aes(x = centro, y = alto + 0.12, label = etiqueta),
    vjust = 0, size = 3, lineheight = 0.95, fontface = "bold", colour = "grey20"
  ) +
  scale_x_continuous(
    limits = c(-0.12, 7.12), breaks = figuras$centro,
    labels = figuras$altura_eje, expand = expansion(0)
  ) +
  scale_y_continuous(limits = c(0, 6.3), expand = expansion(0)) +
  coord_fixed() +
  labs(
    title = wrap_title_house(title_raw),
    subtitle = wrap_subtitle_house(subtitle_raw),
    x = "Altura del monigote", y = NULL,
    caption = wrap_caption_house(caption_raw)
  ) +
  theme_quantificador() +
  theme(
    axis.text.y = element_blank(),
    axis.line.y = element_blank(),
    axis.ticks = element_blank()
  )

# 4. Write outputs ----

png_path <- "outputs/figures/66_a_precio-anio-viejo-ecuador.png"
spec <- house_spec("portrait")

ggsave(
  png_path,
  house_apply_logo(p_base, "portrait", x = 0.88, y = 0.89),
  width = spec$width, height = spec$height, units = "in",
  dpi = spec$dpi, device = agg_png, bg = "white"
)

message("Guardado: ", png_path)
