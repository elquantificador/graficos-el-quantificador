# ============================================================
# plot_66_c_anio_viejo_precios_ciudades.R
# Líneas con dos puntos: el precio más bajo y el más alto de un monigote que
# publicó la prensa en cada ciudad, en diciembre de 2025.
# Requiere: data/processed/anio_viejo_precios.rds
# Guarda:   outputs/figures/66_c_precio-monigotes-ciudades-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_anio_viejo_precios.R
#   Rscript scripts/plots/plot_66_c_anio_viejo_precios_ciudades.R
# ============================================================

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "scales", "stringr"))

# 1. Read inputs ----

precios <- readRDS("data/processed/anio_viejo_precios.rds")
monigotes <- precios$monigotes
ciudades <- precios$ciudades

# 2. Build chart ----

title_raw <- str_c(
  "En ", nrow(ciudades), " ciudades, el año viejo más barato costó $",
  max(ciudades$minimo), " o menos"
)
subtitle_raw <- str_c(
  "Precio más bajo y más alto de un monigote publicado por la prensa en cada ",
  "ciudad de Ecuador, diciembre de 2025"
)
caption_raw <- str_c(
  "Fuente: ", n_distinct(monigotes$enlace), " notas de prensa y municipales ",
  "de diciembre de 2025 y del 1 de enero de 2026. Elaboración: Daniel Sánchez ",
  "Pazmiño para El Quantificador de Laboratorio LIDE. Nota: son precios que ",
  "dan vendedores y medios, no una muestra. De los ", nrow(monigotes),
  " precios y rangos, ", sum(monigotes$ciudad == "Guayaquil"), " son de Guayaquil y ",
  sum(monigotes$ciudad == "Quito"), " de Quito. En Loja solo se publicó el ",
  "más bajo, y en Cuenca, uno de 5 metros a $250. No incluye caretas. Cada ",
  "marca del eje multiplica el precio por 10."
)

p_base <- ggplot(ciudades, aes(y = reorder(ciudad, coalesce(maximo, 1)))) +
  geom_segment(
    aes(x = minimo, xend = maximo, yend = ciudad),
    linewidth = 1.6, colour = HOUSE_CONTEXT
  ) +
  geom_point(aes(x = maximo), size = 3, colour = HOUSE_PRIMARY) +
  geom_point(aes(x = minimo), size = 3, colour = "#7FB0CC") +
  geom_text(
    aes(x = minimo, label = str_c("$", minimo)),
    vjust = -1, size = 3, colour = "grey20"
  ) +
  geom_text(
    aes(x = maximo, label = etiqueta_max),
    vjust = -1, size = 3, colour = "grey20"
  ) +
  scale_x_log10(
    limits = c(1, 1000), breaks = c(1, 10, 100, 1000),
    labels = c("$1", "$10", "$100", "$1.000"),
    expand = expansion(mult = c(0.02, 0.02))
  ) +
  coord_cartesian(clip = "off") +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.8))) +
  labs(
    title = wrap_title_house(title_raw),
    subtitle = wrap_subtitle_house(subtitle_raw),
    x = "Precio en dólares", y = NULL,
    caption = wrap_caption_house(caption_raw)
  ) +
  theme_quantificador() +
  theme(
    axis.text.y = element_text(hjust = 0),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank()
  )

# 3. Write outputs ----

png_path <- "outputs/figures/66_c_precio-monigotes-ciudades-ecuador.png"
spec <- house_spec("portrait")

ggsave(
  png_path,
  house_apply_logo(p_base, "portrait", x = 0.88, y = 0.89),
  width = spec$width, height = spec$height, units = "in",
  dpi = spec$dpi, device = agg_png, bg = "white"
)

message("Guardado: ", png_path)
