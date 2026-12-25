# ============================================================
# plot_66_a_anio_viejo_aire_cuenca.R
# Líneas: partículas finas (PM2.5) por hora en Cuenca, en la noche de Año
# Nuevo de 2025 y en una noche normal de diciembre. Portada del carrusel.
# Requiere: data/processed/anio_viejo_aire.rds
# Guarda:   outputs/figures/66_a_aire-cuenca-anio-nuevo-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_anio_viejo_aire.R
#   Rscript scripts/plots/plot_66_a_anio_viejo_aire_cuenca.R
# ============================================================

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "scales", "stringr"))

# La noche va de las 18 h a las 5 h, así que las horas siguen ese orden.
horas_noche <- c(18:23, 0:5)

# 1. Read inputs ----

noches <- readRDS("data/processed/anio_viejo_aire.rds")$cuenca

# 2. Calculate ----

medianoche <- filter(noches, hora == 0)
veces <- with(
  medianoche,
  pm25[serie == "Año Nuevo"] / pm25[serie == "Noche normal"]
)

# 3. Build chart ----

title_raw <- str_c(
  "El aire de Cuenca empezó 2025 con más de ", floor(veces),
  " veces sus partículas normales"
)
subtitle_raw <- str_c(
  "Partículas finas (PM2.5) por hora en Cuenca, Ecuador, en la noche ",
  "de Año Nuevo de 2025 y en una noche normal"
)
caption_raw <- str_c(
  "Fuente: Universidad del Azuay, Instituto de Estudios de Régimen Seccional ",
  "del Ecuador (IERSE), estación de calidad del aire, consulta del 22 de ",
  "diciembre de 2026. Elaboración: Daniel Sánchez Pazmiño para El ",
  "Quantificador de Laboratorio LIDE. Nota: noche del 31 de diciembre de ",
  "2024 al 1 de enero de 2025, datos de una estación. La noche normal es la ",
  "del 19 de diciembre de 2024, cercana a la mediana de ocho noches de ese ",
  "diciembre."
)

etiquetas <- tibble(
  serie = c("Año Nuevo", "Noche normal"),
  posicion = c(7.5, 1),
  pm25 = c(29.5, 12)
)

p_base <- ggplot(noches, aes(posicion, pm25, colour = serie)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  geom_text(
    data = medianoche,
    aes(label = label_number_intl(accuracy = 1)(pm25)),
    vjust = -0.9, size = 3, colour = "grey20"
  ) +
  geom_text(
    data = etiquetas, aes(label = serie),
    hjust = 0, size = 3, fontface = "bold",
    colour = c(HOUSE_PRIMARY, "grey30")
  ) +
  scale_colour_manual(
    values = c("Año Nuevo" = HOUSE_PRIMARY, "Noche normal" = HOUSE_CONTEXT)
  ) +
  scale_x_continuous(
    breaks = match(c(18, 20, 22, 0, 2, 4), horas_noche),
    labels = c("18 h", "20 h", "22 h", "0 h", "2 h", "4 h")
  ) +
  scale_y_continuous(
    limits = c(0, 36), breaks = seq(0, 30, 10),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    title = wrap_title_house(title_raw),
    subtitle = wrap_subtitle_house(subtitle_raw),
    x = "Hora del día",
    y = "Microgramos por metro cúbico",
    caption = wrap_caption_house(caption_raw)
  ) +
  theme_quantificador()

# 4. Write outputs ----

png_path <- "outputs/figures/66_a_aire-cuenca-anio-nuevo-ecuador.png"
spec <- house_spec("portrait")

ggsave(
  png_path,
  house_apply_logo(p_base, "portrait", x = 0.88, y = 0.89),
  width = spec$width, height = spec$height, units = "in",
  dpi = spec$dpi, device = agg_png, bg = "white"
)

message("Guardado: ", png_path)
