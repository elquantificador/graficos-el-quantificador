# ============================================================
# plot_66_b_anio_viejo_aire_quito_guayaquil.R
# Arriba, líneas: PM2.5 por hora en Quito, noche de Año Nuevo de 2025 y noche
# normal. Abajo, barras: promedio del 1 de enero en Guayaquil, 2019 a 2021.
# Requiere: data/processed/anio_viejo_aire.rds
# Guarda:   outputs/figures/66_b_aire-quito-guayaquil-anio-nuevo-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_anio_viejo_aire.R
#   Rscript scripts/plots/plot_66_b_anio_viejo_aire_quito_guayaquil.R
# ============================================================

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c(
  "dplyr", "ggplot2", "patchwork", "ragg", "scales", "stringr"
))

horas_noche <- c(18:23, 0:5)
colores <- c("Año Nuevo" = HOUSE_PRIMARY, "Normal" = HOUSE_CONTEXT)
entero <- label_number_intl(accuracy = 1)

# 1. Read inputs ----

aire <- readRDS("data/processed/anio_viejo_aire.rds")

# 2. Calculate ----

quito <- aire$quito |>
  mutate(pocas_estaciones = estaciones <= max(estaciones) / 2)

pico <- quito |>
  filter(serie == "Año Nuevo") |>
  slice_max(pm25, n = 1)

normal_del_pico <- filter(quito, serie == "Normal", hora == pico$hora)

guayaquil <- aire$guayaquil |>
  mutate(serie = factor(serie, c("Normal", "Año Nuevo")))

# 3. Build chart ----

title_raw <- str_c(
  "En Quito, las partículas pasaron de ",
  floor(pico$pm25 / normal_del_pico$pm25),
  " veces lo normal en Año Nuevo de 2025"
)
subtitle_raw <- str_c(
  "Partículas finas (PM2.5) en dos ciudades de Ecuador, en microgramos por ",
  "metro cúbico. Azul: Año Nuevo. Gris: lo normal en diciembre"
)
caption_raw <- str_c(
  "Fuente: Red Metropolitana de Monitoreo Atmosférico de Quito (REMMAQ); ",
  "Moran-Zuloaga et al. (2023), Escuela Superior Politécnica del Litoral, ",
  "Guayaquil. Elaboración: Daniel Sánchez Pazmiño para El Quantificador de ",
  "Laboratorio LIDE. Nota: en Quito, promedio de hasta ", max(quito$estaciones),
  " estaciones; en los puntos blancos hay datos de ", min(quito$estaciones),
  ". Lo normal es la mediana del 8 al 20 de diciembre. En Guayaquil, un ",
  "sensor y promedio de todo el día; lo normal es la mediana del 1 al 25 de ",
  "diciembre. La serie termina en 2021."
)

tema_panel <- theme_quantificador() +
  theme(
    plot.title = element_text(size = 9),
    plot.title.position = "plot",
    plot.margin = margin(2, 30, 2, 0)
  )

p_quito <- ggplot(quito, aes(posicion, pm25, colour = serie)) +
  geom_line(linewidth = 1) +
  geom_point(aes(shape = pocas_estaciones), size = 1.8, fill = "white") +
  geom_text(
    data = filter(quito, hora == pico$hora),
    aes(label = entero(pm25)),
    vjust = -0.9, size = 3, colour = "grey20"
  ) +
  scale_colour_manual(values = colores) +
  scale_shape_manual(values = c(`FALSE` = 19, `TRUE` = 21)) +
  scale_x_continuous(
    breaks = match(c(18, 20, 22, 0, 2, 4), horas_noche),
    labels = c("18 h", "20 h", "22 h", "0 h", "2 h", "4 h")
  ) +
  scale_y_continuous(limits = c(0, 60), expand = expansion(mult = c(0, 0))) +
  labs(title = "Quito, del 31 de diciembre de 2024 al 1 de enero de 2025", x = NULL, y = NULL) +
  tema_panel

p_guayaquil <- ggplot(guayaquil, aes(factor(anio), pm25, fill = serie)) +
  geom_col(position = position_dodge(0.75), width = 0.7) +
  geom_text(
    aes(label = entero(pm25)),
    position = position_dodge(0.75), vjust = -0.4, size = 3, colour = "grey20"
  ) +
  scale_fill_manual(values = colores) +
  scale_y_continuous(limits = c(0, 48), expand = expansion(mult = c(0, 0))) +
  labs(title = "Guayaquil, promedio del 1 de enero de cada año", x = NULL, y = NULL) +
  tema_panel

p_base <- p_quito / p_guayaquil +
  plot_layout(heights = c(1.25, 1)) +
  plot_annotation(
    title = wrap_title_house(title_raw),
    subtitle = wrap_subtitle_house(subtitle_raw),
    caption = wrap_caption_house(caption_raw),
    theme = theme_quantificador()
  )

# 4. Write outputs ----

png_path <- "outputs/figures/66_b_aire-quito-guayaquil-anio-nuevo-ecuador.png"
spec <- house_spec("portrait")

ggsave(
  png_path,
  house_apply_logo(p_base, "portrait", x = 0.88, y = 0.89),
  width = spec$width, height = spec$height, units = "in",
  dpi = spec$dpi, device = agg_png, bg = "white"
)

message("Guardado: ", png_path)
