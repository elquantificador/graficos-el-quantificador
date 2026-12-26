# ============================================================
# plot_66_b_anio_viejo_contaminacion.R
# Author: Daniel Sanchez
# Purpose: Líneas con las partículas finas (PM2.5) de Cuenca y Quito en la
#          noche de Año Nuevo de 2025, en veces lo de una noche normal
# Inputs:  data/processed/anio_viejo_aire.rds
# Outputs: outputs/figures/66_b_contaminacion-anio-viejo-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_anio_viejo_aire.R
#   Rscript scripts/plots/plot_66_b_anio_viejo_contaminacion.R

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "stringr", "tidyr"))

horas_noche <- c(18:23, 0:5)
colores <- c(Cuenca = HOUSE_CATEGORICAL[2], Quito = HOUSE_CATEGORICAL[1])

# 1. Read inputs ----

aire <- readRDS("data/processed/anio_viejo_aire.rds")

# 2. Calculate ----

# Cada ciudad se compara con su propia noche normal. Así no se comparan los
# niveles de dos ciudades que miden con equipos distintos.

veces <- bind_rows(
  Cuenca = mutate(aire$cuenca, serie = str_replace(serie, "Noche normal", "Normal")),
  Quito = select(aire$quito, -estaciones),
  .id = "ciudad"
) |>
  pivot_wider(names_from = serie, values_from = pm25) |>
  mutate(veces = `Año Nuevo` / Normal)

picos <- slice_max(veces, veces, n = 1, by = ciudad)

# 3. Build chart ----

title_raw <- str_c(
  "Los años viejos contaminan: el aire llegó a ",
  floor(max(picos$veces)), " veces lo normal en Cuenca"
)
subtitle_raw <- str_c(
  "Partículas finas (PM2.5) por hora frente a una noche normal, Ecuador, ",
  "del 31 de diciembre de 2024 al 1 de enero de 2025"
)
caption_raw <- str_c(
  "Fuente: Universidad del Azuay (IERSE); Red Metropolitana de Monitoreo ",
  "Atmosférico de Quito (REMMAQ). Elaboración: Daniel Sánchez Pazmiño para ",
  "El Quantificador de Laboratorio LIDE. Nota: el pico junta la quema de años ",
  "viejos y la pirotecnia. Noche normal: 19 de diciembre de 2024 en Cuenca ",
  "(una estación) y mediana del 8 al 20 de diciembre en Quito (4 a 8 ",
  "estaciones)."
)

p_base <- ggplot(veces, aes(posicion, veces, colour = ciudad)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.1) +
  geom_point(data = picos, size = 2.4) +
  geom_text(
    data = picos,
    aes(
      x = posicion + 0.3,
      label = str_c(ciudad, ": ", label_number_intl(accuracy = 0.1)(veces), " veces")
    ),
    hjust = 0, vjust = 0, size = 3, fontface = "bold"
  ) +
  annotate(
    "text",
    x = 8.4, y = 0.45, label = "Noche normal = 1", size = 3, colour = "grey30"
  ) +
  scale_colour_manual(values = colores) +
  scale_x_continuous(
    breaks = match(c(18, 20, 22, 0, 2, 4), horas_noche),
    labels = c("18 h", "20 h", "22 h", "0 h", "2 h", "4 h")
  ) +
  scale_y_continuous(
    limits = c(0, 7), breaks = 0:7,
    expand = expansion(mult = c(0, 0))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = wrap_title_house(title_raw),
    subtitle = wrap_subtitle_house(subtitle_raw),
    x = "Hora del día",
    y = "Veces lo de una noche normal",
    caption = wrap_caption_house(caption_raw)
  ) +
  theme_quantificador()

# 4. Write outputs ----

png_path <- "outputs/figures/66_b_contaminacion-anio-viejo-ecuador.png"
spec <- house_spec("portrait")

ggsave(
  png_path,
  house_apply_logo(p_base, "portrait", x = 0.88, y = 0.89),
  width = spec$width, height = spec$height, units = "in",
  dpi = spec$dpi, device = agg_png, bg = "white"
)

message("Guardado: ", png_path)
