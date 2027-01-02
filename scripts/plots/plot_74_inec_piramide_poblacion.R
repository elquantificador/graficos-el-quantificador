# ============================================================
# plot_74_inec_piramide_poblacion.R
# Pirámide de población de Ecuador por sexo y edad: 2022 (barras)
# y proyección a 2050 (contorno).
# Requiere: data/processed/inec_piramide_poblacion.rds
# Guarda:   outputs/figures/74_piramide-poblacion-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_74_inec_piramide_poblacion.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "scales", "ragg", "stringr"))

data_path <- "data/processed/inec_piramide_poblacion.rds"
out_path <- "outputs/figures/74_piramide-poblacion-ecuador.png"

if (!file.exists(data_path)) {
  message("No existe ", data_path, ". Ejecutando limpieza previa...")
  source("scripts/data-cleaning/clean_inec_piramide_poblacion.R", local = new.env(parent = globalenv()))
}

piramide <- readRDS(data_path)

# Personas de 15 a 64 años por cada persona de 65 años y más, para el texto
razon <- piramide |>
  summarise(
    trabajar = sum(poblacion[edad_inicio >= 15 & edad_inicio < 65]),
    mayores = sum(poblacion[edad_inicio >= 65]),
    .by = anio
  ) |>
  mutate(razon = trabajar / mayores)

fmt_razon <- function(anio_sel) {
  format(round(razon$razon[razon$anio == anio_sel], 1), nsmall = 1, decimal.mark = ",")
}

title_raw <- "En 2050, Ecuador tendrá menos de 4 personas en edad de trabajar por cada adulto mayor"
subtitle_raw <- "Población por sexo y edad, como porcentaje del total: 2022 (barras) y proyección 2050 (contorno)"
caption_raw <- paste0(
  "Fuente: INEC, Estimaciones y proyecciones de población, revisión 2024. ",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE. ",
  "Nota: Edad de trabajar: 15 a 64 años; adultos mayores: 65 años y más. ",
  "Por cada adulto mayor se proyectan ", fmt_razon(2050),
  " personas en edad de trabajar en 2050; en 2022 eran ", fmt_razon(2022), ". ",
  "Cada barra agrupa 5 años; la última, de 95 a 100."
)

title_txt <- wrap_title_house(title_raw)
subtitle_txt <- wrap_subtitle_house(subtitle_raw)
caption_txt <- wrap_caption_house(caption_raw)

# Hombres a la izquierda (valores negativos) y mujeres a la derecha
barras <- piramide |>
  mutate(
    signo = if_else(sexo == "Hombres", -1, 1),
    x_valor = signo * porcentaje * 100,
    y_min = edad_inicio,
    y_max = edad_inicio + 5
  )

barras_2022 <- barras |> filter(anio == 2022)
contorno_2050 <- barras |> filter(anio == 2050)

limite_x <- 5.4

build_chart <- function() {
  ggplot() +
    geom_rect(
      data = contorno_2050,
      aes(xmin = pmin(0, x_valor), xmax = pmax(0, x_valor), ymin = y_min, ymax = y_max),
      fill = "grey92",
      colour = NA
    ) +
    geom_rect(
      data = barras_2022,
      aes(xmin = pmin(0, x_valor), xmax = pmax(0, x_valor), ymin = y_min, ymax = y_max, fill = sexo),
      colour = "white",
      linewidth = 0.15
    ) +
    geom_rect(
      data = contorno_2050,
      aes(xmin = pmin(0, x_valor), xmax = pmax(0, x_valor), ymin = y_min, ymax = y_max),
      fill = NA,
      colour = "grey20",
      linewidth = 0.4
    ) +
    geom_hline(yintercept = c(15, 65), linetype = "dashed", colour = "grey60", linewidth = 0.3) +
    annotate(
      "text", x = -0.2, y = 106, label = "Hombres", hjust = 1,
      size = 3, fontface = "bold", colour = HOUSE_FIXED_COLORS[["Hombre"]]
    ) +
    annotate(
      "text", x = 0.2, y = 106, label = "Mujeres", hjust = 0,
      size = 3, fontface = "bold", colour = HOUSE_FIXED_COLORS[["Mujer"]]
    ) +
    scale_fill_manual(
      values = c("Hombres" = HOUSE_FIXED_COLORS[["Hombre"]], "Mujeres" = HOUSE_FIXED_COLORS[["Mujer"]])
    ) +
    scale_x_continuous(
      limits = c(-limite_x, limite_x),
      breaks = c(-4, -2, 0, 2, 4),
      labels = function(x) paste0(abs(x), "%"),
      expand = expansion(mult = 0)
    ) +
    scale_y_continuous(
      breaks = c(0, 15, 40, 65, 100),
      expand = expansion(mult = c(0.01, 0.04))
    ) +
    coord_cartesian(ylim = c(0, 110), clip = "off") +
    labs(
      title = title_txt,
      subtitle = subtitle_txt,
      x = "% de la población total",
      y = "Edad",
      caption = caption_txt
    ) +
    theme_quantificador()
}

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)

p_final <- add_logo(build_chart())

ggsave(
  filename = out_path,
  plot = p_final,
  width = 4,
  height = 5,
  dpi = 300,
  device = ragg::agg_png,
  bg = "white"
)

message("Guardado: ", out_path)
