# ============================================================
# plot_inec_piramide_poblacion.R
# Pirámide de población de Ecuador por sexo y edad: 2022 (barras)
# y proyección a 2050 (contorno).
# Requiere: data/processed/inec_piramide_poblacion.rds
# Guarda:   outputs/figures/draft_piramide-poblacion-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_inec_piramide_poblacion.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "scales", "ragg", "stringr"))

data_path <- "data/processed/inec_piramide_poblacion.rds"
out_path <- "outputs/figures/draft_piramide-poblacion-ecuador.png"

if (!file.exists(data_path)) {
  message("No existe ", data_path, ". Ejecutando limpieza previa...")
  source("scripts/data-cleaning/clean_inec_piramide_poblacion.R", local = new.env(parent = globalenv()))
}

piramide <- readRDS(data_path)

# Millones de personas de 65 años y más y de 0 a 14 años, para el texto
millones <- piramide |>
  mutate(
    grupo = case_when(
      edad_inicio < 15 ~ "ninos",
      edad_inicio >= 65 ~ "mayores",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(grupo)) |>
  summarise(
    millones = sum(poblacion, na.rm = FALSE) / 1e6,
    .by = c(anio, grupo)
  )

fmt_millones <- function(anio_sel, grupo_sel) {
  valor <- millones$millones[millones$anio == anio_sel & millones$grupo == grupo_sel]
  format(round(valor, 2), nsmall = 2, decimal.mark = ",")
}

title_raw <- "En 2050, Ecuador tendrá más adultos mayores que niños"
subtitle_raw <- "Población por sexo y edad, como porcentaje del total: 2022 (barras) y proyección 2050 (contorno)"
caption_raw <- paste0(
  "Fuente: INEC, Estimaciones y proyecciones de población, revisión 2024. ",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE. ",
  "Nota: Adultos mayores: 65 años y más; niños: 0 a 14 años. ",
  "En 2050 se proyectan ", fmt_millones(2050, "mayores"), " millones de adultos mayores y ",
  fmt_millones(2050, "ninos"), " millones de niños; en 2022 eran ",
  fmt_millones(2022, "mayores"), " y ", fmt_millones(2022, "ninos"), " millones. ",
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
