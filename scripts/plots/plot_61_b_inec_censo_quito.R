# ============================================================
# plot_61_b_inec_censo_quito.R
# Población del cantón Quito en los censos nacionales, 1950 a 2022.
# Especial Fiestas de Quito.
# Requiere: data/processed/inec_censo_quito.rds
# Guarda:   outputs/figures/61_b_poblacion-quito-censos-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_inec_censo_quito.R
#   Rscript scripts/plots/plot_61_b_inec_censo_quito.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "scales", "ragg"))

out_path <- "outputs/figures/61_b_poblacion-quito-censos-ecuador.png"
color_quito <- "#1F4E8C"

poblacion <- readRDS("data/processed/inec_censo_quito.rds") |>
  dplyr::mutate(
    etiqueta = dplyr::if_else(
      poblacion >= 1e6,
      paste0(formatC(poblacion / 1e6, format = "f", digits = 2, decimal.mark = ","), " M"),
      paste0(round(poblacion / 1e3), " mil")
    ),
    anio_txt = as.character(anio)
  )

title_text <- "Desde 1950, la población de Quito se multiplicó por ocho"
subtitle_text <- "Población del cantón Quito según los censos nacionales, 1950 a 2022"
caption_text <- wrap_caption_house(paste(
  "Fuente: INEC, censos de población 1950 a 2022; fascículo cantonal de Quito del",
  "Censo 2001 para 1962 a 1990.",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador.",
  "Nota: M = millones. De 1962 a 1990 el INEC publica la cifra del cantón redondeada",
  "a miles. Los límites del cantón cambiaron en este periodo: en 1950 incluía",
  "Santo Domingo de los Colorados y luego se separaron otros cantones del",
  "noroccidente de Pichincha."
))

p_base <- ggplot(poblacion, aes(x = anio_txt, y = poblacion)) +
  geom_col(fill = color_quito, width = 0.7) +
  geom_text(aes(label = etiqueta), vjust = -0.5, size = 3, colour = "grey20") +
  scale_y_continuous(
    labels = label_number_intl(scale = 1e-6, accuracy = 0.5, suffix = " M"),
    expand = expansion(mult = c(0, 0.08))
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = wrap_title_house(title_text),
    subtitle = wrap_subtitle_house(subtitle_text),
    caption = caption_text,
    x = "Año del censo",
    y = "Habitantes"
  ) +
  theme_quantificador()

p_final <- add_logo(p_base)

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(out_path, plot = p_final, width = 4, height = 5, dpi = 300, device = ragg::agg_png)
message("Guardado: ", out_path)
