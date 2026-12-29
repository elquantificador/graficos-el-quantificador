# ============================================================
# plot_62_c_enemdu_presion_basico_sector.R
# Por sector: variación del valor agregado por trabajador (2017-2025) frente a
# la parte de los trabajadores formales que gana hasta el salario básico
# (enero a mayo de 2026).
# Requiere: data/processed/presion_basico_sector.rds
# Guarda:   outputs/figures/62_c_presion-basico-sector-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_vab_por_trabajador_sector.R
#   Rscript scripts/data-cleaning/clean_enemdu_presion_basico_sector.R
#   Rscript scripts/plots/plot_62_c_enemdu_presion_basico_sector.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "purrr", "stringr", "tibble", "ragg"))

out_path <- "outputs/figures/62_c_presion-basico-sector-ecuador.png"
azul <- "#2D7DB3"
gris <- "grey45"

presion <- readRDS("data/processed/presion_basico_sector.rds")
cambio_sbu <- presion$cambio_sbu[1]
promedio <- presion$formales_promedio[1]

# Posición de cada nombre en unidades de los ejes, alineación (0 izquierda,
# 0,5 centro, 1 derecha) y caracteres por línea. Se fijan a mano para que
# ningún nombre tape un círculo.

nombres <- tibble::tribble(
  ~sector,                           ~x_nombre, ~y_nombre, ~alineacion, ~ancho,
  "Comercio",                        41.4,      60.5,      0.5,         14,
  "Manufactura",                     31.5,      31.0,      0,           14,
  "Construcción",                    -24.0,     29.0,      0,           14,
  "Agricultura y pesca",             28.0,      43.4,      0,           12,
  "Alojamiento y comidas",           14.5,      61.0,      0.5,         12,
  "Profesionales y administrativos", -6.1,      48.5,      0.5,         16,
  "Transporte",                      3.5,       40.5,      0,           14,
  "Arte y otros servicios",          -8.5,      60.5,      0.5,         12,
  "Información y comunicación",      11.2,      28.5,      0.5,         14,
  "Salud",                           34.0,      21.2,      0,           14,
  "Enseñanza",                       19.0,      12.5,      1,           14,
  "Actividades financieras",         56.0,      15.0,      1,           14
)

etiquetas <- dplyr::inner_join(
  presion, nombres,
  by = dplyr::join_by(sector), relationship = "one-to-one"
)

p_base <- ggplot(presion, aes(x = cambio_vab_trabajador, y = formales_hasta_el_basico)) +
  annotate(
    "rect",
    xmin = -25, xmax = cambio_sbu, ymin = promedio, ymax = 66,
    fill = azul, alpha = 0.08
  ) +
  geom_vline(xintercept = cambio_sbu, colour = "grey20", linetype = "22", linewidth = 0.3) +
  geom_hline(yintercept = promedio, colour = "grey20", linetype = "22", linewidth = 0.3) +
  geom_point(
    aes(size = parte_de_quienes_ganan_alrededor, colour = mas_presion),
    alpha = 0.85
  ) +
  geom_text(
    data = etiquetas,
    aes(
      x = x_nombre, y = y_nombre,
      label = purrr::map2_chr(sector, ancho, stringr::str_wrap),
      hjust = alineacion, colour = mas_presion
    ),
    size = 3, lineheight = 0.85
  ) +
  annotate(
    "text",
    x = cambio_sbu + 1, y = 2,
    label = paste0("SBU: +", round(cambio_sbu), "%"),
    hjust = 0, size = 3, colour = "grey20"
  ) +
  annotate(
    "text",
    x = 60, y = promedio + 2.2,
    label = paste0("Promedio: ", round(promedio), "%"),
    hjust = 1, size = 3, colour = "grey20"
  ) +
  scale_size_area(max_size = 11, guide = "none") +
  scale_colour_manual(values = c("TRUE" = azul, "FALSE" = gris), guide = "none") +
  scale_x_continuous(
    limits = c(-25, 60), breaks = c(-20, 0, 20, 40, 60), labels = \(x) paste0(x, "%")
  ) +
  scale_y_continuous(
    limits = c(0, 66), breaks = c(0, 20, 40, 60), labels = \(x) paste0(x, "%")
  ) +
  labs(
    title = wrap_title_house(
      "En cinco sectores, el salario básico presiona más a las empresas"
    ),
    subtitle = wrap_subtitle_house(
      paste(
        "Variación del valor agregado por trabajador, 2017-2025, y trabajadores",
        "formales que ganan hasta el básico, enero a mayo de 2026, por sector, Ecuador"
      )
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: Banco Central del Ecuador (BCE), valor agregado bruto por industria (IEM 4.3.2);",
        "Organización Internacional del Trabajo (OIT), ILOSTAT;",
        "INEC, Encuesta Nacional de Empleo, Desempleo y Subempleo (ENEMDU),",
        "de enero a mayo de 2026.",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE.",
        "Nota: en azul, los sectores donde lo que crea cada trabajador creció menos",
        "que el salario básico unificado (SBU) y una parte mayor que el promedio de sus formales gana hasta",
        "$506 (105% del básico de $482). El tamaño de cada círculo es la parte de",
        "quienes ganan entre $458 y $506 que trabaja en el sector."
      )
    ),
    x = "Variación del valor agregado por trabajador, 2017-2025",
    y = "Formales que ganan hasta el básico"
  ) +
  theme_quantificador()

p_final <- add_logo(p_base, y = 0.24)

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(
  out_path, plot = p_final, width = 4, height = 5, dpi = 300,
  device = ragg::agg_png
)
message("Guardado: ", out_path)
