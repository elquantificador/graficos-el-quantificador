# ============================================================
# plot_62_b_bce_vab_por_trabajador_sector.R
# Variación del valor agregado por trabajador, por sector, frente a la del
# salario básico unificado, 2017-2025.
# Requiere: data/processed/vab_por_trabajador_sector.rds
# Guarda:   outputs/figures/62_b_vab-por-trabajador-sector-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_vab_por_trabajador_sector.R
#   Rscript scripts/plots/plot_62_b_bce_vab_por_trabajador_sector.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "stringr", "ragg"))

out_path <- "outputs/figures/62_b_vab-por-trabajador-sector-ecuador.png"
azul <- "#2D7DB3"
gris <- "grey45"

vab_por_trabajador <- readRDS("data/processed/vab_por_trabajador_sector.rds")
cambio_sbu <- vab_por_trabajador$cambio_sbu[1]

# De arriba hacia abajo, de mayor a menor variación. En azul, los sectores
# donde lo que crea cada trabajador creció menos que el salario básico.

barras <- vab_por_trabajador |>
  dplyr::mutate(
    sector = factor(sector, levels = rev(sector)),
    etiqueta = sprintf("%+d%%", round(cambio)),
    x_etiqueta = dplyr::if_else(cambio >= 0, cambio + 2, 2)
  )

p_base <- ggplot(barras, aes(x = cambio, y = sector, fill = sobre_sbu)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_vline(xintercept = cambio_sbu, colour = "grey20", linetype = "22", linewidth = 0.4) +
  geom_text(
    aes(x = x_etiqueta, label = etiqueta, colour = sobre_sbu),
    hjust = 0, size = 3, fontface = "bold"
  ) +
  annotate(
    "text",
    x = cambio_sbu + 1.5, y = nrow(barras) + 0.85,
    label = paste0("SBU: +", round(cambio_sbu), "%"),
    hjust = 0, size = 3, colour = "grey20"
  ) +
  scale_fill_manual(values = c("TRUE" = gris, "FALSE" = azul), guide = "none") +
  scale_colour_manual(values = c("TRUE" = "grey20", "FALSE" = azul), guide = "none") +
  scale_x_continuous(
    breaks = c(-20, 0, 20, 40, 60), labels = \(x) paste0(x, "%"), limits = c(-22, 66)
  ) +
  scale_y_discrete(
    labels = \(x) stringr::str_wrap(x, 22),
    expand = expansion(add = c(0.6, 1.4))
  ) +
  labs(
    title = wrap_title_house(
      "En 9 de 13 sectores, lo que crea cada trabajador creció menos que el salario básico"
    ),
    subtitle = wrap_subtitle_house(
      "Variación del valor agregado por trabajador, por sector, y del salario básico, Ecuador, 2017-2025"
    ),
    caption = wrap_caption_house(
      paste(
        "Fuente: Banco Central del Ecuador (BCE), valor agregado bruto por industria en dólares corrientes (IEM 4.3.2);",
        "Organización Internacional del Trabajo (OIT), ILOSTAT, personas que trabajan por sección",
        "de la CIIU, con datos de la Encuesta Nacional de Empleo, Desempleo y Subempleo (ENEMDU);",
        "Ministerio del Trabajo, salario básico unificado (SBU).",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE.",
        "Nota: valor agregado del sector dividido para todas las personas que trabajan en él,",
        "formales e informales. Manufactura sin refinación de petróleo. No se incluyen minería,",
        "administración pública, actividades inmobiliarias ni hogares como empleadores."
      )
    ),
    x = NULL, y = NULL
  ) +
  theme_quantificador() +
  theme(axis.line.y = element_blank(), axis.ticks.y = element_blank())

p_final <- add_logo(p_base, y = 0.2)

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(
  out_path, plot = p_final, width = 4, height = 5, dpi = 300,
  device = ragg::agg_png
)
message("Guardado: ", out_path)
