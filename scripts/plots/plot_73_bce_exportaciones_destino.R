# ============================================================
# plot_73_bce_exportaciones_destino.R
# Grafica las exportaciones de 2025 por país de destino y destaca los
# tres primeros.
# Autor: Moisés Francisco Guzmán Proaño
# Requiere: data/processed/bce_exportaciones_destino.rds
# Guarda:   outputs/figures/73_exportaciones-destino-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_exportaciones_destino.R
#   Rscript scripts/plots/plot_73_bce_exportaciones_destino.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "forcats", "ggplot2", "ragg"))

data_path <- "data/processed/bce_exportaciones_destino.rds"
out_path <- "outputs/figures/73_exportaciones-destino-ecuador.png"
spec <- house_spec("portrait")

exportaciones <- readRDS(data_path)$data |>
  mutate(
    pais = if_else(pais == "República Popular China", "China", pais),
    pais = fct_reorder(pais, millones_usd),
    destacado = rank(-millones_usd) <= 3
  )

part_top3 <- exportaciones |>
  filter(destacado) |>
  summarise(participacion = sum(participacion)) |>
  pull(participacion) |>
  round()

title_txt <- wrap_title_house(
  paste0("Tres países concentran el ", part_top3, "% de las exportaciones de Ecuador")
)
subtitle_txt <- wrap_subtitle_house(
  "Exportaciones por país de destino, Ecuador, 2025 (millones de dólares FOB)"
)
caption_txt <- wrap_caption_house(
  paste(
    "Fuente: Banco Central del Ecuador (BCE), Información Estadística Mensual,",
    "cuadro 3.1.4, enero a diciembre de 2025.",
    "Elaboración: Moisés Guzmán Proaño para El Quantificador de Laboratorio",
    "LIDE.",
    "Nota: incluye reexportaciones. Solo aparecen los países que el BCE",
    "detalla; los demás van en grupos como «Resto de Europa» y cuentan en el",
    "total. El destino es el que se declara al exportar y puede no ser el",
    "final."
  )
)

p_base <- ggplot(
  exportaciones,
  aes(x = millones_usd, y = pais, fill = destacado)
) +
  geom_col(width = 0.72) +
  geom_text(
    aes(label = label_number_intl(accuracy = 1)(millones_usd)),
    hjust = -0.15,
    size = 2.5,
    colour = "grey20"
  ) +
  scale_fill_manual(
    values = c("TRUE" = HOUSE_PRIMARY, "FALSE" = HOUSE_CONTEXT)
  ) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.16))) +
  labs(
    title = title_txt,
    subtitle = subtitle_txt,
    x = NULL,
    y = NULL,
    caption = caption_txt
  ) +
  theme_quantificador() +
  theme(
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = 7),
    axis.line.x = element_blank(),
    axis.ticks = element_blank()
  )

p_final <- house_apply_logo(p_base, "portrait")

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(
  filename = out_path,
  plot = p_final,
  width = spec$width,
  height = spec$height,
  units = "in",
  dpi = spec$dpi,
  device = ragg::agg_png,
  bg = "white"
)
message("Guardado: ", out_path)
