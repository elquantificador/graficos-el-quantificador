# ============================================================
# plot_65_b_senae_juguetes_mes.R
# Importaciones de juguetes por mes de llegada en 2025, desde China y desde
# otros países. Carrusel de Navidad.
# Requiere: data/processed/senae_juguetes.rds
# Guarda:   outputs/figures/65_b_juguetes-importados-mes-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_senae_juguetes.R
#   Rscript scripts/plots/plot_65_b_senae_juguetes_mes.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg"))

out_path <- "outputs/figures/65_b_juguetes-importados-mes-ecuador.png"

juguetes <- readRDS("data/processed/senae_juguetes.rds")
colores <- c("China" = HOUSE_PRIMARY, "Otros países" = HOUSE_CONTEXT)
meses_cortos <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun", "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")

barras <- juguetes$mensual |>
  dplyr::filter(anio == 2025) |>
  dplyr::mutate(
    millones = fob / 1e6,
    origen = factor(origen, levels = c("Otros países", "China"))
  )

# Total de cada mes, para la etiqueta sobre la barra, y peso de julio a
# noviembre en el año.

totales <- barras |>
  dplyr::summarise(millones = sum(millones, na.rm = FALSE), .by = mes)
parte_jul_nov <- sum(totales$millones[totales$mes %in% 7:11]) / sum(totales$millones)
parte_china <- juguetes$anual$parte_china[juguetes$anual$anio == 2025]
llave_y <- max(totales$millones) + 1.6

title_text <- "Los juguetes importados llegan entre julio y noviembre, y 3 de cada 4 vienen de China"
subtitle_text <- "Importaciones de juguetes por mes de llegada a Ecuador en 2025, en millones de dólares (FOB)"
caption_text <- wrap_caption_house(paste(
  "Fuente: Servicio Nacional de Aduana del Ecuador (SENAE), registros de importaciones aduaneras, régimen general, 2025.",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE.",
  "Nota: Juguetes son la subpartida arancelaria 9503 (triciclos, muñecas, trenes,",
  "rompecabezas y demás juguetes), importados a consumo. El mes es el de ingreso de la",
  "declaración aduanera. FOB es el valor de la mercadería sin flete ni seguro.",
  "En 2025 entraron juguetes por",
  paste0(format(round(sum(totales$millones), 1), decimal.mark = ","), " millones de dólares;"),
  paste0(percent_intl(parte_china, accuracy = 1), " vino de China.")
))

p_base <- ggplot(barras, aes(x = mes, y = millones, fill = origen)) +
  geom_col(width = 0.72) +
  geom_text(
    data = totales,
    aes(x = mes, y = millones + 0.35, label = format(round(millones, 1), decimal.mark = ",")),
    inherit.aes = FALSE, size = 2.6, colour = "grey20", vjust = 0
  ) +
  annotate(
    "segment",
    x = 6.6, xend = 11.4, y = llave_y, yend = llave_y,
    colour = "grey30", linewidth = 0.4
  ) +
  annotate(
    "segment",
    x = c(6.6, 11.4), xend = c(6.6, 11.4), y = llave_y, yend = llave_y - 0.4,
    colour = "grey30", linewidth = 0.4
  ) +
  annotate(
    "text",
    x = 9, y = llave_y + 0.35,
    label = paste0(percent_intl(parte_jul_nov, accuracy = 1), " del año llega en estos cinco meses"),
    size = 3, colour = "grey20", vjust = 0
  ) +
  annotate(
    "text",
    x = 0.6, y = c(12.2, 11.2), hjust = 0, size = 3, fontface = "bold",
    label = c("Desde China", "Desde otros países"),
    colour = c(HOUSE_PRIMARY, "grey45")
  ) +
  scale_fill_manual(values = colores) +
  scale_x_continuous(breaks = 1:12, labels = meses_cortos, expand = expansion(add = 0.4)) +
  scale_y_continuous(
    labels = label_number_intl(accuracy = 1),
    breaks = seq(0, 12, by = 2),
    expand = expansion(mult = c(0, 0.02))
  ) +
  coord_cartesian(ylim = c(0, llave_y + 1.3), clip = "off") +
  labs(
    title = wrap_title_house(title_text),
    subtitle = wrap_subtitle_house(subtitle_text),
    caption = caption_text,
    x = NULL,
    y = "Millones de dólares"
  ) +
  theme_quantificador()

# El logo se apoya en el eje horizontal, en el margen derecho, lejos de los datos.

p_final <- add_logo(p_base, y = 0.187)

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(out_path, plot = p_final, width = 4, height = 5, dpi = 300, device = ragg::agg_png)
message("Guardado: ", out_path)
