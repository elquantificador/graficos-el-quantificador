# ============================================================
# plot_61_a_inec_ipc_quito_ciudades.R
# Inflación anual del IPC en Quito, Guayaquil y Cuenca, enero 2006 a
# octubre 2026. Especial Fiestas de Quito.
# Requiere: data/processed/inec_ipc_quito_ciudades.rds
# Guarda:   outputs/figures/61_a_inflacion-quito-guayaquil-cuenca-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_inec_ipc_quito_ciudades.R
#   Rscript scripts/plots/plot_61_a_inec_ipc_quito_ciudades.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "tibble", "ggplot2", "scales", "ragg"))

out_path <- "outputs/figures/61_a_inflacion-quito-guayaquil-cuenca-ecuador.png"

colores <- c(Quito = "#1F4E8C", Guayaquil = "#E39B3B", Cuenca = "#7FA77F")

inflacion <- readRDS("data/processed/inec_ipc_quito_ciudades.rds")$inflacion |>
  dplyr::filter(ciudad %in% names(colores)) |>
  dplyr::mutate(ciudad = factor(ciudad, levels = rev(names(colores))))

# Quito se dibuja al final para que quede encima de las otras dos líneas.

ultimo <- dplyr::filter(inflacion, fecha == max(fecha))
pico_quito <- inflacion |>
  dplyr::filter(ciudad == "Quito") |>
  dplyr::slice_max(inflacion_anual, n = 1, with_ties = FALSE)

# Leyenda escrita sobre el panel, con el dato de octubre de 2026 de cada
# ciudad, en el espacio libre de la parte superior derecha.

leyenda <- tibble::tibble(
  ciudad = names(colores),
  fecha = as.Date("2016-06-01"),
  y = c(0.088, 0.078, 0.068)
) |>
  dplyr::left_join(
    dplyr::select(ultimo, ciudad, inflacion_anual) |>
      dplyr::mutate(ciudad = as.character(ciudad)),
    by = "ciudad"
  ) |>
  dplyr::mutate(etiqueta = paste0(ciudad, ": ", percent_intl(inflacion_anual, accuracy = 0.1)))

title_text <- "Quito se hizo 63% más caro en 20 años"
subtitle_text <- "Inflación anual en Quito, Guayaquil y Cuenca, enero 2006 a octubre 2026"
caption_text <- wrap_caption_house(paste(
  "Fuente: INEC, IPC, series empalmadas (enero 2005 a junio 2026) y base julio 2025",
  "a junio 2026 = 100 (julio a octubre 2026).",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador.",
  "Nota: La inflación anual es la variación del IPC general de cada ciudad frente al",
  "mismo mes del año anterior. Desde julio de 2026 es un cálculo propio con los",
  "índices del INEC, que publicará esta variación por ciudad desde julio de 2027.",
  "Entre octubre de 2006 y octubre de 2026, los precios subieron 63% en Quito, 61% en",
  "Guayaquil y 69% en Cuenca."
))

p_base <- ggplot(inflacion, aes(x = fecha, y = inflacion_anual, colour = ciudad)) +
  geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.3) +
  geom_line(aes(linewidth = ciudad)) +
  geom_point(data = ultimo, size = 1.3) +
  geom_point(data = pico_quito, size = 1.6) +
  annotate(
    "text",
    x = pico_quito$fecha + 150, y = pico_quito$inflacion_anual,
    label = paste0(percent_intl(pico_quito$inflacion_anual, accuracy = 0.1), " en 2008"),
    colour = colores[["Quito"]], size = 3, hjust = 0
  ) +
  annotate(
    "text",
    x = as.Date("2016-06-01"), y = 0.098, label = "Octubre de 2026",
    colour = "grey30", size = 3, fontface = "bold", hjust = 0
  ) +
  geom_text(
    data = leyenda,
    aes(x = fecha, y = y, label = etiqueta, colour = ciudad),
    size = 3, fontface = "bold", hjust = 0, inherit.aes = FALSE
  ) +
  scale_colour_manual(values = colores) +
  scale_linewidth_manual(values = c(Quito = 0.75, Guayaquil = 0.4, Cuenca = 0.4)) +
  scale_x_date(
    breaks = seq(as.Date("2006-01-01"), as.Date("2026-01-01"), by = "4 years"),
    date_labels = "%Y",
    expand = expansion(mult = c(0.01, 0.03))
  ) +
  scale_y_continuous(
    labels = label_percent_intl(accuracy = 1),
    breaks = seq(-0.04, 0.10, by = 0.02)
  ) +
  coord_cartesian(clip = "off") +
  labs(
    title = wrap_title_house(title_text),
    subtitle = wrap_subtitle_house(subtitle_text),
    caption = caption_text,
    x = NULL,
    y = "Inflación anual"
  ) +
  theme_quantificador()

p_final <- add_logo(p_base)

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(out_path, plot = p_final, width = 4, height = 5, dpi = 300, device = ragg::agg_png)
message("Guardado: ", out_path)
