# ============================================================
# plot_65_c_inec_ipc_juguetes.R
# Precio de los juegos y juguetes frente a los precios en general, diciembre
# 2014 a junio 2026 (índice, diciembre 2014 = 100). Carrusel de Navidad.
# Requiere: data/processed/inec_ipc_juguetes.rds
# Guarda:   outputs/figures/65_c_precio-juguetes-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_inec_ipc_juguetes.R
#   Rscript scripts/plots/plot_65_c_inec_ipc_juguetes.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg"))

out_path <- "outputs/figures/65_c_precio-juguetes-ecuador.png"

ipc <- readRDS("data/processed/inec_ipc_juguetes.rds")$ipc_juguetes
colores <- c("Juegos y juguetes" = HOUSE_CATEGORICAL[1], "IPC general" = HOUSE_CATEGORICAL[2])

ultimo <- dplyr::filter(ipc, fecha == max(fecha))
cambio <- setNames(ultimo$indice_2014 - 100, ultimo$serie)

# Etiqueta al final de cada línea con el índice de junio de 2026.

etiquetas <- ultimo |>
  dplyr::mutate(
    texto = paste0(
      serie, ": ", trimws(format(round(indice_2014, 1), decimal.mark = ","))
    )
  )

title_text <- paste0(
  "Desde 2014, los juguetes bajaron ", round(-cambio[["Juegos y juguetes"]]),
  "% y los precios en general subieron ", round(cambio[["IPC general"]]), "%"
)
subtitle_text <- "Índice de precios al consumidor nacional, diciembre 2014 = 100, Ecuador, diciembre de 2014 a junio de 2026"
caption_text <- wrap_caption_house(paste(
  "Fuente: INEC (Ecuador), índice de precios al consumidor (IPC), series empalmadas de enero 2005 a junio 2026.",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio LIDE.",
  "Nota: Juegos y juguetes es la clase 0921 del IPC. Cada serie se cambió de base para",
  "que valga 100 en diciembre de 2014. La serie termina en junio de 2026 porque desde",
  "julio el INEC usa una canasta nueva, que suma consolas y videojuegos a esta clase y",
  "no es comparable con la anterior."
))

p_base <- ggplot(ipc, aes(x = fecha, y = indice_2014, colour = serie)) +
  geom_hline(yintercept = 100, colour = "grey75", linewidth = 0.3) +
  geom_line(linewidth = 0.75) +
  geom_point(data = ultimo, size = 1.4) +
  geom_text(
    data = etiquetas,
    aes(label = texto),
    hjust = 1, nudge_y = c(4.5, -4.5)[match(etiquetas$serie, c("IPC general", "Juegos y juguetes"))],
    size = 3, fontface = "bold"
  ) +
  scale_colour_manual(values = colores) +
  scale_x_date(
    breaks = seq(as.Date("2015-01-01"), as.Date("2026-01-01"), by = "2 years"),
    date_labels = "%Y",
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  scale_y_continuous(
    labels = label_number_intl(accuracy = 1),
    breaks = seq(70, 120, by = 10),
    limits = c(68, 122)
  ) +
  labs(
    title = wrap_title_house(title_text),
    subtitle = wrap_subtitle_house(subtitle_text),
    caption = caption_text,
    x = NULL,
    y = "Índice (diciembre 2014 = 100)"
  ) +
  theme_quantificador()

# El logo se apoya en el eje horizontal, en el margen derecho, lejos de los datos.

p_final <- add_logo(p_base, y = 0.163)

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(out_path, plot = p_final, width = 4, height = 5, dpi = 300, device = ragg::agg_png)
message("Guardado: ", out_path)
