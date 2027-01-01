# ============================================================
# plot_74_sngr_hectareas_perdidas.R
# Grafica las hectáreas de cultivos perdidas por las lluvias de El Niño en
# cada provincia, con Guayas resaltada.
# Requiere: data/processed/sngr_hectareas_perdidas.rds
# Guarda:   outputs/figures/74_el-nino-hectareas-perdidas-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_sngr_hectareas_perdidas.R
#   Rscript scripts/plots/plot_74_sngr_hectareas_perdidas.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "stringr"))

out_path <- "outputs/figures/74_el-nino-hectareas-perdidas-ecuador.png"
spec <- house_spec("portrait")

sngr <- readRDS("data/processed/sngr_hectareas_perdidas.rds")

meses <- c(
  "enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
  "agosto", "septiembre", "octubre", "noviembre", "diciembre"
)
fecha <- as.Date(sngr$corte)
fecha_corte <- paste(
  as.integer(format(fecha, "%d")), "de", meses[as.integer(format(fecha, "%m"))],
  "de", format(fecha, "%Y")
)

hectareas <- sngr$data |>
  mutate(
    es_guayas = grupo == "Guayas",
    es_otras = str_starts(grupo, "Otras"),
    nombre = reorder(
      if_else(es_otras, str_replace(grupo, " provincias", "\nprovincias"), grupo),
      if_else(es_otras, -1, hectareas)
    ),
    color = if_else(es_guayas, HOUSE_PRIMARY, HOUSE_CONTEXT),
    color_texto = if_else(es_guayas, HOUSE_PRIMARY, "grey30"),
    parte_txt = if_else(
      parte < 0.01,
      "menos de 1%",
      percent_intl(parte, accuracy = 1)
    ),
    etiqueta = str_c(
      label_number_intl(accuracy = 1)(hectareas), " (", parte_txt, ")"
    )
  )

# Si Guayas baja de la mitad con un SitRep nuevo, el título cambia solo.

parte_guayas <- hectareas$parte[hectareas$es_guayas]
cierre_titulo <- if_else(
  parte_guayas > 0.5,
  "más de la mitad en Guayas",
  "casi la mitad en Guayas"
)

p_base <- ggplot(hectareas, aes(x = hectareas, y = nombre)) +
  geom_col(aes(fill = color), width = 0.62) +
  geom_text(
    aes(label = etiqueta, colour = color_texto),
    hjust = -0.08,
    size = 3,
    fontface = "bold"
  ) +
  scale_fill_identity() +
  scale_colour_identity() +
  scale_x_continuous(
    labels = label_number_intl(accuracy = 1),
    breaks = seq(0, 20000, by = 5000),
    expand = expansion(mult = c(0, 0.6))
  ) +
  labs(
    title = wrap_title_house(
      paste0(
        "El Niño ya destruyó ", label_number_intl(accuracy = 1)(sngr$total),
        " hectáreas de cultivos, ", cierre_titulo
      )
    ),
    subtitle = wrap_subtitle_house(
      paste0(
        "Hectáreas perdidas por las lluvias, por provincia, Ecuador, del ",
        "29 de agosto al ", fecha_corte
      )
    ),
    caption = wrap_caption_house(
      paste0(
        "Fuente: Secretaría Nacional de Gestión de Riesgos (SNGR), informe de ",
        "situación (SitRep) No. ", sngr$sitrep, ", corte al ", fecha_corte, ". ",
        "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de ",
        "Laboratorio LIDE. ",
        "Nota: los porcentajes son sobre el total nacional de hectáreas ",
        "perdidas. No incluye las hectáreas afectadas, que el informe cuenta ",
        "aparte. Las cifras cambian con cada informe."
      )
    ),
    x = NULL,
    y = NULL
  ) +
  theme_quantificador() +
  theme(
    plot.title = element_text(lineheight = 1.05, margin = margin(b = 7)),
    plot.subtitle = element_text(margin = margin(b = 10)),
    axis.ticks.y = element_blank()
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
