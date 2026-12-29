# ============================================================
# plot_70_reess_enemdu_crecimiento.R
# Compara el crecimiento interanual del empleo registrado y adecuado.
# Requiere: data/processed/reess_enemdu_crecimiento.rds
# Guarda:   outputs/figures/70_crecimiento-empleo-registrado-adecuado-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_70_reess_enemdu_crecimiento.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg"))

datos <- readRDS("data/processed/reess_enemdu_crecimiento.rds")
ultimo <- datos |> filter(fecha == max(fecha))
colores <- c("Empleo registrado" = HOUSE_CATEGORICAL[1], "Empleo adecuado" = HOUSE_CATEGORICAL[2])

p_base <- ggplot(datos, aes(fecha, crecimiento, colour = serie)) +
  geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.3) +
  geom_line(linewidth = 0.6) +
  geom_point(data = ultimo, size = 1.5) +
  scale_colour_manual(values = colores) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(mult = c(0.01, 0.04))) +
  scale_y_continuous(labels = label_number_intl(accuracy = 1)) +
  labs(
    title = wrap_title_house("El empleo registrado y el adecuado cambian a ritmos distintos"),
    subtitle = wrap_subtitle_house("Variación de personas frente al mismo mes del año anterior (%), Ecuador, enero 2022 a octubre 2026"),
    x = NULL, y = "Variación interanual (%)", colour = NULL,
    caption = wrap_caption_house(paste(
      "Fuente: INEC, REESS octubre 2026 y ENEMDU noviembre 2026.",
      "Elaboración: El Quantificador. Nota: empleo registrado cuenta personas afiliadas al IESS;",
      "empleo adecuado es una estimación de encuesta según ingresos y horas trabajadas.",
      "Las series pueden incluir a las mismas personas y no se suman. Datos REESS de 2025",
      "semidefinitivos y de 2026 provisionales. ENEMDU está sujeta a error de muestreo."
    ))
  ) +
  theme_quantificador() +
  theme(legend.position = "top", legend.justification = "left", legend.text = element_text(size = 7))

p_final <- add_logo(p_base)
out_path <- "outputs/figures/70_crecimiento-empleo-registrado-adecuado-ecuador.png"
ggsave(out_path, p_final, width = 4, height = 5, dpi = 300, device = ragg::agg_png, bg = "white")
message("Guardado: ", out_path)
