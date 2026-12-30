# ============================================================
# plot_70_reess_enemdu_crecimiento.R
# Grafica cinco series de personas con empleo.
# Requiere: data/processed/reess_enemdu_crecimiento.rds
# Guarda:   outputs/figures/70_niveles-empleo-reess-enemdu-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_70_reess_enemdu_crecimiento.R
# ============================================================
source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg"))

datos <- readRDS("data/processed/reess_enemdu_crecimiento.rds") |>
  filter(serie != "Plazas registradas (REESS)", fecha <= as.Date("2026-10-01"))
datos$serie <- factor(datos$serie, levels = c(
  "Personas registradas (REESS)", "ENEMDU ajustada (experimental)", "Aportan al IESS (ENEMDU)",
  "Empleo adecuado (ENEMDU)", "Sector formal (ENEMDU)"
))
ultimo <- datos |> group_by(serie) |> filter(fecha == max(fecha)) |> ungroup()
etiquetas <- ultimo |>
  mutate(posicion = valor / 1e6 + if_else(serie == "Personas registradas (REESS)", -0.025, 0.015))
colores <- setNames(HOUSE_CATEGORICAL[1:5], levels(datos$serie))
trazos <- setNames(c("solid", "dashed", "dotdash", "longdash", "twodash"), levels(datos$serie))
pie <- wrap_caption_house(paste(
  "Fuente: INEC, REESS octubre 2026 y ENEMDU, microdatos mensuales y tabulados 2026.",
  "Elaboración: El Quantificador.",
  "Nota: ajuste experimental: excluye aportantes voluntarios y aproxima al representante",
  "campesino con el jefe de hogar. La ENEMDU es una encuesta y tiene error muestral;",
  "el REESS usa registros. Las categorías pueden superponerse. REESS 2025 es semidefinitivo",
  "hasta noviembre y provisional desde diciembre."
))

base <- ggplot(datos, aes(fecha, colour = serie, linetype = serie)) +
  scale_colour_manual(values = colores, drop = FALSE) +
  scale_linetype_manual(values = trazos, drop = FALSE) +
  scale_x_date(breaks = as.Date(c("2025-01-01", "2025-07-01", "2026-01-01", "2026-07-01", "2026-10-01")),
               labels = c("ene 25", "jul 25", "ene 26", "jul 26", "oct 26"),
               expand = expansion(mult = c(0.01, 0.03))) +
  labs(x = NULL, colour = NULL, linetype = NULL, caption = pie) +
  theme_quantificador() +
  theme(legend.position = "top", legend.justification = "left",
        legend.text = element_text(size = 7), legend.key.width = grid::unit(0.7, "lines")) +
  guides(colour = guide_legend(ncol = 2, byrow = TRUE))

p_nivel <- base +
  geom_line(aes(y = valor / 1e6), linewidth = 0.6) +
  geom_point(data = ultimo, aes(y = valor / 1e6), size = 1.5) +
  geom_text(
    data = etiquetas,
    aes(x = as.Date("2026-10-15"), y = posicion,
        label = paste0(format(round(valor / 1e6, 2), nsmall = 2, decimal.mark = ","),
                       "\nOct. 26")),
    hjust = 0, size = 2.8, lineheight = 0.9, show.legend = FALSE
  ) +
  scale_colour_manual(values = colores, labels = c("REESS: registrado", "ENEMDU: ajustada", "ENEMDU: aporta al IESS", "ENEMDU: adecuado", "ENEMDU: sector formal")) +
  scale_linetype_manual(values = trazos, labels = c("REESS: registrado", "ENEMDU: ajustada", "ENEMDU: aporta al IESS", "ENEMDU: adecuado", "ENEMDU: sector formal")) +
  scale_x_date(breaks = as.Date(c("2025-01-01", "2025-07-01", "2026-01-01", "2026-07-01", "2026-10-01")),
               labels = c("ene 25", "jul 25", "ene 26", "jul 26", "oct 26"),
               expand = expansion(mult = c(0.01, 0.22))) +
  scale_y_continuous(labels = label_number_intl(accuracy = 0.1)) +
  labs(title = wrap_title_house("El empleo del REESS se mueve muy diferente a los resultados de la ENEMDU"),
       subtitle = wrap_subtitle_house("Personas, en millones; enero de 2025 a octubre de 2026"),
       y = "Millones de personas")

out_path <- "outputs/figures/70_niveles-empleo-reess-enemdu-ecuador.png"
ggsave(out_path, add_logo(p_nivel), width = 4, height = 5, dpi = 300, device = ragg::agg_png, bg = "white")
message("Guardado: ", out_path)
