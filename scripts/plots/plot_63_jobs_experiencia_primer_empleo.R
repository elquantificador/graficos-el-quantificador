# ============================================================
# plot_63_jobs_experiencia_primer_empleo.R
# Grafica cuántos años de experiencia piden los avisos de puestos de
# entrada que dan una cifra, con una llave sobre los que piden 2 o más.
# Requiere: outputs/tables/jobs_experiencia_anios_entrada.csv
# Guarda:   outputs/figures/63_experiencia-primer-empleo-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_63_jobs_experiencia_primer_empleo.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "readr", "scales"))

data_path <- "outputs/tables/jobs_experiencia_anios_entrada.csv"
out_path <- "outputs/figures/63_experiencia-primer-empleo-ecuador.png"
spec <- house_spec("portrait")

# La tabla la genera code/analysis/03_headline_experiencia.R del repo
# experiencia-exigida-ofertas: 747 avisos de entrada que piden una cifra.
years_levels <- c("Menos de 1 año", "1 año", "2 años", "3 años o más")

years_data <- readr::read_csv(data_path, show_col_types = FALSE) |>
  mutate(
    years_group = factor(years_group, levels = years_levels),
    asks_two = years_group %in% c("2 años", "3 años o más")
  )

two_or_more_share <- years_data |>
  filter(asks_two) |>
  summarise(share = sum(share)) |>
  pull(share)

title_txt <- wrap_title_house(
  "Para tu primer empleo, 7 de cada 10 ofertas te piden experiencia previa"
)
subtitle_txt <- wrap_subtitle_house(
  paste(
    "Años exigidos en las ofertas junior, de pasante o de auxiliar que",
    "dan una cifra, Ecuador, 10 de diciembre de 2026"
  )
)
caption_txt <- wrap_caption_house(
  paste(
    "Fuente: Multitrabajos, Computrabajo y Mipleo, mediante web scraping de",
    "7.256 ofertas de todas las ocupaciones; Computrabajo es una muestra de",
    "105 ocupaciones.",
    "Elaboración: Daniel Sánchez para El Quantificador de Laboratorio LIDE.",
    "Nota: de 1.755 ofertas de primer empleo (nivel junior o trainee del",
    "portal, o pasante, practicante, junior, auxiliar o ayudante en el",
    "título), 1.200 exigen experiencia; 747 dan una cifra, y se toma la",
    "primera del texto. Menos de 1 año reúne los pedidos en meses."
  )
)

p_base <- ggplot(years_data, aes(x = years_group, y = share, fill = asks_two)) +
  geom_col(width = 0.72) +
  geom_text(
    aes(label = percent_intl(share, accuracy = 1)),
    vjust = -0.5,
    size = 3,
    fontface = "bold",
    colour = "grey20"
  ) +

  # La llave agrupa los avisos que piden 2 años o más a quien busca su
  # primer empleo.
  annotate(
    "segment",
    x = c(2.62, 2.62, 4.38),
    xend = c(4.38, 2.62, 4.38),
    y = c(0.31, 0.31, 0.31),
    yend = c(0.31, 0.29, 0.29),
    colour = HOUSE_CATEGORICAL[2],
    linewidth = 0.5
  ) +
  annotate(
    "text",
    x = 3.5,
    y = 0.36,
    label = paste0(
      percent_intl(two_or_more_share, accuracy = 1),
      " pide\n2 años o más"
    ),
    lineheight = 0.95,
    size = 3,
    fontface = "bold",
    colour = HOUSE_CATEGORICAL[2]
  ) +
  scale_fill_manual(
    values = c("FALSE" = HOUSE_PRIMARY, "TRUE" = HOUSE_CATEGORICAL[2]),
    guide = "none"
  ) +
  scale_y_continuous(
    labels = label_percent_intl(accuracy = 1),
    limits = c(0, 0.58),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = title_txt,
    subtitle = subtitle_txt,
    x = NULL,
    y = "Porcentaje de las ofertas que dan una cifra",
    caption = caption_txt
  ) +
  theme_quantificador() +
  theme(
    plot.title = element_text(lineheight = 1.05),
    plot.subtitle = element_text(margin = margin(b = 8))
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
