# ============================================================
# plot_63_jobs_experiencia_primer_empleo.R
# Grafica cuántas ofertas exigen experiencia: 100 cuadrados para los
# puestos de entrada y una barra para el total de ofertas.
# Requiere: outputs/tables/jobs_experiencia_resumen.csv
# Guarda:   outputs/figures/63_experiencia-primer-empleo-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_63_jobs_experiencia_primer_empleo.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "ragg", "readr", "scales", "tidyr"))

data_path <- "outputs/tables/jobs_experiencia_resumen.csv"
out_path <- "outputs/figures/63_experiencia-primer-empleo-ecuador.png"
spec <- house_spec("portrait")
side_space <- 4 # unidades en blanco a cada lado de los cuadrados

# El resumen lo genera code/analysis/03_headline_experiencia.R del repo
# experiencia-exigida-ofertas; aquí solo se leen sus agregados.
entry_group <- "Puestos de entrada (junior, pasante, auxiliar)"
all_group <- "Todas las ofertas"

category_levels <- c(
  "Exige experiencia",
  "No menciona experiencia",
  "Acepta sin experiencia"
)

category_colours <- c(
  "Exige experiencia" = HOUSE_PRIMARY,
  "No menciona experiencia" = HOUSE_CONTEXT,
  "Acepta sin experiencia" = HOUSE_CATEGORICAL[2]
)

summary_table <- readr::read_csv(data_path, show_col_types = FALSE) |>
  filter(group %in% c(entry_group, all_group)) |>
  transmute(
    group,
    offers_total,
    `Exige experiencia` = share_exigen,
    `No menciona experiencia` = share_no_menciona,
    `Acepta sin experiencia` = share_acepta_sin
  )

entry <- filter(summary_table, group == entry_group)
total <- filter(summary_table, group == all_group)

# Los puestos de entrada se reparten en 100 cuadrados; con 68, 24 y 8 por
# ciento redondeados suman 100, así que cada cuadrado es un punto porcentual.
squares_per_category <- c(
  "Exige experiencia" = round(entry$`Exige experiencia` * 100),
  "No menciona experiencia" = round(entry$`No menciona experiencia` * 100),
  "Acepta sin experiencia" = round(entry$`Acepta sin experiencia` * 100)
)

waffle_data <- tibble(
  category = factor(
    rep(category_levels, times = squares_per_category),
    levels = category_levels
  )
) |>
  mutate(
    position = row_number() - 1,
    x = position %% 10 + 1,
    y = position %/% 10 + 1
  )

# Cada categoría lleva su cifra dentro del bloque que ocupa.
waffle_labels <- tibble(
  category = factor(category_levels, levels = category_levels),
  share = c(
    entry$`Exige experiencia`,
    entry$`No menciona experiencia`,
    entry$`Acepta sin experiencia`
  ),
  x = c(5.5, 5.5, 6.5),
  y = c(3.6, 8.5, 10)
)

bar_data <- tibble(
  category = factor(category_levels, levels = category_levels),
  share = c(
    total$`Exige experiencia`,
    total$`No menciona experiencia`,
    total$`Acepta sin experiencia`
  )
) |>
  mutate(
    xmax = 0.5 + 10 * cumsum(share),
    xmin = xmax - 10 * share,
    xmid = (xmin + xmax) / 2
  )

title_txt <- wrap_title_house(
  "El primer empleo exige haber tenido empleo: 7 de cada 10 puestos de entrada piden experiencia"
)
subtitle_txt <- wrap_subtitle_house(
  "Cada cuadrado es el 1% de las ofertas de puestos de entrada, Ecuador, 10 de diciembre de 2026"
)
caption_txt <- wrap_caption_house(
  paste(
    "Fuente: Multitrabajos, Computrabajo y Mipleo, mediante web scraping de",
    "7.256 ofertas de todas las ocupaciones; Computrabajo es una muestra de",
    "105 ocupaciones.",
    "Elaboración: Daniel Sánchez para El Quantificador de Laboratorio LIDE.",
    "Nota: exige experiencia incluye las ofertas que piden años y las que la",
    "piden sin decir cuántos; no menciona es el resto. Puesto de entrada es el",
    "de nivel junior o trainee del portal, o con pasante, practicante, junior,",
    "auxiliar o ayudante en el título (1.755 ofertas). Los porcentajes pueden",
    "no sumar 100 por redondeo."
  )
)

p_base <- ggplot() +
  geom_tile(
    data = waffle_data,
    aes(x = x, y = y, fill = category),
    width = 0.9,
    height = 0.9
  ) +
  geom_label(
    data = waffle_labels,
    aes(
      x = x,
      y = y,
      label = percent_intl(share, accuracy = 1),
      fill = category
    ),
    size = 4.6,
    fontface = "bold",
    linewidth = 0,
    label.padding = unit(0.22, "lines"),
    label.r = unit(0, "lines"),
    colour = c("white", "grey20", "white"),
    show.legend = FALSE
  ) +
  annotate(
    "text",
    x = 0.5,
    y = -0.9,
    label = "Todas las ofertas (7.256)",
    hjust = 0,
    size = 3,
    fontface = "bold",
    colour = "grey20"
  ) +
  geom_rect(
    data = bar_data,
    aes(xmin = xmin, xmax = xmax, ymin = -2.7, ymax = -1.5, fill = category)
  ) +
  geom_text(
    data = filter(bar_data, share >= 0.05),
    aes(x = xmid, y = -2.1, label = percent_intl(share, accuracy = 1)),
    size = 3,
    fontface = "bold",
    colour = c("white", "grey20")
  ) +
  geom_text(
    data = filter(bar_data, share < 0.05),
    aes(x = xmid, y = -3.1, label = percent_intl(share, accuracy = 1)),
    size = 3,
    fontface = "bold",
    colour = HOUSE_CATEGORICAL[2]
  ) +
  scale_fill_manual(
    values = category_colours,
    breaks = category_levels
  ) +
  # Una unidad mide lo mismo en x y en y, así cada celda es un cuadrado. El
  # margen a cada lado del bloque iguala el ancho del panel al lienzo de
  # 4 x 5 pulgadas; sin él, ggplot centra todo el gráfico y corre el título.
  coord_equal(
    xlim = c(0.5 - side_space, 10.5 + side_space),
    ylim = c(-3.4, 10.6),
    expand = FALSE
  ) +
  labs(
    title = title_txt,
    subtitle = subtitle_txt,
    x = NULL,
    y = NULL,
    fill = NULL,
    caption = caption_txt
  ) +
  theme_quantificador() +
  theme(
    plot.title = element_text(lineheight = 1.05),
    plot.subtitle = element_text(margin = margin(b = 8)),
    axis.line = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    legend.position = "bottom",
    legend.text = element_text(size = 6.5, colour = "grey20"),
    legend.key.size = unit(0.28, "cm"),
    legend.key.spacing.x = unit(0.25, "cm"),
    legend.margin = margin(t = 4, b = 0),
    legend.location = "plot",
    legend.justification = "left"
  )

p_final <- house_apply_logo(p_base, "portrait", y = 0.28)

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
