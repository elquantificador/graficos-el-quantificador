# ============================================================
# plot_enemdu_empleo_formal_informal_crecimiento.R
# Gráfico de borrador: aportes al crecimiento interanual del
# empleo por sector, diciembre 2008-2025, a partir del tabulado
# agregado de la ENEMDU.
# Requiere: outputs/tables/draft_empleo_formal_informal_crecimiento_ecuador.csv
# Guarda:   outputs/figures/draft_empleo-formal-informal-crecimiento-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_enemdu_empleo_formal_informal_crecimiento.R
#   Rscript scripts/plots/plot_enemdu_empleo_formal_informal_crecimiento.R
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "tidyr", "tibble", "ggplot2", "scales", "readr", "ragg"))

in_path <- "outputs/tables/draft_empleo_formal_informal_crecimiento_ecuador.csv"
out_path <- "outputs/figures/draft_empleo-formal-informal-crecimiento-ecuador.png"

if (!file.exists(in_path)) {
  stop(
    "Falta la tabla agregada en '", in_path, "'. ",
    "Este gráfico de borrador se construye solo con datos agregados; ",
    "no lee microdatos.",
    call. = FALSE
  )
}

tabla <- readr::read_csv(in_path, show_col_types = FALSE)

columnas_aporte <- c(
  "aporte_formal_pp",
  "aporte_informal_pp",
  "aporte_domestico_pp",
  "aporte_no_clasificado_pp"
)
columnas_requeridas <- c("anio", "crecimiento_total_pct", columnas_aporte)
columnas_faltantes <- setdiff(columnas_requeridas, names(tabla))
if (length(columnas_faltantes) > 0) {
  stop(
    "Faltan columnas en la tabla agregada: ",
    paste(columnas_faltantes, collapse = ", "),
    call. = FALSE
  )
}

tabla <- tabla |>
  dplyr::mutate(anio = as.numeric(anio))

if (!2025 %in% tabla$anio) {
  warning("La tabla agregada no incluye 2025.", call. = FALSE)
}

etiquetas_sector <- c(
  "aporte_formal_pp" = "Formal",
  "aporte_informal_pp" = "Informal",
  "aporte_domestico_pp" = "Servicio doméstico",
  "aporte_no_clasificado_pp" = "No clasificado"
)
colores_sector <- c(
  "Formal" = "#146C94",
  "Informal" = "#D95F02",
  "Servicio doméstico" = "#7570B3",
  "No clasificado" = HOUSE_CONTEXT
)

barras <- tabla |>
  dplyr::select(anio, dplyr::all_of(columnas_aporte)) |>
  tidyr::pivot_longer(
    cols = dplyr::all_of(columnas_aporte),
    names_to = "sector",
    values_to = "aporte_pp"
  ) |>
  dplyr::mutate(
    sector = factor(
      sector,
      levels = names(etiquetas_sector),
      labels = unname(etiquetas_sector)
    )
  ) |>
  dplyr::filter(!is.na(aporte_pp))

totales <- tabla |>
  dplyr::filter(!is.na(crecimiento_total_pct)) |>
  dplyr::transmute(anio = as.numeric(anio), crecimiento_total_pct)

fmt_num <- function(x, digits = 1) {
  format(
    round(x, digits),
    decimal.mark = ",",
    nsmall = digits,
    trim = TRUE
  )
}

# Titular descriptivo: contrasta los aportes de 2025 y cierra con el
# crecimiento total. No afirma significancia estadística.
fila_2025 <- tabla |> dplyr::filter(anio == 2025)
if (nrow(fila_2025) == 1) {
  verbo_formal <- if (fila_2025$aporte_formal_pp >= 0) "sumó" else "restó"
  verbo_informal <- if (fila_2025$aporte_informal_pp >= 0) "sumó" else "restó"
  titulo <- sprintf(
    "En 2025 el empleo formal %s %s puntos, el informal %s %s y el total creció %s %%",
    verbo_formal,
    fmt_num(abs(fila_2025$aporte_formal_pp)),
    verbo_informal,
    fmt_num(abs(fila_2025$aporte_informal_pp)),
    fmt_num(fila_2025$crecimiento_total_pct, 2)
  )
} else {
  titulo <- "Aportes al crecimiento del empleo por sector, 2025"
}

autor <- "Joselin Amanda Palma Gavilanes para El Quantificador de Laboratorio LIDE"
caption_txt <- paste0(
  "Fuente: Instituto Nacional de Estadística y Censos (INEC), Encuesta Nacional ",
  "de Empleo, Desempleo y Subempleo (ENEMDU), tabulados laborales de ",
  "diciembre, 2007 a 2025. ",
  "Elaboración: ", autor, ". ",
  "Nota: empleo por sector = participación nacional × empleo total del mismo ",
  "diciembre. Los aportes son puntos porcentuales del empleo total del año ",
  "anterior y suman el crecimiento total, marcado con un punto negro. ",
  "Comparaciones diciembre contra diciembre; la comparabilidad histórica está ",
  "en revisión. El gráfico no evalúa significancia estadística."
)

p_base <- ggplot(
  barras,
  aes(x = anio, y = aporte_pp, fill = sector)
) +
  geom_col(width = 0.72, position = position_stack()) +
  geom_hline(yintercept = 0, colour = "grey45", linewidth = 0.3) +
  geom_point(
    data = totales,
    aes(x = anio, y = crecimiento_total_pct),
    inherit.aes = FALSE,
    shape = 21,
    fill = "grey10",
    colour = "white",
    stroke = 0.4,
    size = 1.6
  ) +
  scale_fill_manual(values = colores_sector, name = NULL) +
  scale_x_continuous(
    breaks = seq(2009, 2025, by = 2),
    limits = c(2007.4, 2025.6),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_continuous(
    labels = label_number_intl(accuracy = 0.1),
    expand = expansion(mult = c(0.06, 0.14))
  ) +
  labs(
    title = wrap_title_house(titulo),
    subtitle = wrap_subtitle_house(
      paste0(
        "Aporte de cada sector al crecimiento interanual del empleo, ",
        "Ecuador, diciembre de 2008 a 2025 (puntos porcentuales)"
      )
    ),
    x = NULL,
    y = "Puntos porcentuales",
    caption = wrap_caption_house(caption_txt)
  ) +
  theme_quantificador() +
  theme(
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(size = 6.5, colour = "grey20"),
    legend.key.size = grid::unit(0.28, "cm"),
    legend.spacing.x = grid::unit(0.08, "cm"),
    legend.box.margin = margin(t = 0, r = 0, b = -2, l = 0)
  ) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE))

p_final <- add_logo(p_base, y = 0.28)

dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)
ggsave(
  out_path,
  plot = p_final,
  width = 4,
  height = 5,
  dpi = 300,
  device = ragg::agg_png,
  bg = "white"
)
message("Guardado: ", out_path)
