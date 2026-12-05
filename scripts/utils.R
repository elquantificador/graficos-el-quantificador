# ============================================================
# utils.R — Funciones compartidas para los gráficos de
#            El Quantificador
# Usar con: source("scripts/utils.R")  (desde la raíz del proyecto)
# ============================================================

source("scripts/packages.R")
ensure_packages(c("ggplot2", "cowplot", "stringr", "png"))

# ---- Constantes ----
LOGO_PATH <- "quantificador.png"
HOUSE_TITLE_SIZE_PT <- 12.5
HOUSE_SUBTITLE_SIZE_PT <- 9
HOUSE_CAPTION_SIZE_PT <- 6.5
HOUSE_TITLE_WRAP_WIDTH <- 38

# Paleta común con el sitio (THEME en observable-viz.js del repo
# quantificador). La guía de uso está en HOUSE_STYLE.md, sección Colors.
HOUSE_PRIMARY <- "#146C94"
HOUSE_CATEGORICAL <- c(
  "#146C94", "#D95F02", "#7570B3", "#1B9E77",
  "#A8363D", "#B8860B", "#E7298A", "#A6761D"
)
HOUSE_CONTEXT <- "#C5CDD5"
HOUSE_SEQUENTIAL <- c("#E3EEF5", "#B5D3E3", "#7FB0CC", "#3F86AD", "#146C94", "#0B4A66")
HOUSE_DIVERGING <- c("#A8363D", "#D99A9E", "#EFEFEF", "#8FB8CF", "#146C94")
HOUSE_FIXED_COLORS <- c(Hombre = "#146C94", Mujer = "#D95F02", Ecuador = "#146C94")

house_wrap_width <- function(text_size_pt,
                             reference_width = HOUSE_TITLE_WRAP_WIDTH,
                             reference_size_pt = HOUSE_TITLE_SIZE_PT) {
  round(reference_width * reference_size_pt / text_size_pt)
}

HOUSE_SUBTITLE_WRAP_WIDTH <- house_wrap_width(HOUSE_SUBTITLE_SIZE_PT)
HOUSE_CAPTION_WRAP_WIDTH <- house_wrap_width(HOUSE_CAPTION_SIZE_PT)
HOUSE_SUBTITLE_WRAP_WIDTH <- 60
HOUSE_CAPTION_WRAP_WIDTH <- round(
  HOUSE_SUBTITLE_WRAP_WIDTH * HOUSE_SUBTITLE_SIZE_PT / HOUSE_CAPTION_SIZE_PT
)

#' Especificación del lienzo estándar de la casa
#'
#' Se mantiene el argumento `orientation` solo por compatibilidad con scripts
#' antiguos, pero el repositorio ya no genera variantes apaisadas.
house_spec <- function(orientation = "portrait") {
  list(
    orientation   = "portrait",
    width         = 4,
    height        = 5,
    dpi           = 300,
    dir           = "outputs/figures",
    title_wrap    = HOUSE_TITLE_WRAP_WIDTH,
    subtitle_wrap = HOUSE_SUBTITLE_WRAP_WIDTH,
    caption_wrap  = HOUSE_CAPTION_WRAP_WIDTH,
    logo_y        = 0.28
  )
}

#' Aplica el logo con la configuración estándar de la casa
house_apply_logo <- function(plot, orientation = "portrait", ...) {
  add_logo(plot, ...)
}

#' Conserva la ruta histórica de salida
house_out_path <- function(portrait_path, orientation = "portrait") {
  portrait_path
}

# ---- Tema base ----
#' Tema ggplot2 compartido para todos los gráficos de El Quantificador
#'
#' @param orientation argumento retenido solo por compatibilidad
theme_quantificador <- function(orientation = "portrait") {
  base_margin <- margin(6, 36, 6, 16)
  theme_classic() +
    theme(
      axis.text             = element_text(colour = "grey20", size = 7.5),
      axis.title.x          = element_text(size = 7, margin = margin(t = 8, r = 0, b = 0, l = 0), hjust = 0),
      axis.title.y          = element_text(size = 7, margin = margin(r = 6), hjust = 1),
      plot.title            = element_text(colour = "grey20", size = 12.5, face = "bold", hjust = 0),
      plot.subtitle         = element_text(colour = "grey30", size = 9, lineheight = 1.1, hjust = 0),
      plot.caption          = element_text(colour = "grey30", size = 6.5, lineheight = 1.1, hjust = 0,
                                           margin = margin(t = 6, r = 0, b = 0, l = 0)),
      axis.line             = element_line(colour = "grey60"),
      legend.position       = "none",
      panel.grid            = element_blank(),
      plot.margin           = base_margin,
      plot.title.position   = "plot",
      plot.caption.position = "plot"
    )
}

# ---- Tema para gráficos de género/mujeres ----
#' Variante de tema para gráficos de estadísticas de mujeres (paleta morada)
theme_women <- function() {
  theme_bw() +
    theme(
      panel.grid             = element_blank(),
      panel.border           = element_blank(),
      plot.caption           = element_text(hjust = 0, size = 6.5,
                                            colour = "grey30", lineheight = 1.1,
                                            margin = margin(t = 6, r = 0, b = 0, l = 0)),
      legend.background      = element_blank(),
      legend.box.background  = element_blank(),
      text                   = element_text(color = "black", family = "sans"),
      axis.ticks.x           = element_blank(),
      axis.ticks.y           = element_line(color = "black"),
      axis.line.x            = element_line(color = "black"),
      axis.line.y            = element_line(color = "black"),
      plot.title             = element_text(colour = "grey20", size = 12.5, face = "bold", hjust = 0),
      plot.subtitle          = element_text(colour = "grey30", size = 9, lineheight = 1.1, hjust = 0,
                                            margin = margin(b = 8)),
      axis.text              = element_text(size = 7.5),
      axis.title.x           = element_text(size = 7, margin = margin(t = 8, r = 0, b = 0, l = 0), hjust = 0),
      axis.title.y           = element_text(size = 7, margin = margin(r = 6), hjust = 1),
      plot.margin            = margin(14, 36, 4, 16),
      plot.title.position    = "plot",
      plot.caption.position  = "plot"
    )
}

# ---- Formatters ----
#' Intl-style number formatter with decimal comma and thousands point
label_number_intl <- function(...) {
  scales::label_number(big.mark = ".", decimal.mark = ",", ...)
}

#' Intl-style percent formatter with decimal comma
label_percent_intl <- function(...) {
  scales::label_percent(decimal.mark = ",", ...)
}

#' Intl-style dollar formatter with decimal comma and thousands point
label_dollar_intl <- function(...) {
  scales::label_dollar(big.mark = ".", decimal.mark = ",", ...)
}

#' Intl-style inline percent text
percent_intl <- function(x, ...) {
  scales::percent(x, decimal.mark = ",", ...)
}

# ---- Text wrapping ----
#' Envuelve titulos usando el ancho visual de referencia de la casa
wrap_title_house <- function(text, width = HOUSE_TITLE_WRAP_WIDTH) {
  stringr::str_wrap(text, width = width)
}

#' Envuelve subtitulos para que coincidan visualmente con el ancho del titulo
wrap_subtitle_house <- function(text, width = HOUSE_SUBTITLE_WRAP_WIDTH) {
  stringr::str_wrap(text, width = width)
}

#' Envuelve captions para que coincidan visualmente con el ancho del titulo
wrap_caption_house <- function(text, width = HOUSE_CAPTION_WRAP_WIDTH) {
  stringr::str_wrap(text, width = width)
}

# ---- Logo overlay ----
#' Superpone el logo sobre un ggplot usando cowplot
#' @param plot      Un objeto ggplot
#' @param logo_path Ruta al archivo de imagen del logo
#' @param x, y      Posición de la esquina inferior-izquierda del logo (fracción 0–1)
#' @param width, height Tamaño del logo (fracción del área del gráfico)
add_logo <- function(plot,
                     logo_path = LOGO_PATH,
                     x = 0.88, y = 0.28,
                     width = 0.09, height = 0.09) {
  logo_layer <- if (requireNamespace("magick", quietly = TRUE)) {
    draw_image(logo_path, x = x, y = y, width = width, height = height)
  } else {
    logo_img <- png::readPNG(logo_path)
    draw_grob(
      grid::rasterGrob(logo_img, interpolate = TRUE),
      x = x, y = y, width = width, height = height
    )
  }

  ggdraw() +
    theme(
      plot.background = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA)
    ) +
    draw_plot(plot, x = 0, y = 0, width = 1, height = 1) +
    logo_layer
}
