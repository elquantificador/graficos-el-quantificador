# ============================================================
# plot_66_d_anio_viejo_precios_altura.R
# Barras de rango: precio publicado de un monigote según su altura, en
# diciembre de 2025. Solo entran los precios cuya nota da la medida.
# Requiere: data/processed/anio_viejo_precios.rds
# Guarda:   outputs/figures/66_d_precio-monigotes-altura-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_anio_viejo_precios.R
#   Rscript scripts/plots/plot_66_d_anio_viejo_precios_altura.R
# ============================================================

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "forcats", "ggplot2", "ragg", "scales", "stringr"))

# 1. Read inputs ----

precios <- readRDS("data/processed/anio_viejo_precios.rds")
con_medida <- precios$con_medida

# 2. Prepare data ----

por_altura <- precios$por_altura |>
  mutate(
    altura = forcats::fct_rev(altura),
    etiqueta = case_when(
      altura == "4 a 5 m" ~ str_c("$", minimo, " a más de $", maximo),
      minimo == maximo ~ str_c("$", minimo),
      .default = str_c("$", minimo, " a $", maximo)
    )
  )

# 3. Build chart ----

title_raw <- "Un año viejo de 1 metro costó hasta $20, y uno de 2 metros, hasta $80"
subtitle_raw <- str_c(
  "Precio de un monigote según su altura, en dólares, publicado por la prensa ",
  "de Ecuador en diciembre de 2025"
)
caption_raw <- str_c(
  "Fuente: El Universo, Primicias y El Mercurio, diciembre de 2025. ",
  "Elaboración: Daniel Sánchez Pazmiño para El Quantificador de Laboratorio ",
  "LIDE. Nota: son ", nrow(con_medida), " precios publicados con su altura: ", sum(con_medida$ciudad == "Guayaquil"), " de Guayaquil, ",
  sum(con_medida$ciudad == "Quito"), " de Quito y ",
  sum(con_medida$ciudad == "Cuenca"), " de Cuenca. Los dan vendedores y ",
  "medios, y no son una muestra. No incluye caretas."
)

p_base <- ggplot(por_altura, aes(y = altura)) +
  geom_segment(
    aes(x = minimo, xend = maximo, yend = altura),
    linewidth = 4, lineend = "round", colour = HOUSE_PRIMARY
  ) +
  geom_point(
    data = filter(por_altura, minimo == maximo),
    aes(x = minimo), size = 3.4, colour = HOUSE_PRIMARY
  ) +
  geom_text(
    aes(
      x = if_else(altura == "4 a 5 m", minimo - 20, maximo + 20),
      label = etiqueta,
      hjust = if_else(altura == "4 a 5 m", 1, 0)
    ),
    size = 3, colour = "grey20"
  ) +
  scale_x_continuous(
    limits = c(0, 500), breaks = seq(0, 500, 100),
    labels = label_dollar_intl(accuracy = 1),
    expand = expansion(mult = c(0.02, 0.03))
  ) +
  labs(
    title = wrap_title_house(title_raw),
    subtitle = wrap_subtitle_house(subtitle_raw),
    x = "Precio en dólares", y = NULL,
    caption = wrap_caption_house(caption_raw)
  ) +
  theme_quantificador() +
  theme(
    axis.text.y = element_text(hjust = 0),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank()
  )

# 4. Write outputs ----

png_path <- "outputs/figures/66_d_precio-monigotes-altura-ecuador.png"
spec <- house_spec("portrait")

ggsave(
  png_path,
  house_apply_logo(p_base, "portrait", x = 0.88, y = 0.89),
  width = spec$width, height = spec$height, units = "in",
  dpi = spec$dpi, device = agg_png, bg = "white"
)

message("Guardado: ", png_path)
