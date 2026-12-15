# ============================================================
# plot_enemdu_empleo_sector_creacion.R
# Barras horizontales: qué porcentaje de los empleos creados en un año
# (diciembre contra diciembre) le corresponde a cada tipo de empleo
# (formal, informal, servicio doméstico, no clasificado).
# Requiere: data/processed/enemdu_empleo_sector_creacion.rds
# Guarda:   outputs/figures/draft_empleo-creado-tipo-ecuador.png
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/plots/plot_enemdu_empleo_sector_creacion.R
#
# Para otro año, cambia `chart_year` (por ejemplo, 2026 cuando el INEC
# publique diciembre de 2026) y vuelve a correr el script.
# ============================================================

# 0. Setup ----

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "scales", "ragg"))

chart_year <- 2025
out_path <- "outputs/figures/draft_empleo-creado-tipo-ecuador.png"

# 1. Read inputs ----

result <- readRDS("data/processed/enemdu_empleo_sector_creacion.rds")

# 2. Prepare data ----

plot_data <- result |>
  filter(anio == chart_year)

# 3. Build chart ----

title_raw <- paste0("Así se repartieron los empleos creados en ", chart_year)
subtitle_raw <- paste0(
  "Porcentaje de los empleos creados, por tipo de empleo, de diciembre de ",
  chart_year - 1, " a diciembre de ", chart_year
)
caption_raw <- paste0(
  "Fuente: INEC, ENEMDU, tabulados de mercado laboral, hojas «1. Poblaciones» ",
  "y «4. Sectorización del Empleo», diciembre de ", chart_year - 1, " y ",
  chart_year, ". Elaboración: Joselin Palma para El Quantificador de ",
  "Laboratorio LIDE. Nota: el empleo de cada tipo es su participación ",
  "nacional por el empleo total del mismo diciembre. El 100 % se reparte ",
  "entre los tipos de empleo que ganaron empleo en el año; los que ",
  "perdieron empleo quedan en 0 %."
)

p_base <- ggplot(
  plot_data,
  aes(x = reorder(sector, participacion_creacion), y = participacion_creacion)
) +
  geom_col(width = 0.55, fill = HOUSE_PRIMARY) +
  geom_text(
    aes(label = percent_intl(participacion_creacion, accuracy = 1)),
    hjust = -0.10, vjust = 0.5, size = 3
  ) +
  scale_y_continuous(
    labels = label_percent_intl(accuracy = 1),
    breaks = seq(0, 1, by = 0.25),
    expand = expansion(mult = c(0, 0.18))
  ) +
  coord_flip(clip = "off") +
  labs(
    title = wrap_title_house(title_raw),
    subtitle = wrap_subtitle_house(subtitle_raw),
    x = NULL,
    y = "Porcentaje de los empleos creados",
    caption = wrap_caption_house(caption_raw)
  ) +
  theme_quantificador() +
  theme(
    axis.text.y = element_text(hjust = 0),
    plot.margin = margin(14, 36, 14, 16)
  )

# 4. Write outputs ----

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

spec <- house_spec("portrait")
p_final <- house_apply_logo(p_base, "portrait", x = 0.88, y = 0.86)

ggsave(
  out_path, p_final,
  width = spec$width, height = spec$height, units = "in",
  dpi = spec$dpi, device = ragg::agg_png, bg = "white"
)
message("Guardado: ", out_path)
