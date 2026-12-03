# ============================================================
# plot_09_wvs_religion_importance.R
# Genera un gráfico de barras horizontales con el porcentaje
# de personas que consideran que la religión es muy importante.
# Requiere: data/processed/wvs_religion_importance.rds
# Guarda:   outputs/figures/09_religion_importancia_sudamerica.png
# ============================================================

source("scripts/utils.R")
source("scripts/packages.R")
ensure_packages(c("dplyr", "ggplot2", "scales", "forcats", "ragg", "stringr"))

data_path <- "data/processed/wvs_religion_importance.rds"
out_path <- "outputs/figures/09_religion_importancia_sudamerica.png"

country_labels_es <- c(
  "Argentina" = "Argentina",
  "Bolivia" = "Bolivia",
  "Brazil" = "Brasil",
  "Chile" = "Chile",
  "Colombia" = "Colombia",
  "Ecuador" = "Ecuador",
  "Peru" = "Perú",
  "Uruguay" = "Uruguay",
  "Venezuela" = "Venezuela"
)

plot_df <- readRDS(data_path) |>
  mutate(country_es = recode(as.character(geography), !!!country_labels_es)) |>
  filter(response == "Very important", geography != "Total") |>
  mutate(
    tier = case_when(
      country_es %in% c("Colombia", "Bolivia", "Ecuador") ~ "destacado",
      TRUE ~ "resto"
    )
  ) |>
  arrange(share) |>
  mutate(country_es = forcats::fct_inorder(country_es))

title_txt <- wrap_title_house(
  "Colombia, Bolivia y Ecuador son los países más religiosos de Sudamérica"
)
subtitle_txt <- wrap_subtitle_house(paste(
  "Porcentaje de personas para cada país que respondió que la religión es",
  "“Muy importante” en su vida. Encuesta Mundial de Valores (Ronda 7, 2017-2022)."
))
caption_txt <- wrap_caption_house(paste(
  "Fuente: Encuesta Mundial de Valores (Ronda 7, 2017-2022). Año de levantamiento:",
  "Argentina y Bolivia (2017); Brasil, Chile, Colombia, Ecuador y Perú (2018);",
  "Venezuela (2021); Uruguay (2022). Elaboración: El Quantificador por Laboratorio LIDE."
))

p_base <- ggplot(plot_df, aes(x = country_es, y = share, fill = tier)) +
  geom_col(width = 0.68) +
  geom_text(
    aes(label = percent_intl(share, accuracy = 0.1)),
    hjust = -0.10,
    size = 3,
    colour = "grey20"
  ) +
  scale_fill_manual(
    values = c("destacado" = "#d97729", "resto" = "#efc27d"),
    guide = "none"
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.65),
    breaks = seq(0, 0.6, by = 0.1),
    expand = expansion(mult = c(0, 0.10))
  ) +
  coord_flip(clip = "off") +
  labs(
    title = title_txt,
    subtitle = subtitle_txt,
    x = NULL,
    y = NULL,
    caption = caption_txt
  ) +
  theme_quantificador() +
  theme(
    axis.text.y = element_text(size = 8, colour = "grey20"),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank()
  )

p_final <- add_logo(p_base, y = 0.15)

dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
ggsave(
  out_path,
  plot = p_final,
  width = 4,
  height = 5,
  units = "in",
  dpi = 300,
  bg = "white",
  device = ragg::agg_png
)
message("Guardado: ", out_path)
