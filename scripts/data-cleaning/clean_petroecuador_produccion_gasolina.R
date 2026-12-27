# ============================================================
# clean_petroecuador_produccion_gasolina.R
# Calcula la gasolina que produjo cada refinería y la que se mezcló en
# terminales, en galones diarios, de enero a noviembre de 2026.
# Requiere: data/raw/petroecuador/produccion_gasolina_ene_nov_2026.csv
# Guarda:   data/processed/petroecuador_produccion_gasolina.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_petroecuador_produccion_gasolina.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr", "tidyr"))

data_path <- "data/raw/petroecuador/produccion_gasolina_ene_nov_2026.csv"
out_path <- "data/processed/petroecuador_produccion_gasolina.rds"

galones_barril <- 42
dias_periodo <- as.numeric(as.Date("2026-12-01") - as.Date("2026-01-01"))

# Las mezclas en terminales son el total nacional menos las tres refinerías.
# Toda la Súper queda ahí, porque el informe no la asigna a una refinería.

produccion <- read_csv(data_path, show_col_types = FALSE) |>
  summarise(barriles = sum(barriles, na.rm = FALSE), .by = ambito) |>
  pivot_wider(names_from = ambito, values_from = barriles) |>
  mutate(
    `Mezclas en terminales` = Ecuador - `Refinería Esmeraldas` -
      `Refinería La Libertad` - `Refinería Shushufindi`
  ) |>
  pivot_longer(everything(), names_to = "ambito", values_to = "barriles") |>
  mutate(
    galones_diarios = barriles * galones_barril / dias_periodo,
    parte = barriles / barriles[ambito == "Ecuador"]
  )

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(produccion, out_path)
message("Guardado: ", out_path)
