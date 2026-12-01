# ============================================================
# clean_iess_deficit_actuarial.R
# Balance actuarial del Seguro IVM del IESS por escenario (valuación
# con corte a 2024) frente al PIB de 2025.
# Requiere: data/raw/iess/estudio_actuarial_ivm_2024.csv
# Guarda:   data/processed/iess_deficit_actuarial.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_iess_deficit_actuarial.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr"))

input_path <- "data/raw/iess/estudio_actuarial_ivm_2024.csv"
out_path <- "data/processed/iess_deficit_actuarial.rds"

pib_2025 <- 130320600000

df <- readr::read_csv(input_path, show_col_types = FALSE) |>
  dplyr::mutate(
    escenario = factor(escenario, levels = escenario),
    deficit_mm = -balance_actuarial_usd / 1e9,
    pct_pib = -balance_actuarial_usd / pib_2025
  )

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(df, out_path)
message("Guardado: ", out_path)
