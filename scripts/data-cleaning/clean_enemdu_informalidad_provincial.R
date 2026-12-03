# ============================================================
# clean_enemdu_informalidad_provincial.R
# Author: Juan Diego Sotomayor Jiménez; adaptación de El Quantificador
# Purpose: Limpia las tasas provinciales de informalidad y empleo no remunerado.
# Requiere: data/raw/enemdu/enemdu_anual_2025_provincial.csv
# Guarda:   data/processed/enemdu_informalidad_provincial.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_enemdu_informalidad_provincial.R
# ============================================================

# 0. Setup ----
source("scripts/packages.R")
ensure_packages(c("dplyr", "readr"))
# set.seed(42)

input_path <- "data/raw/enemdu/enemdu_anual_2025_provincial.csv"
out_path <- "data/processed/enemdu_informalidad_provincial.rds"
national_informality_2025 <- 51.5

rate_columns <- c(
  "informalidad_2024",
  "informalidad_2025",
  "no_remunerado_2024",
  "no_remunerado_2025"
)

# 1. Load data ----
datos_crudos <- readr::read_csv(input_path, show_col_types = FALSE)

# 2. Clean data ----
datos_provinciales <- datos_crudos |>
  transmute(
    provincia = recode(
      provincia,
      "Bolivar" = "Bolívar",
      "Galapagos" = "Galápagos",
      "Los Rios" = "Los Ríos",
      "Manabi" = "Manabí",
      "Sucumbios" = "Sucumbíos"
    ),
    region_natural = recode(region_natural, "Amazonia" = "Amazonía"),
    across(all_of(rate_columns), as.numeric)
  )

correlation_2025 <- cor(
  datos_provinciales$informalidad_2025,
  datos_provinciales$no_remunerado_2025,
  use = "complete.obs"
)

correlation_2024 <- cor(
  datos_provinciales$informalidad_2024,
  datos_provinciales$no_remunerado_2024,
  use = "complete.obs"
)

chart_data <- list(
  provincias = datos_provinciales,
  metadata = list(
    source = "INEC, ENEMDU anual 2025, Boletín Técnico Nro. 03-2026",
    source_tables = c("Tabla 8", "Tabla 9"),
    national_informality_2025 = national_informality_2025,
    correlation_2024 = correlation_2024,
    correlation_2025 = correlation_2025,
    original_project = "jdsotomayorjimenez/elquantificador_informalidad_ecu"
  )
)

# 3. Export ----
dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
saveRDS(chart_data, out_path)
message("Guardado: ", out_path)
invisible(sessionInfo())
