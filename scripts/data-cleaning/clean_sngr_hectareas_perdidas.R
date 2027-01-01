# ============================================================
# clean_sngr_hectareas_perdidas.R
# Ordena las hectáreas perdidas por provincia del informe de situación
# (SitRep) más reciente y agrupa las provincias con menos de 100.
# Requiere: data/raw/sngr/sitrep_hectareas_provincia_2026.csv
# Guarda:   data/processed/sngr_hectareas_perdidas.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_sngr_hectareas_perdidas.R
# Para actualizar: agregar al CSV las filas del nuevo SitRep y volver a correr.
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr"))

data_path <- "data/raw/sngr/sitrep_hectareas_provincia_2026.csv"
out_path <- "data/processed/sngr_hectareas_perdidas.rds"

ultimo <- read_csv(data_path, show_col_types = FALSE) |>
  filter(sitrep == max(sitrep), hectareas_perdidas > 0)

n_pequenas <- sum(ultimo$hectareas_perdidas < 100)

por_provincia <- ultimo |>
  mutate(
    grupo = if_else(
      hectareas_perdidas < 100,
      paste("Otras", n_pequenas, "provincias"),
      provincia
    )
  ) |>
  summarise(hectareas = sum(hectareas_perdidas), .by = grupo) |>
  mutate(parte = hectareas / sum(hectareas)) |>
  arrange(desc(hectareas))

print(por_provincia)

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(
  list(
    data = por_provincia,
    total = sum(ultimo$hectareas_perdidas),
    sitrep = first(ultimo$sitrep),
    corte = first(ultimo$corte)
  ),
  out_path
)
message("Guardado: ", out_path)
