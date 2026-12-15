# ============================================================
# clean_inec_piramide_poblacion.R
# Pirámide de población de Ecuador por sexo y grupos de edad de 5 años,
# 2022 (estimación) y 2050 (proyección), como porcentaje del total.
# Requiere: data/raw/inec/tabul_nac_edad_sim_1950-2050.xlsx
# Guarda:   data/processed/inec_piramide_poblacion.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_inec_piramide_poblacion.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "tidyr", "readxl"))

input_path <- "data/raw/inec/tabul_nac_edad_sim_1950-2050.xlsx"
out_path <- "data/processed/inec_piramide_poblacion.rds"
anios_piramide <- c(2022, 2050)

# Cada hoja trae la edad simple (0 a 100) en filas y los años 1950 a 2050 en columnas
hombres <- readxl::read_excel(
  input_path,
  sheet = "población_hombres",
  range = "B18:CY118",
  col_names = FALSE
) |>
  setNames(c("edad", 1950:2050)) |>
  mutate(sexo = "Hombres")

mujeres <- readxl::read_excel(
  input_path,
  sheet = "población_mujeres",
  range = "B18:CY118",
  col_names = FALSE
) |>
  setNames(c("edad", 1950:2050)) |>
  mutate(sexo = "Mujeres")

poblacion_edad <- bind_rows(hombres, mujeres) |>
  pivot_longer(
    cols = -c(edad, sexo),
    names_to = "anio",
    values_to = "poblacion"
  ) |>
  mutate(anio = as.numeric(anio), edad = as.numeric(edad)) |>
  filter(anio %in% anios_piramide)

# Grupos de 5 años; el último agrupa de 95 a 100 años
piramide <- poblacion_edad |>
  mutate(edad_inicio = pmin(edad %/% 5 * 5, 95)) |>
  summarise(
    poblacion = sum(poblacion, na.rm = FALSE),
    .by = c(anio, sexo, edad_inicio)
  ) |>
  mutate(
    porcentaje = poblacion / sum(poblacion, na.rm = FALSE),
    .by = anio
  )

dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
saveRDS(piramide, out_path)
message("Guardado: ", out_path)
