# ============================================================
# BCE imports from Colombia by product and INEC consumer prices
# Author: Daniel Sánchez Pazmiño
# Purpose: Compare imports from Colombia by NANDINA subheading in
#          February-May and June-September of 2025 and 2026, and the
#          year-over-year change in the matching IPC product indices,
#          and imports of the same products from every other origin in
#          February-May. The comparison is descriptive, not causal.
# Inputs:  data/raw/importaciones_colombia_productos/
#            bce_importaciones_colombia_subpartida_2025_2026.csv
#          data/raw/importaciones_colombia_productos/
#            bce_importaciones_paises_subpartida_feb_may_2025_2026.csv
#          data/raw/ipc_inec_2026_06/indices/
#            ipc_ind_nac_reg_ciud_06_2026/1. NACIONAL.csv
# Outputs: data/processed/bce_importaciones_colombia_productos.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_importaciones_colombia_productos.R
# ============================================================

# 0. Setup ----

source("scripts/packages.R")
ensure_packages(c("dplyr", "readr", "stringr", "tibble", "tidyr"))

imports_path <- paste0(
  "data/raw/importaciones_colombia_productos/",
  "bce_importaciones_colombia_subpartida_2025_2026.csv"
)
paises_path <- paste0(
  "data/raw/importaciones_colombia_productos/",
  "bce_importaciones_paises_subpartida_feb_may_2025_2026.csv"
)
ipc_path <- paste0(
  "data/raw/ipc_inec_2026_06/indices/",
  "ipc_ind_nac_reg_ciud_06_2026/1. NACIONAL.csv"
)
out_path <- "data/processed/bce_importaciones_colombia_productos.rds"

# Months of the security fee (February to May) in the IPC column names

meses_tasa_2025 <- c("feb-25", "mar-25", "abr-25", "may-25")
meses_tasa_2026 <- c("feb-26", "mar-26", "abr-26", "may-26")

# Consumer products compared: NANDINA subheadings and IPC product code.
# Household refrigerators are heading 8418.10 only; the IPC general index
# has code 0.

productos <- tribble(
  ~producto, ~codigo_ccif, ~subpartidas,
  "Azúcar", "01181091", "1701999090",
  "Baterías para vehículos", "07211244", "8507100000",
  "Toallas sanitarias", "12131342", "9619001010",
  "Cerveza", "02131118", "2203000000",
  "Caramelos y confites", "01182093", "1704101000|1704901000|1704909000",
  "Refrigeradoras", "05311186", "8418102000|8418103000|8418109000",
  "Motocicletas", "07121242", "8711200099",
  "Pasta dental", "12131340", "3306100000",
  "Galletas", "01115010", "1905310000|1905320000|1905901000",
  "Lavadoras", "05311187", "8450200000"
) |>
  separate_longer_delim(subpartidas, delim = "|") |>
  rename(codigo_subpartida = subpartidas)

# 1. Read inputs ----

imports_raw <- read_delim(
  imports_path,
  delim = ";",
  col_types = cols(.default = col_double(), codigo_subpartida = col_character(),
                   subpartida = col_character())
)

paises_raw <- read_delim(
  paises_path,
  delim = ";",
  col_types = cols(.default = col_double(), codigo_subpartida = col_character(),
                   pais_iso3 = col_character())
)

# The INEC file has three title rows before the header

ipc_raw <- read_csv(
  ipc_path,
  skip = 4,
  locale = locale(encoding = "latin1"),
  name_repair = "unique_quiet",
  col_types = cols(.default = col_character())
)

# 2. Prepare data ----

# Empty cells mean no imports in that period, so they count as zero.
# Electricity (2716) is excluded from the product totals: it is not a
# consumer good and its fall reflects Colombian electricity supply.

imports <- imports_raw |>
  mutate(
    subpartida = str_remove_all(subpartida, "¬"),
    across(starts_with(c("tm_", "fob_")), \(x) coalesce(x, 0))
  )

totales <- imports |>
  mutate(electricidad = str_starts(codigo_subpartida, "2716")) |>
  summarise(
    across(starts_with("fob_"), \(x) sum(x, na.rm = FALSE)),
    .by = electricidad
  )

ipc <- ipc_raw |>
  rename(codigo_ccif = `Cód. CCIF`, descripcion_ccif = `Descripción CCIF`) |>
  filter(codigo_ccif %in% c("0", unique(productos$codigo_ccif))) |>
  select(codigo_ccif, descripcion_ccif, all_of(c(meses_tasa_2025,
                                                 meses_tasa_2026))) |>
  pivot_longer(
    cols = -c(codigo_ccif, descripcion_ccif),
    names_to = "mes",
    values_to = "indice"
  ) |>
  mutate(
    indice = as.numeric(indice),
    anio = if_else(str_ends(mes, "25"), "2025", "2026")
  )

# 3. Calculate estimates ----

# Imports in thousands of USD FOB, converted to millions

importaciones_productos <- productos |>
  left_join(
    imports,
    by = join_by(codigo_subpartida),
    relationship = "many-to-one"
  ) |>
  summarise(
    fob_tasa_2025 = sum(fob_feb_may_2025, na.rm = FALSE) / 1000,
    fob_tasa_2026 = sum(fob_feb_may_2026, na.rm = FALSE) / 1000,
    fob_despues_2025 = sum(fob_jun_sep_2025, na.rm = FALSE) / 1000,
    fob_despues_2026 = sum(fob_jun_sep_2026, na.rm = FALSE) / 1000,
    .by = c(producto, codigo_ccif)
  ) |>
  mutate(
    caida_millones = fob_tasa_2026 - fob_tasa_2025,
    cambio_tasa = fob_tasa_2026 / fob_tasa_2025 - 1,
    cambio_despues = fob_despues_2026 / fob_despues_2025 - 1
  )

# The same products by origin: Colombia against every other country.
# The country file only lists origins with imports in either year.

origenes <- productos |>
  left_join(
    paises_raw,
    by = join_by(codigo_subpartida),
    relationship = "one-to-many"
  ) |>
  mutate(origen = if_else(pais_iso3 == "COL", "Colombia", "Otros países")) |>
  summarise(
    fob_2025 = sum(fob_feb_may_2025, na.rm = FALSE) / 1000,
    fob_2026 = sum(fob_feb_may_2026, na.rm = FALSE) / 1000,
    tm_2025 = sum(tm_feb_may_2025, na.rm = FALSE),
    tm_2026 = sum(tm_feb_may_2026, na.rm = FALSE),
    .by = c(producto, origen)
  ) |>
  mutate(cambio_millones = fob_2026 - fob_2025)

# Year-over-year price change: average index of February-May 2026
# against the same months of 2025 (base 2014 = 100)

precios <- ipc |>
  summarise(indice_promedio = mean(indice, na.rm = FALSE),
            .by = c(codigo_ccif, anio)) |>
  pivot_wider(names_from = anio, values_from = indice_promedio,
              names_prefix = "indice_") |>
  mutate(cambio_precio = indice_2026 / indice_2025 - 1)

# Price change from January to May of each year since 2016, to compare
# the months of the fee with the usual movement of each product

precios_historia <- ipc_raw |>
  rename(codigo_ccif = `Cód. CCIF`) |>
  filter(codigo_ccif %in% c("0", unique(productos$codigo_ccif))) |>
  select(codigo_ccif, matches("^(ene|may)-(1[6-9]|2[0-6])$")) |>
  pivot_longer(
    cols = -codigo_ccif,
    names_to = c("mes", "anio"),
    names_sep = "-",
    values_to = "indice"
  ) |>
  mutate(indice = as.numeric(indice), anio = 2000 + as.numeric(anio)) |>
  pivot_wider(names_from = mes, values_from = indice) |>
  mutate(cambio_ene_may = may / ene - 1)

ipc_general <- precios |>
  filter(codigo_ccif == "0") |>
  pull(cambio_precio)

productos_precios <- importaciones_productos |>
  left_join(
    precios,
    by = join_by(codigo_ccif),
    relationship = "one-to-one"
  ) |>
  arrange(caida_millones)

# 4. Write outputs ----

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
saveRDS(
  list(
    productos = productos_precios,
    ipc_general = ipc_general,
    origenes = origenes,
    precios_historia = precios_historia,
    paises = paises_raw,
    totales = totales,
    subpartidas = imports
  ),
  out_path
)
message("Guardado: ", out_path)
