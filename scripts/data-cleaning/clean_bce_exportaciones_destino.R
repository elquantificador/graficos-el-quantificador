# ============================================================
# clean_bce_exportaciones_destino.R
# Suma las exportaciones FOB de 2025 por país de destino y calcula el
# peso de cada país en el total exportado.
# Autor: Moisés Francisco Guzmán Proaño
# Requiere: data/raw/importaciones_colombia/IEM-314-e.xlsx
# Guarda:   data/processed/bce_exportaciones_destino.rds
# ============================================================
# Ejecutar desde la raíz del proyecto:
#   Rscript scripts/data-cleaning/clean_bce_exportaciones_destino.R
# ============================================================

source("scripts/packages.R")
ensure_packages(c("dplyr", "readxl", "stringr", "tidyr"))

input_path <- "data/raw/importaciones_colombia/IEM-314-e.xlsx"
out_path <- "data/processed/bce_exportaciones_destino.rds"

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

# Las columnas B a M traen enero a diciembre de 2025; las que siguen son
# de 2026 y no se usan.

export_25 <- read_excel(
  input_path,
  sheet = "IEM-314-e",
  range = "A10:M46",
  col_names = c(
    "pais", "ene", "feb", "mar", "abr", "may", "jun",
    "jul", "ago", "sep", "oct", "nov", "dic"
  )
) |>
  drop_na() |>
  mutate(
    pais = str_squish(pais),
    total = rowSums(across(ene:dic))
  )

total_general <- export_25$total[export_25$pais == "Total general"]

# El cuadro mezcla países con continentes y grupos. Estos se quitan del
# gráfico, pero siguen en el total con el que se calcula el porcentaje.

export_paises <- export_25 |>
  filter(!pais %in% c(
    "Total general", "América", "Europa", "Asia", "África", "Oceanía",
    "Resto de América", "Resto de Europa", "Resto de Asia",
    "Otros países no especificados"
  )) |>
  transmute(
    pais,
    millones_usd = total,
    participacion = 100 * total / total_general
  ) |>
  arrange(desc(millones_usd))

print(export_paises, n = Inf)

saveRDS(
  list(
    data = export_paises,
    total_general = total_general,
    source = paste(
      "BCE, Información Estadística Mensual 2094, cuadro 3.1.4,",
      "exportaciones FOB por país de destino, enero a diciembre de 2025"
    )
  ),
  out_path
)
message("Guardado: ", out_path)
