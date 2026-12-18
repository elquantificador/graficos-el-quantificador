# ============================================================
# Extraer experiencia exigida
# Author: Daniel Sánchez Pazmiño
# Purpose: Leer del texto de cada oferta los años de experiencia que exige,
#   y agregar el rango estructurado de Multitrabajos y el nivel de cargo del
#   portal. Cada mención es una fila; luego se resume una fila por oferta.
#   Además clasifica cada oferta en exige experiencia (con o sin años),
#   acepta sin experiencia o no la menciona (exp_category).
# Inputs:  data/processed/jobs_ofertas_todas.rds
# Outputs: data/processed/jobs_experiencia_menciones.rds y
#   data/processed/jobs_ofertas_experiencia.rds
# ============================================================

# 0. Setup ----

library(dplyr)
library(purrr)
library(stringr)
library(tidyr)

# Una cifra mayor suele ser la antigüedad de la empresa, no un requisito.
max_plausible_years <- 15

number <- str_c(
  "(?<![0-9])[0-9]+(?:[.,][0-9]+)?|",
  "\\b(?:un|uno|una|dos|tres|cuatro|cinco|seis|siete|ocho|nueve|diez|doce|",
  "quince)\\b"
)

# Las cifras escritas con palabras se pasan a dígitos antes de convertirlas.
number_words <- c(
  "^uno?$|^una$" = "1", "^dos$" = "2", "^tres$" = "3", "^cuatro$" = "4",
  "^cinco$" = "5", "^seis$" = "6", "^siete$" = "7", "^ocho$" = "8",
  "^nueve$" = "9", "^diez$" = "10", "^doce$" = "12", "^quince$" = "15"
)

# Una cantidad de tiempo: "3 años", "2 a 3 años", "entre 3 y 5 años" o
# "6 meses". Captura el mínimo, el máximo opcional y la unidad.
quantity <- str_c(
  "(", number, ")(?:\\s*\\([0-9]+\\))?\\s*\\+?\\s*",
  "(?:(?:a|al|-|–|y|o|hasta)\\s*(", number, ")(?:\\s*\\([0-9]+\\))?\\s*)?",
  "(a[ñn]os?|meses|mes|years?)\\b"
)

# "3 años de experiencia" y "experiencia mínima de 3 años" son las dos formas
# más comunes de pedir experiencia; cada una tiene su patrón.
pattern_before <- str_c(
  quantity, "\\s*(?:de\\s+|of\\s+|en\\s+)?(?:experiencia|experience)"
)

# Palabras que pueden separar "experiencia" de la cantidad, como en
# "experiencia requerida: mínimo 2 años" o "experiencia sólida de unos 3 años".
connectors <- str_c(
  "laboral|profesional|previa|comprobable|comprobada|sólida|solida|",
  "requerid[oa]s?|minim[oa]s?|mínim[oa]s?|de|entre|al menos|a partir de|",
  "mayor a|superior a|más de|mas de|desde|unos|en el cargo"
)

pattern_after <- str_c(
  "experiencia(?:\\s*(?:", connectors, "|[:(•*–-]))*\\s*",
  quantity
)

# "experiencia en gestión de cartera (mínimo 1 año)": la cantidad llega tras
# un aviso de mínimo o de rango, sin cruzar una oración ni la línea de edad.
pattern_cue <- str_c(
  "experiencia(?:(?!edad)[^.;|]){0,80}?\\b",
  "(?:mínim[oa]s?|minim[oa]s?|al menos|a partir de|entre)\\s*(?:de\\s+)?",
  quantity
)

# Frases que declaran que no se pide experiencia.
entry_pattern <- str_c(
  "sin experiencia|no (?:se )?requiere(?:s)? (?:de )?experiencia|",
  "no (?:es )?necesari[oa] (?:la )?experiencia|primer empleo|",
  "no necesit(?:as|a|amos) (?:de )?experiencia|",
  "no se necesita (?:de )?experiencia|",
  "experiencia\\s*:\\s*(?:no requiere|ninguna|no aplica)|",
  "recién graduad|recien graduad|fresh graduate|entry[ -]level"
)

# 1. Read inputs ----

ofertas_todas <- readRDS("data/processed/jobs_ofertas_todas.rds")

# 2. Prepare data ----

# El texto que se lee es la descripción, las habilidades y la educación. Todo
# en minúsculas para que los patrones no dependan de las mayúsculas.

ofertas_texto <- ofertas_todas |>
  mutate(
    text = str_to_lower(
      str_c(
        coalesce(description, ""), " | ", coalesce(skills, ""), " | ",
        coalesce(education, "")
      )
    )
  )

# Cada coincidencia de un patrón es una fila con su posición en el texto.

mentions_before <- ofertas_texto |>
  select(source, job_id, text) |>
  mutate(position = map(str_locate_all(text, pattern_before), as_tibble)) |>
  unnest(position) |>
  mutate(
    parts = str_match(str_sub(text, start, end), pattern_before),
    quantity_min = parts[, 2],
    quantity_max = parts[, 3],
    unit = parts[, 4],
    pattern = "cantidad primero"
  ) |>
  select(-parts)

mentions_after <- ofertas_texto |>
  select(source, job_id, text) |>
  mutate(position = map(str_locate_all(text, pattern_after), as_tibble)) |>
  unnest(position) |>
  mutate(
    parts = str_match(str_sub(text, start, end), pattern_after),
    quantity_min = parts[, 2],
    quantity_max = parts[, 3],
    unit = parts[, 4],
    pattern = "experiencia primero"
  ) |>
  select(-parts)

mentions_cue <- ofertas_texto |>
  select(source, job_id, text) |>
  mutate(position = map(str_locate_all(text, pattern_cue), as_tibble)) |>
  unnest(position) |>
  mutate(
    parts = str_match(str_sub(text, start, end), pattern_cue),
    quantity_min = parts[, 2],
    quantity_max = parts[, 3],
    unit = parts[, 4],
    pattern = "experiencia y aviso de mínimo"
  ) |>
  select(-parts)

# Los meses se pasan a años. Una mención se marca como dato de la empresa
# cuando habla de "nuestros N años" o de "N años de experiencia en el mercado".
# "Menos de 1 año de experiencia" es un tope, no un mínimo: el mínimo es 0.
# Si dos patrones leen la misma exigencia, se cuenta una vez.

mentions <- bind_rows(mentions_before, mentions_after, mentions_cue) |>
  mutate(
    across(
      c(quantity_min, quantity_max),
      \(x) as.numeric(str_replace(str_replace_all(x, number_words), ",", "."))
    ),
    to_years = if_else(str_detect(unit, "^mes"), 1 / 12, 1),
    years_min = quantity_min * to_years,
    years_max = quantity_max * to_years,
    upper_bound = str_detect(
      str_sub(text, pmax(start - 14, 1), start - 1),
      "menos de\\s*$"
    ),
    years_max = if_else(upper_bound, years_min, years_max),
    years_min = if_else(upper_bound, 0, years_min),
    context = str_sub(text, pmax(start - 60, 1), end + 60),
    employer_claim = str_detect(
      str_sub(text, pmax(start - 40, 1), start - 1),
      "nuestr|contamos|somos|fundad"
    ) | str_detect(
      str_sub(text, end + 1, end + 40),
      "^\\s*(?:y|de|en)\\s+(?:éxito|exito|el mercado|trayectoria|historia)"
    ) | (
      years_min >= 10 & str_detect(
        str_sub(text, pmax(start - 100, 1), start - 1),
        str_c(
          "somos|cuenta con|cuentan con|presencia|empresa|compañ|líder|",
          "lider|grupo"
        )
      )
    )
  ) |>
  arrange(source, job_id, start) |>
  distinct(source, job_id, years_min, years_max, .keep_all = TRUE) |>
  select(-text, -quantity_min, -quantity_max, -to_years)

# 3. Build offer table ----

# De cada oferta se guardan la primera exigencia que aparece en el texto, la
# más alta y cuántas exigencias distintas menciona.

experience_offer <- mentions |>
  filter(!employer_claim, years_min <= max_plausible_years) |>
  group_by(source, job_id) |>
  summarise(
    exp_years_first = first(years_min),
    exp_years_highest = max(years_min, na.rm = TRUE),
    exp_n_mentions = n(),
    .groups = "drop"
  )

# Muchas ofertas piden experiencia sin decir cuántos años: "experiencia en
# ventas", "con experiencia previa". Cuentan como exigencia de experiencia,
# salvo que la frase venga negada ("sin experiencia", "no se requiere") o como
# algo que se valora y no se exige ("deseable", "no excluyente"), o que hable
# de la empresa ("nuestra experiencia", "equipo con experiencia").

requirement_pattern <- str_c(
  "(?:(?<!empresa )(?<!equipo )(?<!grupo )(?<!compañía )(?<!compania )",
  "con experiencia|contar con experiencia|tener experiencia|",
  "a[ñn]os de experiencia|requisitos?\\s*[:\\-–*•·]*\\s*(?:de )?experiencia|",
  "experiencia\\s+m\\S{0,2}nima|",
  "experiencia (?:basica|básica|relacionada|contable|comercial|operativa|",
  "administrativa|previa|laboral|comprobable|comprobada|demostrable|",
  "demostrada|profesional|minima|mínima|solida|sólida|probada|requerida|",
  "necesaria|indispensable|relevante|similar|equivalente|practica|práctica|",
  "en\\b|como |de trabajo)|experiencia\\s*:)"
)

# "Años de experiencia" sin número ocurre en ofertas de Computrabajo a las que
# les falta la cifra; si hay un número antes, ya lo leyó el patrón de años.

blockers_before <- str_c(
  "\\bsin |no (?:se )?(?:necesit|requier|exig|hace falta|importa)|",
  "no es (?:necesari|indispensable|requisito|obligatori)|\\bni |valorable|",
  "deseable|se valora|plus|preferible|opcional|adquirir|ganar|obtener|",
  "desarrollar|fortalecer|enriquecer|brindar|ofrecer|ofrecemos|",
  "nuestr|cuenta con |cuentan con "
)

blockers_after <- str_c(
  "no excluyente|deseable|valorable|opcional|se valora|es un plus|",
  "será un plus|sera un plus|ninguna|no indispensable|no requerida|",
  "no requiere|no aplica|no necesaria"
)

number_before <- str_c(
  "[0-9]+\\s*(?:\\+\\s*)?(?:\\([0-9]+\\)\\s*)?$|",
  "\\b(?:un|uno|una|dos|tres|cuatro|cinco|seis|siete|ocho|nueve|diez|doce|",
  "quince)\\s*$"
)

requirement_offers <- ofertas_texto |>
  select(source, job_id, text) |>
  mutate(
    position = map(str_locate_all(text, requirement_pattern), as_tibble)
  ) |>
  unnest(position) |>
  mutate(
    blocked = str_detect(
      str_sub(text, pmax(start - 24, 1), start - 1), blockers_before
    ) | str_detect(str_sub(text, end + 1, end + 25), blockers_after) |
      str_detect(str_sub(text, pmax(start - 12, 1), start - 1), number_before)
  ) |>
  filter(!blocked) |>
  distinct(source, job_id) |>
  mutate(exp_requirement_phrase = TRUE)

# El campo experience de Multitrabajos viene como "0; 24": un rango en meses.

ofertas_experiencia <- ofertas_texto |>
  left_join(experience_offer, by = join_by(source, job_id)) |>
  left_join(requirement_offers, by = join_by(source, job_id)) |>
  mutate(
    exp_none_stated = str_detect(text, entry_pattern),
    platform_parts = str_match(experience, "^([0-9]+); ([0-9]+)$"),
    exp_platform_min_months = as.numeric(platform_parts[, 2]),
    exp_platform_max_months = as.numeric(platform_parts[, 3]),
    seniority_level = case_when(
      seniority %in% c("Trainee", "Trainee / Pasante") ~ "Trainee o pasante",
      seniority == "Junior" ~ "Junior",
      seniority %in% c("Semi Sr", "Semi-Senior") ~ "Semi senior",
      seniority == "Senior" ~ "Senior",
      seniority == "Senior / Semi-Senior" ~ "Senior o semi senior",
      str_detect(seniority, "^Jefe|^Gerencia") ~ "Jefatura o gerencia"
    )
  ) |>
  mutate(
    exp_requirement_phrase = coalesce(exp_requirement_phrase, FALSE),
    exp_category = case_when(
      !is.na(exp_years_first) ~ "Exige experiencia, con años",
      exp_requirement_phrase & !exp_none_stated ~ "Exige experiencia, sin años",
      exp_none_stated ~ "Acepta sin experiencia",
      .default = "No menciona experiencia"
    )
  ) |>
  select(-text, -platform_parts)

# 4. Write outputs ----

saveRDS(mentions, "data/processed/jobs_experiencia_menciones.rds")
saveRDS(ofertas_experiencia, "data/processed/jobs_ofertas_experiencia.rds")

message(
  "Ofertas con años de experiencia en el texto: ",
  sum(!is.na(ofertas_experiencia$exp_years_first)), " de ",
  nrow(ofertas_experiencia)
)
