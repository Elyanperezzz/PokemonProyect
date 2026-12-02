library(dplyr)
library(stringr)
library(readr)

# 1. Carga y estandarización de ambos datasets
pokemon_raw <- read_csv("Pokemon.csv", show_col_types = FALSE)
pokemon_extra_raw <- read_csv("pokemon2.csv", show_col_types = FALSE)

# Limpieza previa del dataset complementario (1 fila por especie en Pokédex)
pokemon_extra <- pokemon_extra_raw %>%
  transmute(
    pokedex_id      = pokedex_number,
    classification  = classfication, # corrige el typo original del CSV
    japanese_name,
    abilities,
    height_m,
    weight_kg,
    imc_pokemon     = if_else(!is.na(height_m) & height_m > 0,
                              round(weight_kg / (height_m^2), 2), NA_real_),
    capture_rate    = as.numeric(str_extract(as.character(capture_rate), "^\\d+")),
    base_happiness,
    base_egg_steps,
    percentage_male,
    across(starts_with("against_"))
  ) %>%
  distinct(pokedex_id, .keep_all = TRUE)

pokemon <- pokemon_raw %>%
  rename(
    pokedex_id = `#`,
    name       = Name,
    type_1     = `Type 1`,
    type_2     = `Type 2`,
    total      = Total,
    hp         = HP,
    attack     = Attack,
    defense    = Defense,
    sp_atk     = `Sp. Atk`,
    sp_def     = `Sp. Def`,
    speed      = Speed,
    generation = Generation,
    legendary  = Legendary
  ) %>%
  mutate(
    type_2       = if_else(is.na(type_2), "None", type_2),
    # la forma viene pegada al nombre ("VenusaurMega Venusaur"), se corta en minúscula+mayúscula
    base_name    = str_remove(name, "(?<=[a-z])[A-Z].*$"),
    form         = str_extract(name, "(?<=[a-z])[A-Z].*$"),
    is_main_form = !duplicated(pokedex_id)
  ) %>%
  # Integración con el segundo dataset por número de Pokédex
  left_join(pokemon_extra, by = "pokedex_id")

# 2. Detección de outliers (1.5 * IQR) y perfil defensivo por tipos
cols_stats <- c("hp", "attack", "defense", "sp_atk", "sp_def", "speed")

es_outlier <- function(x) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  x < (q1 - 1.5 * iqr) | x > (q3 + 1.5 * iqr)
}

# NUEVA FUNCIÓN: Resume debilidades, resistencias e inmunidades a partir de against_*
calcular_perfil_defensivo <- function(df) {
  cols_against <- grep("^against_", names(df), value = TRUE)
  mat <- as.matrix(df[cols_against])
  
  df %>%
    mutate(
      n_debilidades      = rowSums(mat > 1, na.rm = TRUE),
      n_resistencias     = rowSums(mat < 1 & mat > 0, na.rm = TRUE),
      n_inmunidades      = rowSums(mat == 0, na.rm = TRUE),
      peor_multiplicador = apply(mat, 1, max, na.rm = TRUE),
      indice_defensivo   = round(rowMeans(mat, na.rm = TRUE), 3)
    )
}

pokemon <- pokemon %>%
  mutate(
    across(all_of(cols_stats), es_outlier, .names = "out_{.col}"),
    n_outlier_stats = rowSums(across(starts_with("out_"))),
    has_outlier = n_outlier_stats > 0
  ) %>%
  select(-starts_with("out_")) %>%
  calcular_perfil_defensivo()

tipos <- sort(unique(pokemon$type_1))

# 3. Variables derivadas
pokemon_final <- pokemon %>%
  mutate(
    dual_type = type_2 != "None",
    form_category = case_when(
      is.na(form)                 ~ "Base",
      str_detect(form, "^Mega")   ~ "Mega",
      str_detect(form, "^Primal") ~ "Primal",
      TRUE                        ~ "Alternate form"
    ),
    offense = attack + sp_atk,
    bulk    = hp + defense + sp_def,
    attacker_style = case_when(
      attack > sp_atk ~ "Physical",
      attack < sp_atk ~ "Special",
      TRUE            ~ "Balanced"
    ),
    power_tier = case_when(
      total < 300 ~ "Very low",
      total < 400 ~ "Low",
      total < 500 ~ "Medium",
      total < 600 ~ "High",
      TRUE        ~ "Elite"
    )
  )

# 4. Codificación de factores
pokemon_final <- pokemon_final %>%
  mutate(
    type_1         = factor(type_1, levels = tipos),
    type_2         = factor(type_2, levels = c(tipos, "None")),
    generation     = factor(generation, levels = 1:6, ordered = TRUE),
    form_category  = factor(form_category,
                            levels = c("Base", "Mega", "Primal", "Alternate form")),
    attacker_style = factor(attacker_style,
                            levels = c("Physical", "Balanced", "Special")),
    power_tier     = factor(power_tier,
                            levels = c("Very low", "Low", "Medium", "High", "Elite"),
                            ordered = TRUE)
  )

# 5. Selección y ordenación final
pokemon_final <- pokemon_final %>%
  select(
    pokedex_id, name, base_name, japanese_name, classification,
    form, form_category, is_main_form,
    type_1, type_2, dual_type, abilities, generation, legendary,
    all_of(cols_stats), total,
    offense, bulk, attacker_style, power_tier,
    height_m, weight_kg, imc_pokemon,
    capture_rate, base_happiness, base_egg_steps, percentage_male,
    n_debilidades, n_resistencias, n_inmunidades,
    peor_multiplicador, indice_defensivo,
    n_outlier_stats, has_outlier,
    starts_with("against_")
  ) %>%
  arrange(pokedex_id)

# 6. Verificaciones y resumen
cat("Dimensiones:", nrow(pokemon_final), "filas x", ncol(pokemon_final), "columnas\n")

# Columnas con NA esperados: sin forma alternativa, sin género o sin altura/peso oficial
cols_na_permitidos <- c("form", "height_m", "weight_kg", "imc_pokemon", "percentage_male")
stopifnot(all(colSums(is.na(select(pokemon_final, -all_of(cols_na_permitidos)))) == 0))
cat("Integridad de datos verificada: OK\n\n")

glimpse(pokemon_final)

cat("\nTop 10 especies con mejor índice defensivo (menor multiplicador medio recibido):\n")
pokemon_final %>%
  filter(is_main_form) %>%
  arrange(indice_defensivo, desc(bulk)) %>%
  select(pokedex_id, name, type_1, type_2, n_debilidades, n_resistencias, n_inmunidades, indice_defensivo) %>%
  head(10) %>%
  print()

# 7. Exportación
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
saveRDS(pokemon_final, "data/processed/03_pokemon_final.rds")
write_csv(pokemon_final, "data/processed/03_pokemon_final.csv")

cat("\nGuardado: data/processed/03_pokemon_final.rds y .csv\n")
