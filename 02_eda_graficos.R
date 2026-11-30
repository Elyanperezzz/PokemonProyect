# =============================================================================
# 02 - Análisis exploratorio (EDA) y gráficos
# -----------------------------------------------------------------------------
# Parte de la limpieza ya hecha en PokemonRScript.R (data/processed/...rds).
# 1. Análisis de correlación (Pearson y Spearman + tests de significación)
# 2. Gráficos con ggplot2 (las funciones están en R/funciones_graficos.R)
# 3. Exportación de figuras (figures/) y tablas (data/processed/)
#
# Ejecutar desde la raíz del proyecto (abriendo PokemonProyect.Rproj):
#   source("02_eda_graficos.R")
# =============================================================================

library(readr)
source("R/funciones_graficos.R")

# 0. Carga de datos -----------------------------------------------------------
# Si todavía no existe el .rds limpio, se ejecuta antes el script de limpieza.
ruta_rds <- "data/processed/03_pokemon_final.rds"
if (!file.exists(ruta_rds)) {
  message("No existe ", ruta_rds, ": ejecutando PokemonRScript.R")
  source("PokemonRScript.R")
}
pokemon_final <- readRDS(ruta_rds)

# Para correlaciones y medias usamos una fila por especie: si dejamos las
# Megas y formas alternativas, la misma especie cuenta varias veces.
especies <- pokemon_final %>% filter(is_main_form)

cat("Pokémon (todas las formas):", nrow(pokemon_final),
    "| Especies (forma principal):", nrow(especies), "\n")


# 1. Análisis de correlación --------------------------------------------------
cor_pearson  <- matriz_correlacion(especies, "pearson")
cor_spearman <- matriz_correlacion(especies, "spearman")

cat("\nMatriz de correlación de Pearson:\n")
print(round(cor_pearson, 2))
cat("\nMatriz de correlación de Spearman:\n")
print(round(cor_spearman, 2))

# Tabla con todos los pares y su p-valor, ordenada por |r|
correlaciones <- bind_rows(
  tabla_correlaciones(especies, "pearson"),
  tabla_correlaciones(especies, "spearman")
)

cat("\nPares de stats más correlacionados (Pearson):\n")
print(correlaciones %>% filter(metodo == "pearson") %>% head(5))
cat("\nPares menos correlacionados (Pearson):\n")
print(correlaciones %>% filter(metodo == "pearson") %>% tail(3))

# Correlación de cada stat con el total (qué stat "pesa" más en el poder)
cor_con_total <- sapply(cols_stats, function(s) cor(especies[[s]], especies$total))
cat("\nCorrelación de cada stat con el total:\n")
print(round(sort(cor_con_total, decreasing = TRUE), 2))

# ¿Hay diferencia significativa de poder entre legendarios y el resto?
test_legendarios <- wilcox.test(total ~ legendary, data = especies, exact = FALSE)
cat("\nTest de Wilcoxon (total ~ legendario): p-valor =",
    signif(test_legendarios$p.value, 3), "\n")

# ¿Cambia el total medio entre generaciones? (Kruskal-Wallis, no paramétrico)
test_generacion <- kruskal.test(total ~ generation, data = especies)
cat("Test de Kruskal-Wallis (total ~ generación): p-valor =",
    signif(test_generacion$p.value, 3), "\n")


# 2. Gráficos -----------------------------------------------------------------
g1_cor_pearson  <- grafico_correlacion(especies, "pearson")
g1_cor_spearman <- grafico_correlacion(especies, "spearman")
g1_pares        <- grafico_pares(especies)
g2_generacion   <- grafico_total_generacion(pokemon_final)
g3_ofens_aguant <- grafico_ofensiva_aguante(pokemon_final)
g4_heatmap      <- grafico_heatmap_tipos(pokemon_final)
g5_radar_tipos  <- grafico_radar(pokemon_final, "type_1",
                                 niveles = c("Dragon", "Steel", "Electric",
                                             "Fighting", "Psychic", "Bug"))
g5_radar_gen    <- grafico_radar(pokemon_final, "generation") +
  labs(title = "Perfil medio de estadísticas por generación")
g6_ranking      <- grafico_ranking_tipos(pokemon_final)
g7_dist_stats   <- grafico_distribucion_stats(pokemon_final)
g8_power_tier   <- grafico_power_tier(pokemon_final)

# Se muestran en el panel Plots de RStudio al hacer source()
print(g1_cor_pearson); print(g2_generacion); print(g3_ofens_aguant)
print(g4_heatmap); print(g5_radar_tipos); print(g6_ranking)


# 3. Exportación --------------------------------------------------------------
dir.create("figures", showWarnings = FALSE)

guardar <- function(grafico, archivo, ancho = 9, alto = 6) {
  ggsave(file.path("figures", archivo), grafico,
         width = ancho, height = alto, dpi = 300, bg = "white")
}

guardar(g1_cor_pearson,  "01a_correlacion_pearson.png",  7, 6)
guardar(g1_cor_spearman, "01b_correlacion_spearman.png", 7, 6)
guardar(g1_pares,        "01c_pares_stats.png",         11, 10)
guardar(g2_generacion,   "02_total_por_generacion.png", 11, 6.5)
guardar(g3_ofens_aguant, "03_ofensiva_vs_aguante.png",  12, 5)
guardar(g4_heatmap,      "04_heatmap_tipos.png",        11, 9)
guardar(g5_radar_tipos,  "05a_radar_tipos.png",          9, 7)
guardar(g5_radar_gen,    "05b_radar_generaciones.png",   9, 7)
guardar(g6_ranking,      "06_ranking_tipos.png",         8, 7)
guardar(g7_dist_stats,   "07_distribucion_stats.png",    9, 5.5)
guardar(g8_power_tier,   "08_power_tier_generacion.png", 8, 5.5)

write_csv(correlaciones, "data/processed/04_correlaciones.csv")

cat("\nGráficos guardados en figures/ y correlaciones en",
    "data/processed/04_correlaciones.csv\n")
