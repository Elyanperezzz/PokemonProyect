# por si no se ha abierto desde el .Rproj
if (!file.exists("Pokemon.csv") && requireNamespace("rstudioapi", quietly = TRUE)) {
  setwd(dirname(rstudioapi::getSourceEditorContext()$path))
}
source("R/funciones_graficos.R")

if (!file.exists("data/processed/03_pokemon_final.rds")) source("PokemonRScript.R")
pokemon_final <- readRDS("data/processed/03_pokemon_final.rds")

# Para medias y correlaciones una fila por especie, si no las Megas cuentan doble
especies <- filter(pokemon_final, is_main_form)

# Correlaciones
print(round(cor(especies[cols_stats]), 2))
print(round(cor(especies[cols_stats], method = "spearman"), 2))

correlaciones <- bind_rows(tabla_correlaciones(especies, "pearson"),
                           tabla_correlaciones(especies, "spearman"))
print(correlaciones, n = Inf)

print(round(sort(cor(especies[cols_stats], especies$total)[, 1], decreasing = TRUE), 2))

print(wilcox.test(total ~ legendary, data = especies, exact = FALSE))
print(kruskal.test(total ~ generation, data = especies))

pokemon_final %>%
  group_by(form_category) %>%
  summarise(n = n(), total = mean(total), offense = mean(offense), bulk = mean(bulk)) %>%
  print()

# Gráficos
graficos <- list(
  "01a_correlacion_pearson" = grafico_correlacion(especies, "pearson"),
  "01b_correlacion_spearman" = grafico_correlacion(especies, "spearman"),
  "01c_pares_stats" = grafico_pares(especies),
  "02_total_por_generacion" = grafico_total_generacion(pokemon_final),
  "03_ofensiva_vs_aguante" = grafico_ofensiva_aguante(pokemon_final),
  "04_heatmap_tipos" = grafico_heatmap_tipos(pokemon_final),
  "05a_radar_tipos" = grafico_radar(pokemon_final, "type_1",
                                    c("Dragon", "Steel", "Electric", "Fighting", "Psychic", "Bug")),
  "05b_radar_generaciones" = grafico_radar(pokemon_final, "generation"),
  "06_ranking_tipos" = grafico_ranking_tipos(pokemon_final),
  "07_distribucion_stats" = grafico_distribucion_stats(pokemon_final),
  "08_power_tier_generacion" = grafico_power_tier(pokemon_final)
)

tamanos <- list(
  "01a_correlacion_pearson" = c(7, 6), "01b_correlacion_spearman" = c(7, 6),
  "01c_pares_stats" = c(11, 10), "02_total_por_generacion" = c(11, 6.5),
  "03_ofensiva_vs_aguante" = c(12, 5), "04_heatmap_tipos" = c(11, 9),
  "05a_radar_tipos" = c(9, 7), "05b_radar_generaciones" = c(9, 7),
  "06_ranking_tipos" = c(8, 7), "07_distribucion_stats" = c(9, 5.5),
  "08_power_tier_generacion" = c(8, 5.5)
)

dir.create("figures", showWarnings = FALSE)
for (nombre in names(graficos)) {
  ggsave(paste0("figures/", nombre, ".png"), graficos[[nombre]],
         width = tamanos[[nombre]][1], height = tamanos[[nombre]][2], dpi = 300, bg = "white")
}

write_csv(correlaciones, "data/processed/04_correlaciones.csv")

for (g in graficos) print(g)
