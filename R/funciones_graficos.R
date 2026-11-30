library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(ggrepel)
library(ggcorrplot)
library(GGally)

cols_stats <- c("hp", "attack", "defense", "sp_atk", "sp_def", "speed")
nombres_stats <- c("HP", "Ataque", "Defensa", "At. Esp.", "Def. Esp.", "Velocidad")

colores_tipos <- c(
  Bug = "#A6B91A", Dark = "#705746", Dragon = "#6F35FC", Electric = "#F7D02C",
  Fairy = "#D685AD", Fighting = "#C22E28", Fire = "#EE8130", Flying = "#A98FF3",
  Ghost = "#735797", Grass = "#7AC74C", Ground = "#E2BF65", Ice = "#96D9D6",
  Normal = "#A8A77A", Poison = "#A33EA1", Psychic = "#F95587", Rock = "#B6A136",
  Steel = "#B7B7CE", Water = "#6390F0"
)
colores_leg <- c("No legendario" = "#8FA3BF", "Legendario" = "#E3A72F")

tema_pokemon <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey40"),
          panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold"),
          legend.position = "bottom")
}

# coord_polar une los puntos con curvas, así el radar sale con lados rectos
coord_radar <- function() {
  ggproto("CoordRadar", CoordPolar, theta = "x", r = "y", start = 0,
          direction = 1, clip = "off", is_linear = function(coord) TRUE)
}

# "Mega Rayquaza" en vez de "RayquazaMega Rayquaza", "Deoxys (Attack Forme)"...
nombre_corto <- function(d) {
  case_when(is.na(d$form) ~ d$base_name,
            str_detect(d$form, fixed(d$base_name)) ~ d$form,
            TRUE ~ paste0(d$base_name, " (", d$form, ")"))
}

legendario <- function(d) {
  mutate(d, legendary = factor(legendary, c(FALSE, TRUE), names(colores_leg)))
}

stats_largo <- function(d) {
  d %>%
    pivot_longer(all_of(cols_stats), names_to = "stat", values_to = "valor") %>%
    mutate(stat = factor(stat, cols_stats, nombres_stats))
}

tabla_correlaciones <- function(d, metodo = "pearson") {
  pares <- combn(cols_stats, 2, simplify = FALSE)
  res <- lapply(pares, function(p) {
    t <- cor.test(d[[p[1]]], d[[p[2]]], method = metodo, exact = FALSE)
    tibble(var_1 = p[1], var_2 = p[2], metodo = metodo,
           r = round(unname(t$estimate), 3), p_valor = signif(t$p.value, 3))
  })
  bind_rows(res) %>% arrange(desc(abs(r)))
}

grafico_correlacion <- function(d, metodo = "pearson") {
  m <- cor(d[cols_stats], method = metodo)
  p <- cor_pmat(d[cols_stats], method = metodo, exact = FALSE)
  dimnames(m) <- dimnames(p) <- list(nombres_stats, nombres_stats)

  ggcorrplot(m, type = "lower", lab = TRUE, p.mat = p, insig = "pch",
             colors = c("#6390F0", "white", "#EE8130"), ggtheme = tema_pokemon()) +
    labs(title = paste("Correlación entre stats -", metodo),
         subtitle = "Formas principales. X = no significativa (p > 0.05)") +
    theme(legend.position = "right")
}

grafico_pares <- function(d) {
  ggpairs(legendario(d), columns = cols_stats, columnLabels = nombres_stats,
          aes(colour = legendary, fill = legendary),
          upper = list(continuous = wrap("cor", size = 3)),
          lower = list(continuous = wrap("points", alpha = 0.3, size = 0.6)),
          diag = list(continuous = wrap("densityDiag", alpha = 0.5))) +
    scale_colour_manual(values = unname(colores_leg)) +
    scale_fill_manual(values = unname(colores_leg)) +
    tema_pokemon(10)
}

grafico_total_generacion <- function(d) {
  d <- legendario(d)
  raros <- d %>% filter(n_outlier_stats >= 2) %>% mutate(nombre = nombre_corto(.))
  dodge <- position_dodge(0.85)

  ggplot(d, aes(generation, total, fill = legendary)) +
    geom_violin(position = dodge, alpha = 0.35, colour = NA, scale = "width") +
    geom_boxplot(position = dodge, width = 0.18, outlier.shape = NA) +
    geom_point(position = position_jitterdodge(0.15, dodge.width = 0.85, seed = 1),
               size = 0.8, alpha = 0.4, colour = "grey30") +
    geom_label_repel(data = raros, aes(label = nombre, group = legendary),
                     position = dodge, size = 2.6, fill = "white",
                     min.segment.length = 0, max.overlaps = Inf, seed = 1) +
    scale_fill_manual(values = unname(colores_leg)) +
    labs(title = "Total de stats por generación",
         subtitle = "Con nombre: Pokémon con 2 o más stats atípicas",
         x = "Generación", y = "Total", fill = NULL) +
    tema_pokemon()
}

# text no lo usa ggplot, es el tooltip de plotly para la app
grafico_ofensiva_aguante <- function(d) {
  ggplot(d, aes(bulk, offense)) +
    geom_point(aes(colour = attacker_style,
                   text = paste0(nombre_corto(d), "<br>Total: ", total)),
               alpha = 0.6, size = 1.6) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                colour = "grey30", linewidth = 0.6, linetype = "dashed") +
    facet_wrap(~ form_category, nrow = 1) +
    scale_colour_manual(values = c(Physical = "#C22E28", Balanced = "grey50",
                                   Special = "#6390F0")) +
    labs(title = "Ofensiva vs aguante según la forma",
         x = "Aguante (HP + Def + Def. Esp.)", y = "Ofensiva (Atq + At. Esp.)",
         colour = NULL) +
    tema_pokemon()
}

grafico_heatmap_tipos <- function(d) {
  combis <- d %>%
    filter(is_main_form) %>%
    group_by(type_1, type_2) %>%
    summarise(n = n(), media = mean(total), .groups = "drop")

  ggplot(combis, aes(type_2, type_1, fill = media)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = n, colour = media > 520), size = 2.6, show.legend = FALSE) +
    scale_colour_manual(values = c("black", "white")) +
    scale_fill_gradient(low = "#FFF3D6", high = "#B2182B", name = "Total medio") +
    scale_x_discrete(drop = FALSE) +
    scale_y_discrete(drop = FALSE, limits = rev) +
    labs(title = "Combinaciones de tipos",
         subtitle = "Número = especies, color = total medio",
         x = "Tipo 2", y = "Tipo 1") +
    tema_pokemon(10) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid = element_blank(), legend.position = "right")
}

grafico_radar <- function(d, grupo = "type_1", niveles = NULL) {
  perfil <- d %>%
    filter(is_main_form) %>%
    stats_largo() %>%
    group_by(grupo = as.character(.data[[grupo]]), stat) %>%
    summarise(media = mean(valor), .groups = "drop")

  if (grupo == "generation") perfil$grupo <- paste("Generación", perfil$grupo)
  if (!is.null(niveles)) {
    perfil <- perfil %>% filter(grupo %in% niveles) %>% mutate(grupo = factor(grupo, niveles))
  }

  g <- ggplot(perfil, aes(stat, media, group = grupo, colour = grupo, fill = grupo)) +
    geom_polygon(alpha = 0.35, linewidth = 0.8) +
    geom_point(size = 1.5) +
    facet_wrap(~ grupo) +
    coord_radar() +
    ylim(0, NA) +
    labs(title = "Perfil medio de stats", x = NULL, y = NULL) +
    tema_pokemon() +
    theme(legend.position = "none", axis.text.y = element_blank(),
          panel.spacing = unit(2, "lines"), plot.margin = margin(10, 25, 10, 25))

  if (grupo == "type_1") {
    g <- g + scale_colour_manual(values = colores_tipos) + scale_fill_manual(values = colores_tipos)
  }
  g
}

grafico_ranking_tipos <- function(d) {
  d <- filter(d, is_main_form)
  media <- mean(d$total)
  ranking <- d %>%
    group_by(type_1) %>%
    summarise(n = n(), total = round(mean(total), 1)) %>%
    mutate(type_1 = reorder(type_1, total))

  ggplot(ranking, aes(total, type_1)) +
    geom_vline(xintercept = media, linetype = "dashed", colour = "grey50") +
    geom_segment(aes(x = media, xend = total, yend = type_1), colour = "grey70") +
    geom_point(aes(colour = type_1, size = n)) +
    geom_text(aes(label = total, hjust = ifelse(total > media, -0.5, 1.5)), size = 3) +
    scale_colour_manual(values = colores_tipos, guide = "none") +
    scale_x_continuous(expand = expansion(mult = 0.12)) +
    labs(title = "Total medio por tipo principal",
         subtitle = paste0("Línea discontinua = media global (", round(media), ")"),
         x = "Total medio", y = NULL, size = "Especies") +
    tema_pokemon()
}

grafico_distribucion_stats <- function(d) {
  d %>%
    filter(is_main_form) %>%
    legendario() %>%
    stats_largo() %>%
    ggplot(aes(stat, valor, fill = legendary)) +
    geom_boxplot(outlier.size = 0.8, outlier.alpha = 0.5) +
    scale_fill_manual(values = unname(colores_leg)) +
    labs(title = "Distribución de cada stat", x = NULL, y = NULL, fill = NULL) +
    tema_pokemon()
}

grafico_power_tier <- function(d) {
  d %>%
    filter(is_main_form) %>%
    count(generation, power_tier) %>%
    ggplot(aes(generation, n, fill = power_tier)) +
    geom_col(position = "fill", colour = "white") +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_brewer(palette = "YlOrRd") +
    labs(title = "Nivel de poder por generación",
         x = "Generación", y = NULL, fill = NULL) +
    tema_pokemon()
}
