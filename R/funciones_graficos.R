# =============================================================================
# Funciones de visualización del proyecto Pokémon
# -----------------------------------------------------------------------------
# Todas las funciones reciben el data frame limpio (pokemon_final, el que genera
# PokemonRScript.R) y DEVUELVEN un objeto ggplot. No guardan ni imprimen nada,
# así se pueden reutilizar tal cual en el script de EDA, en la app Shiny
# (con plotly::ggplotly) y en la memoria.
#
# Se cargan con: source("R/funciones_graficos.R")
# =============================================================================

library(dplyr)
library(tidyr)
library(stringr)
library(ggplot2)
library(ggrepel)
library(ggcorrplot)
library(GGally)

# Columnas de estadísticas base (mismo vector que en PokemonRScript.R)
cols_stats <- c("hp", "attack", "defense", "sp_atk", "sp_def", "speed")

# Etiquetas legibles para las estadísticas en los gráficos
etiquetas_stats <- c(
  hp      = "HP",
  attack  = "Ataque",
  defense = "Defensa",
  sp_atk  = "At. Esp.",
  sp_def  = "Def. Esp.",
  speed   = "Velocidad"
)


# -----------------------------------------------------------------------------
# 1. Identidad visual: paleta de tipos y tema común
# -----------------------------------------------------------------------------

# Colores "oficiales" de cada tipo elemental (los que usan los juegos/la wiki).
# Devuelve un vector con nombre, listo para scale_*_manual(values = ...).
paleta_tipos <- function() {
  c(
    Bug      = "#A6B91A", Dark     = "#705746", Dragon   = "#6F35FC",
    Electric = "#F7D02C", Fairy    = "#D685AD", Fighting = "#C22E28",
    Fire     = "#EE8130", Flying   = "#A98FF3", Ghost    = "#735797",
    Grass    = "#7AC74C", Ground   = "#E2BF65", Ice      = "#96D9D6",
    Normal   = "#A8A77A", Poison   = "#A33EA1", Psychic  = "#F95587",
    Rock     = "#B6A136", Steel    = "#B7B7CE", Water    = "#6390F0"
  )
}

# Paletas secundarias para el resto de variables categóricas
paleta_legendario <- c(`FALSE` = "#8FA3BF", `TRUE` = "#E3A72F")
paleta_estilo     <- c(Physical = "#C22E28", Balanced = "#7F7F7F", Special = "#6390F0")

# Tema común para que todos los gráficos tengan el mismo aspecto
tema_pokemon <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = rel(1.2)),
      plot.subtitle    = element_text(colour = "grey35"),
      plot.caption     = element_text(colour = "grey50", size = rel(0.75)),
      plot.title.position = "plot",
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold"),
      legend.position  = "bottom"
    )
}

# Coordenadas "radar": como coord_polar pero uniendo los puntos con rectas
# (coord_polar curva los segmentos y el polígono no queda hexagonal).
coord_radar <- function(theta = "x", start = 0, direction = 1) {
  theta <- match.arg(theta, c("x", "y"))
  r <- if (theta == "x") "y" else "x"
  ggproto("CoordRadar", CoordPolar,
          theta = theta, r = r, start = start,
          direction = sign(direction), clip = "off",
          is_linear = function(coord) TRUE)
}


# -----------------------------------------------------------------------------
# 2. Funciones auxiliares de datos para los gráficos
# -----------------------------------------------------------------------------

# Nombre legible para etiquetas: en el CSV la forma va pegada al nombre
# ("RayquazaMega Rayquaza"), así que se reconstruye a partir de base_name/form.
#   Mega Rayquaza, Deoxys (Attack Forme), Pikachu...
nombre_mostrar <- function(datos) {
  case_when(
    is.na(datos$form) ~ datos$base_name,
    str_detect(datos$form, fixed(datos$base_name)) ~ datos$form,
    TRUE ~ paste0(datos$base_name, " (", datos$form, ")")
  )
}

# Pasa las 6 estadísticas a formato largo (una fila por Pokémon y stat).
# Se usa en el radar y en las distribuciones comparadas.
stats_formato_largo <- function(datos) {
  datos %>%
    pivot_longer(all_of(cols_stats), names_to = "stat", values_to = "valor") %>%
    mutate(stat = factor(stat, levels = cols_stats, labels = etiquetas_stats))
}

# Misma tabla resumen que resumen_tipo de PokemonRScript.R (una fila por
# especie, es decir, solo formas principales, para no contar Megas dos veces).
resumen_por_tipo <- function(datos) {
  datos %>%
    filter(is_main_form) %>%
    group_by(type_1) %>%
    summarise(
      n = n(),
      across(all_of(c(cols_stats, "total")), ~ round(mean(.x), 1),
             .names = "mean_{.col}"),
      .groups = "drop"
    ) %>%
    arrange(desc(mean_total))
}

# Matriz de correlación entre las 6 stats (pearson o spearman)
matriz_correlacion <- function(datos, metodo = c("pearson", "spearman")) {
  metodo <- match.arg(metodo)
  m <- cor(datos[, cols_stats], method = metodo)
  dimnames(m) <- list(etiquetas_stats, etiquetas_stats)
  m
}

# Correlaciones en formato tabla con su p-valor (cor.test por cada par)
tabla_correlaciones <- function(datos, metodo = c("pearson", "spearman")) {
  metodo <- match.arg(metodo)
  pares <- combn(cols_stats, 2, simplify = FALSE)
  bind_rows(lapply(pares, function(p) {
    test <- cor.test(datos[[p[1]]], datos[[p[2]]], method = metodo,
                     exact = FALSE)
    tibble(
      var_1    = p[1],
      var_2    = p[2],
      metodo   = metodo,
      r        = round(unname(test$estimate), 3),
      p_valor  = signif(test$p.value, 3)
    )
  })) %>%
    arrange(desc(abs(r)))
}


# -----------------------------------------------------------------------------
# 3. Gráficos
# -----------------------------------------------------------------------------

# G1. Matriz de correlaciones entre las 6 stats (ggcorrplot).
# Las casillas con correlación no significativa (p > 0.05) salen tachadas.
grafico_correlacion <- function(datos, metodo = c("pearson", "spearman")) {
  metodo <- match.arg(metodo)
  m <- matriz_correlacion(datos, metodo)
  p_mat <- cor_pmat(datos[, cols_stats], method = metodo, exact = FALSE)
  dimnames(p_mat) <- dimnames(m)

  ggcorrplot(m, type = "lower", lab = TRUE, lab_size = 3.5,
             p.mat = p_mat, sig.level = 0.05, insig = "pch",
             colors = c("#6390F0", "white", "#EE8130"),
             outline.color = "white", ggtheme = tema_pokemon()) +
    labs(
      title    = paste0("Correlación entre estadísticas base (",
                        tools::toTitleCase(metodo), ")"),
      subtitle = "Una fila por especie (sin Megas ni formas alternativas)",
      caption  = "Una X indica correlación no significativa (p > 0.05)",
      x = NULL, y = NULL
    ) +
    theme(legend.position = "right")
}

# G1b. Matriz de dispersión por pares (GGally::ggpairs), coloreada por
# legendario. Complementa a la matriz anterior: se ven las nubes de puntos.
grafico_pares <- function(datos) {
  datos %>%
    mutate(legendary = factor(legendary, levels = c(FALSE, TRUE),
                              labels = c("No legendario", "Legendario"))) %>%
    ggpairs(
      columns = cols_stats,
      columnLabels = unname(etiquetas_stats),
      mapping = aes(colour = legendary, fill = legendary),
      upper = list(continuous = wrap("cor", size = 3)),
      lower = list(continuous = wrap("points", alpha = 0.35, size = 0.6)),
      diag  = list(continuous = wrap("densityDiag", alpha = 0.5))
    ) +
    scale_colour_manual(values = unname(paleta_legendario)) +
    scale_fill_manual(values = unname(paleta_legendario)) +
    tema_pokemon(base_size = 10) +
    labs(title = "Relación entre pares de estadísticas",
         subtitle = "Gris: no legendarios · Dorado: legendarios")
}

# G2. Violín + boxplot + jitter del total por generación, separando
# legendarios. Se etiquetan con ggrepel los Pokémon que tienen 2 o más stats
# atípicas (detectadas con es_outlier() en la limpieza).
grafico_total_generacion <- function(datos, min_stats_atipicas = 2) {
  datos <- datos %>%
    mutate(legendary = factor(legendary, levels = c(FALSE, TRUE),
                              labels = c("No legendario", "Legendario")))
  etiquetas <- datos %>%
    filter(n_outlier_stats >= min_stats_atipicas) %>%
    mutate(etiqueta = nombre_mostrar(.))
  pos <- position_dodge(width = 0.85)

  ggplot(datos, aes(x = generation, y = total, fill = legendary)) +
    geom_violin(position = pos, alpha = 0.35, colour = NA, scale = "width") +
    geom_boxplot(position = pos, width = 0.18, outlier.shape = NA,
                 alpha = 0.9) +
    geom_point(aes(colour = legendary),
               position = position_jitterdodge(jitter.width = 0.15,
                                               dodge.width = 0.85, seed = 42),
               size = 0.8, alpha = 0.45, show.legend = FALSE) +
    geom_label_repel(data = etiquetas, aes(label = etiqueta, group = legendary),
                     position = position_dodge(width = 0.85),
                     size = 2.6, fill = "white", alpha = 0.9,
                     min.segment.length = 0, box.padding = 0.4,
                     max.overlaps = Inf, seed = 42, show.legend = FALSE) +
    scale_fill_manual(values = c("No legendario" = "#8FA3BF",
                                 "Legendario" = "#E3A72F")) +
    scale_colour_manual(values = c("No legendario" = "#4A5D78",
                                   "Legendario" = "#9C6E12")) +
    labs(
      title    = "Distribución del poder total por generación",
      subtitle = paste0("Etiquetados: Pokémon con ", min_stats_atipicas,
                        " o más stats atípicas (criterio 1.5 × IQR)"),
      x = "Generación", y = "Total de stats base", fill = NULL
    ) +
    tema_pokemon()
}

# G3. Dispersión ofensiva (attack + sp_atk) vs aguante (hp + def + sp_def),
# coloreado por estilo de ataque y en paneles por categoría de forma.
# La estética "text" la ignora ggplot pero plotly la usa como tooltip.
grafico_ofensiva_aguante <- function(datos) {
  ggplot(datos, aes(x = bulk, y = offense)) +
    geom_point(aes(colour = attacker_style,
                   text = paste0(nombre_mostrar(datos), "<br>Total: ", total)),
               alpha = 0.6, size = 1.6) +
    geom_smooth(aes(group = 1), method = "lm", formula = y ~ x,
                se = FALSE, colour = "grey30", linewidth = 0.6,
                linetype = "dashed") +
    facet_wrap(~ form_category, nrow = 1) +
    scale_colour_manual(values = paleta_estilo,
                        labels = c(Physical = "Físico", Balanced = "Equilibrado",
                                   Special = "Especial")) +
    labs(
      title    = "Capacidad ofensiva frente a capacidad de aguante",
      subtitle = "Las Megaevoluciones y formas Primal se desplazan hacia arriba y a la derecha",
      x = "Aguante (HP + Defensa + Def. Esp.)",
      y = "Ofensiva (Ataque + At. Esp.)",
      colour = "Estilo de ataque"
    ) +
    tema_pokemon()
}

# G4. Heatmap de combinaciones de tipos (type_1 x type_2): el color es la
# media del total y el número de cada casilla es cuántas especies la tienen.
grafico_heatmap_tipos <- function(datos) {
  combinaciones <- datos %>%
    filter(is_main_form) %>%
    count(type_1, type_2, name = "n") %>%
    left_join(
      datos %>% filter(is_main_form) %>%
        group_by(type_1, type_2) %>%
        summarise(media_total = mean(total), .groups = "drop"),
      by = c("type_1", "type_2")
    )

  ggplot(combinaciones, aes(x = type_2, y = type_1, fill = media_total)) +
    geom_tile(colour = "white", linewidth = 0.4) +
    geom_text(aes(label = n), size = 2.6,
              colour = if_else(combinaciones$media_total > 520, "white", "black")) +
    scale_fill_gradient(low = "#FFF3D6", high = "#B2182B",
                        name = "Media total") +
    scale_x_discrete(drop = FALSE) +
    scale_y_discrete(drop = FALSE, limits = rev) +
    labs(
      title    = "Combinaciones de tipos: frecuencia y poder medio",
      subtitle = "Número = especies con esa combinación · Color = media del total · Casilla vacía = no existe",
      x = "Tipo secundario", y = "Tipo principal"
    ) +
    tema_pokemon(base_size = 10) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid = element_blank(),
          legend.position = "right")
}

# G5. Radar (perfil hexagonal) con la media de las 6 stats de cada grupo.
# grupo: columna por la que agrupar ("type_1", "generation"...)
# niveles: qué grupos mostrar (NULL = todos)
grafico_radar <- function(datos, grupo = "type_1", niveles = NULL) {
  perfil <- datos %>%
    filter(is_main_form) %>%
    stats_formato_largo() %>%
    group_by(grupo = .data[[grupo]], stat) %>%
    summarise(media = mean(valor), .groups = "drop")

  if (grupo == "generation") {
    perfil <- perfil %>% mutate(grupo = paste("Generación", grupo))
  }

  if (!is.null(niveles)) {
    perfil <- perfil %>%
      filter(grupo %in% niveles) %>%
      mutate(grupo = factor(grupo, levels = niveles))
  }

  p <- ggplot(perfil, aes(x = stat, y = media, group = grupo)) +
    geom_polygon(aes(fill = grupo, colour = grupo), alpha = 0.35,
                 linewidth = 0.8) +
    geom_point(aes(colour = grupo), size = 1.5) +
    facet_wrap(~ grupo) +
    coord_radar() +
    scale_y_continuous(limits = c(0, NA), breaks = c(40, 80, 120)) +
    labs(
      title    = "Perfil medio de estadísticas",
      subtitle = "Media de cada stat base (una fila por especie)",
      x = NULL, y = NULL
    ) +
    tema_pokemon() +
    theme(legend.position = "none",
          axis.text.x = element_text(size = 9),
          axis.text.y = element_text(size = 7, colour = "grey50"),
          panel.spacing = unit(2, "lines"),
          plot.margin = margin(10, 25, 10, 25))

  # Si se agrupa por tipo, usamos los colores de cada tipo
  if (grupo %in% c("type_1", "type_2")) {
    p <- p + scale_fill_manual(values = paleta_tipos()) +
      scale_colour_manual(values = paleta_tipos())
  }
  p
}

# G6. Lollipop con el ranking de tipos según la media del total
# (visualiza la tabla resumen_tipo).
grafico_ranking_tipos <- function(datos) {
  resumen <- resumen_por_tipo(datos)
  media_global <- mean(datos$total[datos$is_main_form])

  ggplot(resumen, aes(x = mean_total, y = reorder(type_1, mean_total))) +
    geom_vline(xintercept = media_global, linetype = "dashed",
               colour = "grey50") +
    geom_segment(aes(x = media_global, xend = mean_total,
                     yend = reorder(type_1, mean_total)),
                 colour = "grey70", linewidth = 0.8) +
    geom_point(aes(colour = type_1, size = n)) +
    geom_text(aes(label = mean_total,
                  hjust = if_else(mean_total > media_global, -0.45, 1.45)),
              size = 3) +
    annotate("text", x = media_global, y = nrow(resumen) + 0.8, vjust = 0,
             label = paste("Media global:", round(media_global)),
             size = 3, colour = "grey40") +
    scale_colour_manual(values = paleta_tipos(), guide = "none") +
    scale_size_continuous(range = c(3, 8), name = "Nº de especies") +
    scale_x_continuous(expand = expansion(mult = 0.12)) +
    scale_y_discrete(expand = expansion(add = c(0.6, 1.3))) +
    labs(
      title    = "Ranking de tipos por poder total medio",
      subtitle = "Tipo principal, una fila por especie",
      x = "Media del total de stats", y = NULL
    ) +
    tema_pokemon()
}

# G7. Distribución de cada stat (formato largo con pivot_longer) comparando
# legendarios y no legendarios.
grafico_distribucion_stats <- function(datos) {
  datos %>%
    filter(is_main_form) %>%
    stats_formato_largo() %>%
    mutate(legendary = factor(legendary, levels = c(FALSE, TRUE),
                              labels = c("No legendario", "Legendario"))) %>%
    ggplot(aes(x = stat, y = valor, fill = legendary)) +
    geom_boxplot(outlier.size = 0.8, outlier.alpha = 0.5, alpha = 0.85) +
    scale_fill_manual(values = c("No legendario" = "#8FA3BF",
                                 "Legendario" = "#E3A72F")) +
    labs(
      title    = "Distribución de cada estadística base",
      subtitle = "Los legendarios superan al resto en todas las stats, sobre todo en las ofensivas",
      x = NULL, y = "Valor de la estadística", fill = NULL
    ) +
    tema_pokemon()
}

# G8. Proporción de cada nivel de poder (power_tier) por generación
grafico_power_tier <- function(datos) {
  datos %>%
    filter(is_main_form) %>%
    count(generation, power_tier) %>%
    group_by(generation) %>%
    mutate(prop = n / sum(n)) %>%
    ungroup() %>%
    ggplot(aes(x = generation, y = prop, fill = power_tier)) +
    geom_col(width = 0.75, colour = "white") +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_brewer(palette = "YlOrRd", name = "Nivel de poder") +
    labs(
      title    = "Reparto de niveles de poder en cada generación",
      subtitle = "Porcentaje de especies en cada tramo del total",
      x = "Generación", y = NULL
    ) +
    tema_pokemon()
}
