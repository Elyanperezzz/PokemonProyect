# PokemonProyect

Proyecto de Programación Técnico-Científica: análisis del dataset de Pokémon
(Kaggle, 800 registros, generaciones 1–6) con R, ggplot2 y Shiny.

## Estructura

| Archivo | Qué hace |
|---|---|
| `setup.R` | Instala los paquetes que falten (ejecutar una vez) |
| `PokemonRScript.R` | Carga, limpieza, outliers, variables derivadas y exportación a `data/processed/` |
| `R/funciones_graficos.R` | Paleta de tipos, tema común y una función por gráfico (devuelven objetos ggplot, reutilizables en Shiny) |
| `02_eda_graficos.R` | Análisis exploratorio: correlaciones, tests y generación de todas las figuras |
| `figures/` | Gráficos exportados en PNG (300 dpi) para la memoria |
| `data/processed/` | Datos limpios (`03_pokemon_final.rds/.csv`) y tabla de correlaciones (`04_correlaciones.csv`) |

## Cómo ejecutarlo

Abrir `PokemonProyect.Rproj` en RStudio y ejecutar:

```r
source("setup.R")            # solo la primera vez
source("PokemonRScript.R")   # limpieza -> data/processed/
source("02_eda_graficos.R")  # EDA -> figures/
```

## Exploración (EDA): gráficos

| Figura | Gráfico | Qué muestra |
|---|---|---|
| `01a/01b` | Matriz de correlación (Pearson y Spearman, `ggcorrplot`) | Relación entre las 6 stats; las no significativas aparecen tachadas |
| `01c` | Matriz de pares (`GGally::ggpairs`) | Nubes de puntos por pares, legendarios vs. no legendarios |
| `02` | Violín + boxplot + jitter | Total por generación y legendario; outliers etiquetados con `ggrepel` |
| `03` | Dispersión `offense` vs `bulk` | Por estilo de ataque y en paneles Base / Mega / Primal / forma alternativa |
| `04` | Heatmap `type_1` × `type_2` | Frecuencia y poder medio de cada combinación de tipos |
| `05a/05b` | Radar (`coord_polar` con líneas rectas) | Perfil medio de stats por tipo y por generación |
| `06` | Lollipop | Ranking de tipos por total medio (tabla `resumen_tipo`) |
| `07` | Boxplots en formato largo (`pivot_longer`) | Distribución de cada stat, legendarios vs. resto |
| `08` | Barras apiladas | Porcentaje de cada `power_tier` en cada generación |

Las medias y correlaciones se calculan con una fila por especie
(`is_main_form`), para que las Megas no cuenten dos veces.

### Resultados principales

- **Correlaciones**: todas positivas y moderadas (r de Pearson entre 0.17 y 0.49).
  Las más fuertes son At. Esp.–Def. Esp. (0.49) y Defensa–Def. Esp. (0.48).
  Defensa–Velocidad no está correlacionada (r = −0.01, p = 0.85): los Pokémon
  defensivos no suelen ser rápidos. At. Esp. es la stat más correlacionada con el total (0.72).
- **Legendarios**: total medio de 620 frente a 404 (Wilcoxon, p < 0.001).
- **Generaciones**: diferencias pequeñas pero significativas (Kruskal-Wallis,
  p = 0.009). La 4.ª generación es la de mayor total medio (446).
- **Megaevoluciones**: suben el total medio de 415 (formas base) a 618, y las
  formas Primal llegan a 770.
- **Tipos**: Dragon es el tipo más fuerte de media (502) y Bug el más débil (365).
  Steel destaca por su Defensa en el radar.

## Nota sobre la limpieza

En el CSV original la forma va pegada al nombre (`VenusaurMega Venusaur`).
Hemos corregido la expresión regular que separa `base_name` y `form`: ahora se
corta donde una minúscula va seguida de una mayúscula. Antes ningún Pokémon
salía como `Mega` ni `Primal`, y "Mr. Mime" o "Nidoran♀" se trataban como
formas alternativas. Resultado actual: 706 Base, 48 Mega, 2 Primal y 44 formas alternativas.
