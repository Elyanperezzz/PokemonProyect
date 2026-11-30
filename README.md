# PokemonProyect

Análisis del dataset de Pokémon de Kaggle (800 Pokémon, generaciones 1-6) en R.

Para ejecutarlo, abrir `PokemonProyect.Rproj` y:

```r
source("setup.R")            # instalar paquetes, solo la primera vez
source("PokemonRScript.R")   # limpieza, guarda los datos en data/processed
source("02_eda_graficos.R")  # correlaciones y gráficos, guarda los png en figures
shiny::runApp()              # app
```

Las funciones de los gráficos están en `R/funciones_graficos.R`.

Algunos resultados:

- Las stats tienen correlaciones positivas pero moderadas (máx. 0.49, At. Esp. con Def. Esp.). Defensa y Velocidad no están correlacionadas.
- Los legendarios tienen de media 620 de total, el resto 404.
- Las Megas suben el total medio de 415 a 618.
- Dragon es el tipo con más total medio (502) y Bug el que menos (365).
