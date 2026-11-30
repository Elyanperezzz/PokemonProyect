# Instala los paquetes necesarios para el proyecto (solo los que falten).
# Ejecutar una vez: source("setup.R")

paquetes <- c(
  # Preparación de datos
  "dplyr", "stringr", "readr", "tidyr",
  # Gráficos / EDA
  "ggplot2", "ggrepel", "GGally", "ggcorrplot",
  # Aplicación web
  "shiny", "bslib", "plotly", "DT",
  "rstudioapi", "scales"
)

faltan <- setdiff(paquetes, rownames(installed.packages()))

if (length(faltan) > 0) {
  install.packages(faltan, repos = "https://cloud.r-project.org")
} else {
  message("Todos los paquetes ya están instalados.")
}
