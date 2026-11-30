library(shiny)
library(ggplot2)
library(dplyr)

# Datos ya limpios (salen del script de limpieza)
pokemon <- readRDS("data/processed/03_pokemon_final.rds")

# Nombre que ve el usuario = nombre de la columna
stats <- c("PS" = "hp", "Ataque" = "attack", "Defensa" = "defense",
           "Ataque esp." = "sp_atk", "Defensa esp." = "sp_def",
           "Velocidad" = "speed", "Total" = "total",
           "Ofensiva" = "offense", "Aguante" = "bulk")

colores <- c("Ninguno" = "ninguno", "Generación" = "generation",
             "Legendario" = "legendary", "Estilo de ataque" = "attacker_style",
             "Forma" = "form_category", "Nivel de poder" = "power_tier")

seis_stats <- c("hp", "attack", "defense", "sp_atk", "sp_def", "speed")


ui <- fluidPage(
  titlePanel("Pokémon: generaciones 1 a 6"),

  tabsetPanel(

    # 1. Explorador
    tabPanel("Explorador",
      sidebarLayout(
        sidebarPanel(
          checkboxGroupInput("gen", "Generación:",
                             choices = levels(pokemon$generation),
                             selected = levels(pokemon$generation), inline = TRUE),
          selectInput("tipo", "Tipo principal:",
                      choices = c("Todos", levels(pokemon$type_1))),
          selectInput("forma", "Forma:",
                      choices = c("Todas", levels(pokemon$form_category))),
          sliderInput("rango", "Total de estadísticas:",
                      min = min(pokemon$total), max = max(pokemon$total),
                      value = range(pokemon$total), step = 10),
          checkboxInput("principal", "Solo formas principales", value = FALSE),
          checkboxInput("sin_legendarios", "Quitar legendarios", value = FALSE),
          selectInput("stat", "Estadística de los gráficos:",
                      choices = stats, selected = "total")
        ),
        mainPanel(
          fluidRow(
            column(4, wellPanel(h5("Pokémon"), h3(textOutput("n")))),
            column(4, wellPanel(h5("Media de la estadística"), h3(textOutput("media")))),
            column(4, wellPanel(h5("El más alto"), h3(textOutput("mejor"))))
          ),
          plotOutput("histograma"),
          plotOutput("por_tipo")
        )
      )
    ),

    # 2. Correlaciones
    tabPanel("Correlaciones",
      sidebarLayout(
        sidebarPanel(
          selectInput("x", "Eje X:", choices = stats, selected = "attack"),
          selectInput("y", "Eje Y:", choices = stats, selected = "defense"),
          selectInput("color", "Colorear por:", choices = colores),
          checkboxInput("tendencia", "Línea de tendencia", value = TRUE),
          checkboxInput("todos", "Usar todos los Pokémon (sin los filtros del Explorador)",
                        value = TRUE)
        ),
        mainPanel(
          plotOutput("dispersion", height = "500px"),
          wellPanel(textOutput("correlacion"))
        )
      )
    ),

    # 3. Cara a cara
    tabPanel("Cara a cara",
      wellPanel(
        fluidRow(
          column(4, selectInput("p1", "Pokémon 1:", choices = sort(pokemon$name),
                                selected = "Charizard")),
          column(4, selectInput("p2", "Pokémon 2:", choices = sort(pokemon$name),
                                selected = "Blastoise")),
          column(4, br(), actionButton("comparar", "Comparar"))
        )
      ),
      plotOutput("comparacion"),
      tableOutput("tabla")
    ),

    # 4. Gráficos del análisis (Garazi y Joritz)
    tabPanel("Análisis",
      wellPanel(
        p("Aquí irán los 6 gráficos del análisis exploratorio."),
        p("Gráficos 1-3: Garazi · Gráficos 4-6: Joritz")
      )
    ),

    # 5. Datos y descarga (Joritz)
    tabPanel("Datos",
      wellPanel(
        p("Aquí irá la tabla con buscador y el botón para descargar los datos filtrados.")
      )
    )
  )
)


server <- function(input, output, session) {

  # Pokémon que pasan los filtros del Explorador
  filtrados <- reactive({
    datos <- pokemon %>%
      filter(generation %in% input$gen,
             total >= input$rango[1],
             total <= input$rango[2])

    if (input$tipo != "Todos") datos <- datos %>% filter(type_1 == input$tipo)
    if (input$forma != "Todas") datos <- datos %>% filter(form_category == input$forma)
    if (input$principal) datos <- datos %>% filter(is_main_form)
    if (input$sin_legendarios) datos <- datos %>% filter(!legendary)
    datos
  })

  nombre_stat <- reactive({ names(stats)[stats == input$stat] })

  output$n <- renderText({ nrow(filtrados()) })

  output$media <- renderText({
    if (nrow(filtrados()) == 0) return("-")
    round(mean(filtrados()[[input$stat]]), 1)
  })

  output$mejor <- renderText({
    datos <- filtrados()
    if (nrow(datos) == 0) return("-")
    datos$name[which.max(datos[[input$stat]])]
  })

  output$histograma <- renderPlot({
    datos <- filtrados()
    if (nrow(datos) == 0) return(NULL)
    ggplot(datos, aes(x = .data[[input$stat]])) +
      geom_histogram(bins = 30, fill = "steelblue", color = "white") +
      labs(title = paste("Distribución de", nombre_stat()),
           x = nombre_stat(), y = "Número de Pokémon") +
      theme_minimal()
  })

  output$por_tipo <- renderPlot({
    datos <- filtrados()
    if (nrow(datos) == 0) return(NULL)
    medias <- datos %>%
      group_by(type_1) %>%
      summarise(media = mean(.data[[input$stat]]), n = n())

    ggplot(medias, aes(x = reorder(type_1, media), y = media)) +
      geom_col(fill = "darkorange") +
      geom_text(aes(label = round(media)), hjust = -0.2, size = 3.5) +
      coord_flip() +
      labs(title = paste(nombre_stat(), "media por tipo principal"),
           x = NULL, y = nombre_stat()) +
      theme_minimal()
  })

  # Datos de la pestaña de correlaciones
  datos_cor <- reactive({
    if (input$todos) pokemon else filtrados()
  })

  output$dispersion <- renderPlot({
    datos <- datos_cor()
    if (nrow(datos) < 2) return(NULL)
    nx <- names(stats)[stats == input$x]
    ny <- names(stats)[stats == input$y]

    if (input$color == "ninguno") {
      g <- ggplot(datos, aes(x = .data[[input$x]], y = .data[[input$y]])) +
        geom_point(alpha = 0.6, color = "steelblue")
    } else {
      g <- ggplot(datos, aes(x = .data[[input$x]], y = .data[[input$y]])) +
        geom_point(aes(color = .data[[input$color]]), alpha = 0.6) +
        labs(color = names(colores)[colores == input$color])
    }

    if (input$tendencia) {
      g <- g + geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "black")
    }

    g + labs(title = paste(ny, "frente a", nx), x = nx, y = ny) +
      theme_minimal()
  })

  output$correlacion <- renderText({
    datos <- datos_cor()
    if (nrow(datos) < 2) return("No hay suficientes Pokémon con estos filtros.")
    r <- cor(datos[[input$x]], datos[[input$y]])

    fuerza <- ifelse(abs(r) >= 0.7, "fuerte",
              ifelse(abs(r) >= 0.4, "moderada",
              ifelse(abs(r) >= 0.2, "débil", "casi nula")))
    sentido <- ifelse(r >= 0, "positiva", "negativa")

    paste0("Correlación de Pearson: r = ", round(r, 2),
           " (", fuerza, ", ", sentido, ").")
  })

  # Cara a cara: solo se actualiza al pulsar el botón
  observeEvent(input$comparar, {

    p1 <- pokemon %>% filter(name == isolate(input$p1))
    p2 <- pokemon %>% filter(name == isolate(input$p2))

    comparacion <- data.frame(
      pokemon = rep(c(p1$name, p2$name), each = 6),
      stat = rep(names(stats)[1:6], 2),
      valor = c(unlist(p1[seis_stats]), unlist(p2[seis_stats]))
    )
    comparacion$stat <- factor(comparacion$stat, levels = names(stats)[1:6])

    output$comparacion <- renderPlot({
      ggplot(comparacion, aes(x = stat, y = valor, fill = pokemon)) +
        geom_col(position = "dodge") +
        labs(title = paste(p1$name, "contra", p2$name),
             x = NULL, y = "Valor", fill = NULL) +
        theme_minimal() +
        theme(legend.position = "top")
    })

    output$tabla <- renderTable(digits = 0, {
      v1 <- unlist(p1[c(seis_stats, "total")])
      v2 <- unlist(p2[c(seis_stats, "total")])
      tabla <- data.frame(
        Estadística = names(stats)[1:7],
        A = v1,
        B = v2,
        Diferencia = paste0(round((v1 - v2) / v2 * 100), " %")
      )
      names(tabla)[2:3] <- c(p1$name, p2$name)
      tabla
    })
  }, ignoreNULL = FALSE)
}

shinyApp(ui, server)
