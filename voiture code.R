library(shiny)
library(ggplot2)
library(dplyr)
library(DT)

# données
data <- mtcars %>%
  mutate(cyl = as.factor(cyl))

# UI
ui <- fluidPage(
  
  titlePanel("Exploration du dataset mtcars"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      selectInput(
        inputId = "cyl",
        label = "Nombre de cylindres :",
        choices = levels(data$cyl),
        selected = levels(data$cyl),
        multiple = TRUE
      ),
      
      sliderInput(
        inputId = "hp",
        label = "Puissance (hp) :",
        min = min(data$hp),
        max = max(data$hp),
        value = c(min(data$hp), max(data$hp))
      )
    ),
    
    mainPanel(
      plotOutput("scatter"),
      plotOutput("hist_mpg"),
      DT::dataTableOutput("table")
    )
  )
)

# SERVER
server <- function(input, output) {
  
  donnees_filtrees <- reactive({
    data %>%
      filter(
        cyl %in% input$cyl,
        hp >= input$hp[1],
        hp <= input$hp[2]
      )
  })
  
  # scatter plot
  output$scatter <- renderPlot({
    ggplot(donnees_filtrees(), aes(x = wt, y = mpg, color = cyl, size = hp)) +
      geom_point() +
      labs(
        x = "Poids (wt)",
        y = "Consommation (mpg)",
        title = "Poids vs consommation"
      ) +
      theme_minimal()
  })
  
  # histogramme
  output$hist_mpg <- renderPlot({
    ggplot(donnees_filtrees(), aes(x = mpg, fill = cyl)) +
      geom_histogram(binwidth = 2, color = "white") +
      labs(
        title = "Histogramme de la consommation (mpg)",
        x = "mpg",
        y = "Nombre de voitures"
      ) +
      theme_minimal()
  })
  
  # tableau
  output$table <- DT::renderDataTable({
    donnees_filtrees()
  })
  
}  # ✅ fermeture correcte de la fonction server

# lancement de l'application
shinyApp(ui, server)
