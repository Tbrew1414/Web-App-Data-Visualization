#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#


#Talon Brewer
# referenced: https://www.geeksforgeeks.org/r-language/shiny-package-in-r-programming/

library(shiny)
library(tidyverse)


netflix <- read.csv("netflix_combined.csv")

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Netflix Tv Scores and IMDB Scores"),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            sliderInput("score",
                        "Select IMDB Score Range:",
                        min = 0,
                        max = 10,
                        value = c(0,10),
                        step = 0.5
        ),
        
        sliderInput(
          "bins",
          "Number of Histogram Bins:",
          min = 5,
          max = 50,
          value =20
        )
        ),

        # Show a plot of the generated distribution
        mainPanel(
           tabsetPanel(
             tabPanel(
               "IMDB Score Distribution",
               plotOutput("scorePlot")
             ),
             
             tabPanel(
               "TV Shows by Release Year",
               plotOutput("yearPlot")
             )
             
             )
           )
        )
    )


# Define server logic required to draw a histogram
server <- function(input, output) {

  filtered_data <- reactive({
    
    netflix |>
      filter(
        imdb_score >= input$score[1],
        imdb_score <= input$score[2]
      )
    
  })
  
  
  output$scorePlot <- renderPlot({
    
    ggplot(filtered_data(), aes(x = imdb_score)) +
      geom_histogram(
        binwidth = 10 / input$bins
      ) +
      labs(
        title = "IMDb Scores for Netflix TV Shows",
        x = "IMDb Score",
        y = "Number of TV Shows"
      )
    
  })
  
  output$yearPlot <- renderPlot({
    
    ggplot(
      filtered_data(),
      aes(x = release_year_netflix, y = imdb_score)
    ) +
      geom_point() +
      labs(
        title = "IMDb Scores by Release Year",
        x = "Netflix Release Year",
        y = "IMDb Score"
      )
    
    })
}

# Run the application 
shinyApp(ui = ui, server = server)
